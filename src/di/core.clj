(ns di.core
  (:require [clojure.string :as str])
  (:import [clojure.lang IRecord Reflector]
           [java.lang.reflect Constructor Modifier]
           [javax.inject Inject]))

(defn- record-class?
  [candidate]
  (and (class? candidate)
       (.isAssignableFrom IRecord ^Class candidate)))

(defn- record-fields
  "Возвращает множество полей записи defrecord"
  [^Class record-class]
  (let [basis (Reflector/invokeStaticMethod record-class
                                            "getBasis"
                                            (object-array 0))]
    (set (map keyword basis))))

(defn- validate-component-args!
  [type provides inject scope]
  (when-not (class? type)
    (throw (ex-info "Component :type must be a class"
                    {:field :type
                     :actual type})))
  (when (nil? provides)
    (throw (ex-info "Component :provides is required"
                    {:field :provides
                     :expected :non-nil
                     :actual nil})))
  (when-not (map? inject)
    (throw (ex-info "Component :inject must be a map"
                    {:field :inject
                     :expected 'clojure.lang.IPersistentMap
                     :actual (clojure.core/type inject)
                     :value inject})))
  (when-not (contains? #{:transient :singleton} scope)
    (throw (ex-info "Component :scope must be :transient or :singleton"
                    {:field :scope
                     :expected #{:transient :singleton}
                     :actual scope}))))

(defn- validate-record-inject!
  [type inject]
  (let [allowed-fields (record-fields type)
        invalid-keys (remove allowed-fields (keys inject))]
    (when (seq invalid-keys)
      (throw (ex-info "Invalid :inject keys for record type"
                      {:type type
                       :expected-fields allowed-fields
                       :invalid-keys (vec invalid-keys)})))))

(defn- injection-constructor
  [^Class type]
  (let [modifiers (.getModifiers type)]
    (when (or (not (Modifier/isPublic modifiers)) (Modifier/isAbstract modifiers))
      (throw (ex-info "Java component must be a public concrete class" {:type type}))))
  (let [matches (filter #(.isAnnotationPresent ^Constructor % Inject)
                        (.getConstructors type))]
    (when-not (= 1 (count matches))
      (throw (ex-info "Java component requires exactly one public @Inject constructor"
                      {:type type :matches (count matches)})))
    (first matches)))

(defn component
  "Создаёт описание defrecord или Java-компонента с публичным @Inject конструктором.
   Обязательные ключи: :type и :provides
   По умолчанию :inject равен {}, а :scope равен :transient"
  [{:keys [type provides inject scope] :or {inject {} scope :transient}}]
  (validate-component-args! type provides inject scope)
  (let [spec {:type type :provides provides :scope scope}]
    (if (record-class? type)
      (do (validate-record-inject! type inject)
          (assoc spec :inject inject))
      (do (when (seq inject)
            (throw (ex-info "Java constructor dependencies are inferred from parameter types"
                            {:type type :inject inject})))
          (let [^Constructor constructor (injection-constructor type)]
            (assoc spec :constructor constructor
                        :parameter-types (vec (.getParameterTypes constructor))))))))

(defn registry
  "Собирает реестр компонентов по ключу :provides
   При обнаружении дублирующегося ключа :provides выбрасывает ex-info"
  [components]
  (reduce (fn [acc {:keys [provides] :as spec}]
            (when (contains? acc provides)
              (throw (ex-info (str "Duplicate component registration for: " provides)
                              {:provides provides})))
            (assoc acc provides spec))
          {}
          components))

(defn- format-key
  [component-key]
  (cond
    (class? component-key) (.getName ^Class component-key)
    (and (map? component-key) (:var component-key)) (str (:var component-key))
    :else (str component-key)))

(defn- throw-cycle-error!
  [path component-key]
  (let [full-path (conj path component-key)
        chain (vec (drop-while #(not= % component-key) full-path))]
    (throw (ex-info (str "Circular dependency detected: " (str/join " -> " (map format-key chain)))
                    {:component component-key
                     :chain chain
                     :resolution-path full-path}))))

(defn- validate-acyclic!
  [registry]
  (letfn [(visit [path states component-key]
            (case (get states component-key)
              :checked states
              :visiting (throw-cycle-error! path component-key)
              (let [{:keys [parameter-types inject]} (get registry component-key)
                    deps (or parameter-types (vals inject))
                    next-path (conj path component-key)
                    active (assoc states component-key :visiting)
                    after-deps (reduce (fn [states dependency]
                                         (visit next-path states dependency))
                                       active
                                       deps)]
                (assoc after-deps component-key :checked))))]
    (reduce (fn [states component-key]
              (visit [] states component-key))
            {}
            (keys registry))))

(defn create-container
  "Проверяет реестр на циклические зависимости и создаёт контейнер"
  [registry]
  (validate-acyclic! registry)
  {:providers registry
   :singleton-locks (into {} (for [[component-key spec] registry
                                   :when (= :singleton (:scope spec))]
                               [component-key (Object.)]))
   :singletons (atom {})})

(defn- create-object
  "Создаёт экземпляр defrecord через статический метод create"
  [^Class record-class deps-map]
  (Reflector/invokeStaticMethod record-class "create" (object-array [deps-map])))

(declare resolve-component)

(defn- build-component
  [container {:keys [type inject constructor parameter-types]}]
  (if constructor
    (.newInstance ^Constructor constructor
                  (object-array (map #(resolve-component container %) parameter-types)))
    (let [resolved-deps (into {}
                              (map (fn [[field dep]]
                                     [field (resolve-component container dep)]))
                              inject)]
      (create-object type resolved-deps))))

(defn resolve-component
  "Разрешает компонент и его зависимости с учётом :scope каждой регистрации"
  [{:keys [providers singletons singleton-locks] :as container} component-key]
  (let [{:keys [scope] :or {scope :transient} :as spec}
        (or (get providers component-key)
            (throw (ex-info (str "No component registered for: " (format-key component-key))
                            {:component component-key
                             :available (keys providers)})))]
    (condp = scope
      :transient
      (build-component container spec)

      :singleton
      (or (get @singletons component-key)
          (let [singleton-lock (get singleton-locks component-key)]
            (locking singleton-lock
              (or (get @singletons component-key)
                  (let [instance (build-component container spec)]
                    (swap! singletons assoc component-key instance)
                    instance)))))

      (throw (ex-info "Unsupported component :scope"
                      {:component component-key
                       :scope scope})))))
