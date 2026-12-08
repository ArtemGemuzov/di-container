(ns di.core
  (:require [clojure.string :as str])
  (:import [clojure.lang IRecord Reflector]))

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
  (when-not (record-class? type)
    (throw (ex-info "Component :type must be a defrecord class"
                    {:field :type
                     :expected IRecord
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
                     :actual scope})))
  (let [allowed-fields (record-fields type)
        invalid-keys (remove allowed-fields (keys inject))]
    (when (seq invalid-keys)
      (throw (ex-info "Invalid :inject keys for record type"
                      {:type type
                       :expected-fields allowed-fields
                       :invalid-keys (vec invalid-keys)})))))

(defn component
  "Создаёт и валидирует описание компонента
   Обязательные ключи: :type и :provides
   По умолчанию :inject равен {}, а :scope равен :transient"
  [{:keys [type provides inject scope] :or {inject {} scope :transient}}]
  (validate-component-args! type provides inject scope)
  {:type type
   :provides provides
   :inject inject
   :scope scope})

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

(defn create-container
  "Создаёт контейнер на основе реестра компонентов"
  [registry]
  {:providers registry
   :singletons (atom {})})

(defn- create-object
  "Создаёт экземпляр defrecord через статический метод create"
  [^Class record-class deps-map]
  (Reflector/invokeStaticMethod record-class "create" (object-array [deps-map])))

(defn- find-cycle-chain
  "Если target-key уже присутствует в векторе пути path, возвращает вектор цикла
   от первого вхождения target-key до повторного. Иначе возвращает nil"
  [path target-key]
  (let [len (count path)]
    (loop [idx 0]
      (cond
        (>= idx len) nil
        (= (nth path idx) target-key) (conj (subvec path idx) target-key)
        :else (recur (inc idx))))))

(defn- format-key
  [component-key]
  (cond
    (instance? clojure.lang.Named component-key) (name component-key)
    (class? component-key) (.getName ^Class component-key)
    (and (map? component-key) (:var component-key)) (str (:var component-key))
    :else (str component-key)))

(defn- resolve-with-path
  [{:keys [providers singletons] :as container} component-key path]
  (when-let [cycle-chain (find-cycle-chain path component-key)]
    (let [chain-str (str/join " -> " (map format-key cycle-chain))]
      (throw (ex-info (str "Circular dependency detected: " chain-str)
                      {:component component-key
                       :chain cycle-chain}))))
  (let [{:keys [type inject scope] :or {scope :transient}}
        (or (get providers component-key)
            (throw (ex-info (str "No component registered for: " (format-key component-key))
                            {:component component-key
                             :available (keys providers)})))]
    (letfn [(build-component []
              (let [next-path (conj path component-key)
                    resolved-deps (into {}
                                        (map (fn [[field dep]]
                                               [field (resolve-with-path container dep next-path)]))
                                        inject)]
                (create-object type resolved-deps)))]
      (condp = scope
        :transient
        (build-component)

        :singleton
        (or (get @singletons component-key)
            (locking singletons
              (or (get @singletons component-key)
                  (let [instance (build-component)]
                    (swap! singletons assoc component-key instance)
                    instance))))

        (throw (ex-info "Unsupported component :scope"
                        {:component component-key
                         :scope scope}))))))

(defn resolve-component
  "Разрешает компонент и его зависимости с учётом :scope каждой регистрации"
  [container component-key]
  (resolve-with-path container component-key []))
