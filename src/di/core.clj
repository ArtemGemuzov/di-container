(ns di.core
  (:import [clojure.lang Reflector]))

(defn- record-fields
  "Возвращает множество полей записи defrecord"
  [^Class record-class]
  (when-let [basis (Reflector/invokeStaticMethod record-class "getBasis" (object-array 0))]
    (set (map keyword basis))))

(defn component
  "Создаёт и валидирует описание компонента"
  [{:keys [type provides inject] :or {inject {}}}]
  (when (nil? type)
    (throw (ex-info "Component :type is required"
                    {:expected :non-nil
                     :actual nil
                     :field :type})))
  (when (nil? provides)
    (throw (ex-info "Component :provides is required"
                    {:expected :non-nil
                     :actual nil
                     :field :provides})))
  (when-not (map? inject)
    (throw (ex-info "Component :inject must be a map"
                    {:expected 'clojure.lang.IPersistentMap
                     :actual (clojure.core/type inject)
                     :value inject})))
  (when-let [allowed-fields (record-fields type)]
    (let [invalid-keys (remove allowed-fields (keys inject))]
      (when (seq invalid-keys)
        (throw (ex-info "Invalid :inject keys for record type"
                        {:type type
                         :expected-fields allowed-fields
                         :invalid-keys (vec invalid-keys)})))))
  {:type type
   :provides provides
   :inject inject})

(defn registry
  "Собирает реестр компонентов по ключу :provides"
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
  {:providers registry})

(defn- create-object
  "Создаёт экземпляр defrecord через статический метод create"
  [^Class record-class deps-map]
  (Reflector/invokeStaticMethod record-class "create" (object-array [deps-map])))

(defn resolve-component
  "Собирает экземпляр компонента по ключу component-key,
   рекурсивно подставляя зависимости и проверяя наличие циклов"
  [{:keys [providers] :as container} component-key]
  (letfn [(in-path? [path k]
            (some #(= % k) path))
          (cycle-slice [path k]
            (let [idx (.indexOf ^java.util.List (vec path) k)]
              (if (neg? idx)
                (conj (vec path) k)
                (conj (subvec (vec path) idx) k))))
          (resolve-step [key visiting]
            (when (in-path? visiting key)
              (let [chain (cycle-slice visiting key)]
                (throw (ex-info (str "Circular dependency detected for: " key)
                                {:component key
                                 :chain chain
                                 :cycle chain}))))
            (let [spec (or (get providers key)
                           (throw (ex-info (str "No component registered for: " key)
                                           {:component key
                                            :available (keys providers)})))
                  next-visiting (conj visiting key)
                  resolved-deps (into {}
                                      (map (fn [[field-k dep-k]]
                                             [field-k (resolve-step dep-k next-visiting)]))
                                      (:inject spec))]
              (create-object (:type spec) resolved-deps)))]
    (resolve-step component-key [])))
