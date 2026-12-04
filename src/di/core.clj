(ns di.core
  (:import [clojure.lang Reflector]))

(defn- record-fields
  "Возвращает множество ключевых слов — полей записи defrecord."
  [^Class record-class]
  (when-let [basis (Reflector/invokeStaticMethod record-class "getBasis" (object-array 0))]
    (set (map keyword basis))))

(defn component
  "Создаёт и валидирует описание компонента."
  [{:keys [type provides inject] :or {inject {}}}]
  {:pre [(some? type)
         (some? provides)
         (map? inject)
         (if-let [fields (record-fields type)]
           (every? fields (keys inject))
           true)]}
  {:type type
   :provides provides
   :inject inject})

(defn registry
  "Собирает реестр компонентов по ключу :provides. Запрещает дубликаты."
  [components]
  (reduce (fn [acc {:keys [provides] :as spec}]
            (when (contains? acc provides)
              (throw (ex-info (str "Duplicate component registration for: " provides)
                              {:provides provides})))
            (assoc acc provides spec))
          {}
          components))

(defn create-container
  "Создаёт контейнер на основе реестра компонентов."
  [registry]
  {:providers registry})

(defn- create-object
  "Создаёт экземпляр defrecord через статический метод create."
  [^Class record-class deps-map]
  (Reflector/invokeStaticMethod record-class "create" (object-array [deps-map])))

(defn- resolve-with-visiting
  [{:keys [providers] :as container} component-key visiting]
  (when (contains? visiting component-key)
    (throw (ex-info (str "Circular dependency detected for: " component-key)
                    {:component component-key
                     :chain (conj visiting component-key)})))
  (let [spec (or (get providers component-key)
                 (throw (ex-info (str "No component registered for: " component-key)
                                 {:component component-key
                                  :available (keys providers)})))
        next-visiting (conj visiting component-key)
        resolved-deps (into {}
                            (map (fn [[field-k dep-k]]
                                   [field-k (resolve-with-visiting container
                                                                   dep-k
                                                                   next-visiting)]))
                            (:inject spec))]
    (create-object (:type spec) resolved-deps)))

(defn resolve-component
  "Собирает экземпляр компонента по ключу component-key,
   рекурсивно подставляя зависимости и проверяя наличие циклов."
  [container component-key]
  (resolve-with-visiting container component-key #{}))