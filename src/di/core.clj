(ns di.core
  (:require [clojure.string :as str]))

(defn component [{:keys [type provides inject] :or {inject {}}}]
  ; Проверка компонента и единообразие параметров, чтобы
  ; если вдруг добавим что-то (например синглтоны), то не менять весь main 
  {:pre [(some? type) (some? provides) (map? inject)]}
  {:type type
   :provides provides
   :inject inject})

(defn registry [components]
  (into {}
        (map (fn [{:keys [provides] :as comp}]
               [provides comp]))
        components))

(defn create-container [reg]
  {:providers reg})

(defn- create-object [^Class record-class deps-map]
  ; Создание объекта
  (let [full-name (.getName record-class)
        last-dot (.lastIndexOf full-name ".")
        pkg-name (subs full-name 0 last-dot)
        simple-name (subs full-name (inc last-dot))
        clj-ns (-> pkg-name
                   (str/replace "_" "-")
                   symbol)
        _ (require clj-ns)
        factory-sym (symbol (name clj-ns) (str "map->" simple-name))
        factory-fn (or (resolve factory-sym)
                       (throw (ex-info (str "Factory function not found: " factory-sym)
                                       {:type record-class
                                        :factory factory-sym})))]
    (factory-fn deps-map)))

(defn resolve-component
  ; Сборка экземпляра компонента по ключу component-key,
  ; рекурсивно подставляя зависимости и проверяя наличие циклов.
  ([container component-key]
   (resolve-component container component-key #{}))
  ([{:keys [providers] :as container} component-key visiting]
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
                                    [field-k (resolve-component container
                                                                dep-k
                                                                next-visiting)]))
                             (:inject spec))]
     (create-object (:type spec) resolved-deps))))