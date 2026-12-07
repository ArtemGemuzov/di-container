(ns di.core
  (:require [clojure.string :as str])
  (:import [clojure.lang Reflector]))

(defn- record-fields
  "Возвращает множество полей записи defrecord,
   либо nil, если у класса нет статического метода getBasis"
  [^Class record-class]
  (when (instance? Class record-class)
    (try
      (when-let [basis (Reflector/invokeStaticMethod record-class
                                                     "getBasis"
                                                     (object-array 0))]
        (set (map keyword basis)))
      (catch IllegalArgumentException _
        nil))))

(defn- validate-component-args!
  "Проверяет обязательные параметры и корректность карты :inject"
  [type provides inject]
  (when (nil? type)
    (throw (ex-info "Component :type is required"
                    {:field :type
                     :expected :non-nil
                     :actual nil})))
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
  (when-let [allowed-fields (record-fields type)]
    (let [invalid-keys (remove allowed-fields (keys inject))]
      (when (seq invalid-keys)
        (throw (ex-info "Invalid :inject keys for record type"
                        {:type type
                         :expected-fields allowed-fields
                         :invalid-keys (vec invalid-keys)}))))))

(defn component
  "Создаёт и валидирует описание компонента
   Принимает карту с ключами :type, :provides и опциональным :inject (по умолчанию {})"
  [{:keys [type provides inject] :or {inject {}}}]
  (validate-component-args! type provides inject)
  {:type type
   :provides provides
   :inject inject})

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
  {:providers registry})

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
  [k]
  (cond
    (instance? clojure.lang.Named k) (name k)
    (class? k) (.getName ^Class k)
    :else (str k)))

(defn- resolve-with-path
  [providers component-key path]
  (when-let [cycle-chain (find-cycle-chain path component-key)]
    (let [chain-str (str/join " -> " (map format-key cycle-chain))]
      (throw (ex-info (str "Circular dependency detected: " chain-str)
                      {:component component-key
                       :chain cycle-chain}))))
  (let [spec (or (get providers component-key)
                 (throw (ex-info (str "No component registered for: " (format-key component-key))
                                 {:component component-key
                                  :available (keys providers)})))
        next-path (conj path component-key)
        resolved-deps (into {}
                            (map (fn [[field dep]]
                                   [field (resolve-with-path providers dep next-path)]))
                            (:inject spec))]
    (create-object (:type spec) resolved-deps)))

(defn resolve-component
  "Собирает свежий экземпляр компонента по ключу component-key,
   рекурсивно подставляя зависимости и проверяя наличие циклических зависимостей"
  [{:keys [providers]} component-key]
  (resolve-with-path providers component-key []))