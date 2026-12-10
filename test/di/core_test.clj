(ns di.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [di.core :as di])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(defprotocol TestLogger
  (test-log [this msg]))

(defprotocol TestApp
  (test-run [this]))

(defrecord DummyLogger [])
(defrecord DummyRepo [logger])
(defrecord DummyService [repo])
(defrecord BranchA [logger])
(defrecord BranchB [logger])
(defrecord DiamondApp [a b])
(defrecord CycleA [b])
(defrecord CycleB [a])
(defrecord SelfCycle [self])
(defrecord ProtoLogger []
  TestLogger
  (test-log [_ msg] (str "LOG: " msg)))
(defrecord ProtoApp [logger]
  TestApp
  (test-run [_] (test-log logger "ok")))
(defrecord ProtoCycleA [b])
(defrecord ProtoCycleB [a])

(deftest component-creation-and-validation-test
  (testing "Создаёт компонент со значениями :inject и :scope по умолчанию"
    (let [c (di/component {:type DummyLogger :provides :logger})]
      (is (= {:type DummyLogger
              :provides :logger
              :inject {}
              :scope :transient}
             c))))

  (testing "Создаёт компонент с явным :inject"
    (let [c (di/component {:type DummyRepo
                           :provides :repo
                           :inject {:logger :logger}})]
      (is (= {:logger :logger} (:inject c)))))

  (testing "Отклоняет недопустимые значения :scope"
    (doseq [scope [:unknown nil]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Component :scope"
                            (di/component {:type DummyLogger
                                           :provides :logger
                                           :scope scope})))))

  (testing "Падает при отсутствии обязательных полей или неверном :inject"
    (is (thrown? clojure.lang.ExceptionInfo (di/component {:provides :logger})))
    (is (thrown? clojure.lang.ExceptionInfo (di/component {:type DummyLogger})))
    (is (thrown? clojure.lang.ExceptionInfo (di/component {:type DummyLogger
                                                           :provides :logger
                                                           :inject [:logger]}))))

  (testing "Запрещает обычные Java-классы и не-defrecord типы в :type"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Component :type must be a defrecord class"
                          (di/component {:type String
                                         :provides :java-string})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Component :type must be a defrecord class"
                          (di/component {:type Object
                                         :provides :java-object}))))

  (testing "Ловит опечатку в ключах :inject через getBasis"
    (is (thrown? clojure.lang.ExceptionInfo (di/component {:type DummyRepo
                                                           :provides :repo
                                                           :inject {:loger :logger}})))))

(deftest registry-and-container-test
  (testing "Строит реестр и контейнер"
    (let [c1 (di/component {:type DummyLogger :provides :logger})
          c2 (di/component {:type DummyRepo :provides :repo :inject {:logger :logger}})
          reg (di/registry [c1 c2])
          container (di/create-container reg)]
      (is (= {:logger c1 :repo c2} reg))
      (is (= reg (:providers container)))))

  (testing "Запрещает дубликаты по :provides"
    (let [c1 (di/component {:type DummyLogger :provides :logger})
          c2 (di/component {:type DummyLogger :provides :logger})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Duplicate component registration"
                            (di/registry [c1 c2]))))))

(deftest create-container-cycle-test
  (testing "Обнаруживает цикл в отдельной ветви реестра при создании контейнера"
    (let [registry (di/registry [(di/component {:type DummyLogger :provides :logger})
                                 (di/component {:type CycleA :provides :a :inject {:b :b} :scope :singleton})
                                 (di/component {:type CycleB :provides :b :inject {:a :a}})])]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected"
                            (di/create-container registry)))))

  (testing "Обнаруживает зависимость компонента от самого себя"
    (let [registry (di/registry [(di/component {:type SelfCycle :provides :s :inject {:self :s}})])]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected: :s -> :s"
                            (di/create-container registry)))))

  (testing "Обнаруживает цикл с ключами-протоколами"
    (let [registry (di/registry [(di/component {:type ProtoCycleA :provides TestLogger :inject {:b TestApp}})
                                 (di/component {:type ProtoCycleB :provides TestApp :inject {:a TestLogger}})])]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected"
                            (di/create-container registry)))))

  (testing "Показывает namespace ключей в цикле и сохраняет полный путь"
    (let [registry (di/registry [(di/component {:type DummyRepo
                                                :provides :app
                                                :inject {:logger :auth/service}})
                                 (di/component {:type CycleA
                                                :provides :auth/service
                                                :inject {:b :billing/service}})
                                 (di/component {:type CycleB
                                                :provides :billing/service
                                                :inject {:a :auth/service}})])
          error (try
                  (di/create-container (into (sorted-map) registry))
                  nil
                  (catch clojure.lang.ExceptionInfo error
                    error))]
      (is (= "Circular dependency detected: :auth/service -> :billing/service -> :auth/service"
             (some-> error ex-message)))
      (is (= {:component :auth/service
              :chain [:auth/service :billing/service :auth/service]
              :resolution-path [:app :auth/service :billing/service :auth/service]}
             (some-> error ex-data))))))

(defn- await-monitor-block [^Thread thread]
  (let [deadline (+ (System/nanoTime) 5000000000)]
    (loop []
      (cond
        (= Thread$State/BLOCKED (.getState thread)) true
        (>= (System/nanoTime) deadline) false
        :else (do (Thread/sleep 1) (recur))))))

(deftest independent-singletons-build-in-parallel-test
  (let [container (-> [(di/component {:type DummyLogger :provides :a :scope :singleton})
                       (di/component {:type DummyLogger :provides :b :scope :singleton})]
                      di/registry
                      di/create-container)
        create-object @#'di.core/create-object
        started (CountDownLatch. 2)
        finish (promise)]
    (with-redefs [di.core/create-object (fn [type deps]
                                         (.countDown started)
                                         @finish
                                         (create-object type deps))]
      (let [a (future (di/resolve-component container :a))
            b (future (di/resolve-component container :b))]
        (try
          (is (.await started 5 TimeUnit/SECONDS)
              "Оба конструктора должны начать работу до завершения любого из них")
          (finally
            (deliver finish true)))
        (is (instance? DummyLogger (deref a 5000 nil)))
        (is (instance? DummyLogger (deref b 5000 nil)))))))

(deftest resolve-component-test
  (testing "Собирает цепочку зависимостей из нескольких уровней"
    (let [container (-> [(di/component {:type DummyLogger :provides :logger})
                         (di/component {:type DummyRepo :provides :repo :inject {:logger :logger}})
                         (di/component {:type DummyService :provides :service :inject {:repo :repo}})]
                        di/registry
                        di/create-container)
          service (di/resolve-component container :service)]
      (is (instance? DummyService service))
      (is (instance? DummyRepo (:repo service)))
      (is (instance? DummyLogger (:logger (:repo service))))))

  (testing "Собирает компоненты с ключами-протоколами"
    (let [container (-> [(di/component {:type ProtoLogger :provides TestLogger})
                         (di/component {:type ProtoApp :provides TestApp :inject {:logger TestLogger}})]
                        di/registry
                        di/create-container)
          app (di/resolve-component container TestApp)]
      (is (satisfies? TestApp app))
      (is (= "LOG: ok" (test-run app)))))

  (testing "Не путает ромбовидные зависимости с циклом"
    (let [container (-> [(di/component {:type DummyLogger :provides :logger})
                         (di/component {:type BranchA :provides :a :inject {:logger :logger}})
                         (di/component {:type BranchB :provides :b :inject {:logger :logger}})
                         (di/component {:type DiamondApp :provides :app :inject {:a :a :b :b}})]
                        di/registry
                        di/create-container)
          app (di/resolve-component container :app)]
      (is (instance? DiamondApp app))
      (is (instance? BranchA (:a app)))
      (is (instance? BranchB (:b app)))
      (is (instance? DummyLogger (:logger (:a app))))
      (is (instance? DummyLogger (:logger (:b app))))))

  (testing "Возвращает новый экземпляр сам по себе и для зависимостей (transient)"
    (let [container (-> [(di/component {:type DummyLogger :provides :logger})
                         (di/component {:type DummyRepo
                                        :provides :repo
                                        :inject {:logger :logger}
                                        :scope :transient})]
                        di/registry
                        di/create-container)
          r1 (di/resolve-component container :repo)
          r2 (di/resolve-component container :repo)]
      (is (not (identical? r1 r2)))
      (is (not (identical? (:logger r1) (:logger r2))))))

  (testing "Бросает ошибку при незарегистрированном компоненте"
    (let [container (di/create-container {})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"No component registered"
                            (di/resolve-component container :missing)))))

  (testing "Переиспользует singleton в пределах одного ключа и контейнера"
    (let [registry (di/registry [(di/component {:type DummyLogger :provides :logger :scope :singleton})
                                 (di/component {:type DummyLogger :provides :other-logger :scope :singleton})
                                 (di/component {:type DummyRepo :provides :repo :inject {:logger :logger}})])
          container (di/create-container registry)
          repo (di/resolve-component container :repo)
          logger (:logger repo)]
      (is (identical? logger (di/resolve-component container :logger)))
      (is (identical? logger (:logger (di/resolve-component container :repo))))
      (is (not (identical? logger (di/resolve-component container :other-logger))))
      (is (not (identical? logger (di/resolve-component (di/create-container registry) :logger))))))

  (testing "Разрешает зависимости singleton с учётом их :scope"
    (doseq [scope [:singleton :transient]]
      (testing (str "Singleton с зависимостью " scope)
        (let [container (-> [(di/component {:type DummyLogger :provides :logger :scope scope})
                             (di/component {:type DummyRepo
                                            :provides :repo
                                            :inject {:logger :logger}
                                            :scope :singleton})]
                            di/registry
                            di/create-container)
              first-request (future (di/resolve-component container :repo))
              repo (deref first-request 5000 nil)]
          (when (is (instance? DummyRepo repo))
            (let [logger (:logger repo)
                  same-repo (di/resolve-component container :repo)
                  direct-logger (di/resolve-component container :logger)]
              (is (instance? DummyLogger logger))
              (is (identical? repo same-repo))
              (is (identical? logger (:logger same-repo)))
              (case scope
                :singleton (is (identical? logger direct-logger))
                :transient (do
                             (is (not (identical? logger direct-logger)))
                             (is (not (identical? direct-logger (di/resolve-component container :logger))))))))))))

  (testing "Повторяет создание singleton после ошибки"
    (let [container (-> [(di/component {:type DummyLogger :provides :logger :scope :singleton})]
                        di/registry
                        di/create-container)
          create-object @#'di.core/create-object
          attempts (atom 0)]
      (with-redefs-fn {#'di.core/create-object (fn [type deps]
                                               (when (= 1 (swap! attempts inc))
                                                 (throw (ex-info "Simulated construction failure" {})))
                                               (create-object type deps))}
        (fn []
          (is (thrown-with-msg? clojure.lang.ExceptionInfo
                                #"Simulated construction failure"
                                (di/resolve-component container :logger)))
          (let [retry-request (future (di/resolve-component container :logger))
                logger (deref retry-request 5000 nil)]
            (when (is (instance? DummyLogger logger))
              (is (identical? logger (di/resolve-component container :logger))))
            (is (= 2 @attempts)))))))

  (testing "Создаёт singleton один раз при конкурентном первом разрешении"
    (let [container (-> [(di/component {:type DummyLogger :provides :logger :scope :singleton})]
                        di/registry
                        di/create-container)
          create-object @#'di.core/create-object
          attempts (atom 0)
          construction-started (promise)
          finish-construction (promise)
          second-thread (promise)]
      (with-redefs-fn {#'di.core/create-object (fn [type deps]
                                               (swap! attempts inc)
                                               (deliver construction-started true)
                                               @finish-construction
                                               (create-object type deps))}
        (fn []
          (let [first-request (future (di/resolve-component container :logger))]
            (try
              (when (is (true? (deref construction-started 5000 nil)))
                (let [second-request (future
                                       (deliver second-thread (Thread/currentThread))
                                       (di/resolve-component container :logger))
                      thread (deref second-thread 5000 nil)]
                  ;; Второй поток должен дойти до монитора, пока кеш ещё пуст.
                  (is (and thread (await-monitor-block thread)))
                  (deliver finish-construction true)
                  (let [first-logger (deref first-request 5000 nil)
                        second-logger (deref second-request 5000 nil)]
                    (is (instance? DummyLogger first-logger))
                    (is (identical? first-logger second-logger))
                    (is (= 1 @attempts)))))
              (finally
                (deliver finish-construction true)))
            (deref first-request 5000 nil))))))

  (testing "Возвращает готовый singleton во время создания другого"
    (let [container (-> [(di/component {:type DummyLogger :provides :logger :scope :singleton})
                         (di/component {:type DummyRepo :provides :repo :scope :singleton})]
                        di/registry
                        di/create-container)
          logger (di/resolve-component container :logger)
          create-object @#'di.core/create-object
          construction-started (promise)
          finish-construction (promise)]
      (with-redefs-fn {#'di.core/create-object (fn [type deps]
                                               (when (= DummyRepo type)
                                                 (deliver construction-started true)
                                                 @finish-construction)
                                               (create-object type deps))}
        (fn []
          (let [repo-request (future (di/resolve-component container :repo))]
            (try
              (when (is (true? (deref construction-started 5000 nil)))
                (let [logger-request (future (di/resolve-component container :logger))]
                  (is (identical? logger (deref logger-request 5000 nil)))))
              (finally
                (deliver finish-construction true)))
            (is (instance? DummyRepo (deref repo-request 5000 nil)))))))))
