(ns di.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [demo.application :as application]
            [demo.console-logger]
            [demo.hello-app]
            [demo.logger :as logger]
            [di.core :as di])
  (:import [demo.console_logger ConsoleLogger]
           [demo.hello_app HelloApp]))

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
  (testing "Создаёт компонент с дефолтным :inject"
    (let [c (di/component {:type DummyLogger :provides :logger})]
      (is (= {:type DummyLogger
              :provides :logger
              :inject {}}
             c))))

  (testing "Создаёт компонент с явным :inject"
    (let [c (di/component {:type DummyRepo
                           :provides :repo
                           :inject {:logger :logger}})]
      (is (= {:logger :logger} (:inject c)))))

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
      (is (= {:providers reg} container))))

  (testing "Запрещает дубликаты по :provides"
    (let [c1 (di/component {:type DummyLogger :provides :logger})
          c2 (di/component {:type DummyLogger :provides :logger})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Duplicate component registration"
                            (di/registry [c1 c2]))))))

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
                         (di/component {:type DummyRepo :provides :repo :inject {:logger :logger}})]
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

  (testing "Обнаруживает циклические зависимости и не падает на ключах-протоколах"
    (let [ab-container (-> [(di/component {:type CycleA :provides :a :inject {:b :b}})
                            (di/component {:type CycleB :provides :b :inject {:a :a}})]
                           di/registry
                           di/create-container)
          self-container (-> [(di/component {:type SelfCycle :provides :s :inject {:self :s}})]
                             di/registry
                             di/create-container)
          proto-cycle-container (-> [(di/component {:type ProtoCycleA
                                                    :provides TestLogger
                                                    :inject {:b TestApp}})
                                     (di/component {:type ProtoCycleB
                                                    :provides TestApp
                                                    :inject {:a TestLogger}})]
                                    di/registry
                                    di/create-container)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected"
                            (di/resolve-component ab-container :a)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected"
                            (di/resolve-component self-container :s)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected"
                            (di/resolve-component proto-cycle-container TestApp))))))

(deftest demo-application-test
  (testing "Собирает и запускает пример приложения из demo"
    (let [reg (di/registry
               [(di/component {:type ConsoleLogger
                               :provides logger/ILogger})
                (di/component {:type HelloApp
                               :provides application/IApplication
                               :inject {:logger logger/ILogger}})])
          container (di/create-container reg)
          app (di/resolve-component container application/IApplication)
          output (with-out-str (application/run app))]
      (is (satisfies? application/IApplication app))
      (is (satisfies? logger/ILogger (:logger app)))
      (is (= (str "Application started" (System/lineSeparator)) output)))))