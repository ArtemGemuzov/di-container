(ns di.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [di.core :as di]))

(defrecord DummyLogger [])
(defrecord DummyRepo [logger])
(defrecord DummyService [repo])
(defrecord BranchA [logger])
(defrecord BranchB [logger])
(defrecord DiamondApp [a b])
(defrecord CycleA [b])
(defrecord CycleB [a])
(defrecord SelfCycle [self])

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

  (testing "Обнаруживает циклические зависимости"
    (let [ab-container (-> [(di/component {:type CycleA :provides :a :inject {:b :b}})
                            (di/component {:type CycleB :provides :b :inject {:a :a}})]
                           di/registry
                           di/create-container)
          self-container (-> [(di/component {:type SelfCycle :provides :s :inject {:self :s}})]
                             di/registry
                             di/create-container)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected"
                            (di/resolve-component ab-container :a)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Circular dependency detected"
                            (di/resolve-component self-container :s))))))