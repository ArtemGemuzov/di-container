(ns di.demo-test
  (:require [clojure.test :refer [deftest is testing]]
            [demo.application :as application]
            [demo.console-logger]
            [demo.hello-app]
            [demo.logger :as logger]
            [di.core :as di])
  (:import [demo.console_logger ConsoleLogger]
           [demo.hello_app HelloApp]))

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