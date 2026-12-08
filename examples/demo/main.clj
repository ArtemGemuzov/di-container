(ns demo.main
  (:require [demo.application :as application]
            [demo.console-logger]
            [demo.hello-app]
            [demo.logger :as logger]
            [di.core :as di])
  (:import [demo.console_logger ConsoleLogger]
           [demo.hello_app HelloApp Request]))

(defn -main [& _]
  (let [registry (di/registry
                  [(di/component {:type ConsoleLogger
                                  :provides logger/ILogger
                                  :scope :singleton})
                   (di/component {:type HelloApp
                                  :provides application/IApplication
                                  :inject {:logger logger/ILogger}
                                  :scope :singleton})
                   (di/component {:type Request
                                  :provides :request
                                  :inject {:app application/IApplication}
                                  :scope :transient})])
        container (di/create-container registry)
        app (di/resolve-component container application/IApplication)]
    (application/run app (di/resolve-component container :request))
    (application/run app (di/resolve-component container :request))))
