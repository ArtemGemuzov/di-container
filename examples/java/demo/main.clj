(ns main
  (:require [application]
            [console-logger]
            [greeting-app]
            [di.core :as di])
  (:import [demo GreetingService ILogger]
           [greeting_app GreetingApp]
           [console_logger ConsoleLogger]))

(defn -main []
  (let [container (-> [(di/component {:type ConsoleLogger :provides ILogger})
                       (di/component {:type GreetingService :provides GreetingService})
                       (di/component {:type GreetingApp
                                      :provides application/IApplication
                                      :inject {:greeting-service GreetingService}})]
                      di/registry
                      di/create-container)
        app (di/resolve-component container application/IApplication)]
    (application/run app)))
