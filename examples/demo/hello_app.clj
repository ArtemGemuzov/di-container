(ns demo.hello-app
  (:require [demo.application :as application]
            [demo.logger :as logger]))

(defrecord Request [app])

(defrecord HelloApp [logger]
  application/IApplication
  (run [_ request]
    (logger/log! logger
                 (format "App @%08x, request @%08x"
                         (System/identityHashCode (:app request))
                         (System/identityHashCode request)))))
