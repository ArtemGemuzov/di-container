(ns greeting-app
  (:require [application])
  (:import [demo GreetingService]))

(defrecord GreetingApp [greeting-service]
  application/IApplication
  (run [_]
    (.greet ^GreetingService greeting-service "Clojure")))
