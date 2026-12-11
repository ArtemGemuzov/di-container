(ns console-logger
  (:import [demo ILogger]))

(defrecord ConsoleLogger []
  ILogger
  (log [_ message] (println message)))
