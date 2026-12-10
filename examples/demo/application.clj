(ns demo.application)

(defprotocol IApplication
  (run [app request]))
