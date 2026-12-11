(ns launch
  (:require [clojure.java.io :as io])
  (:import [clojure.lang Compiler RT]
           [javax.tools ToolProvider]))

(defn -main []
  (let [compiler (ToolProvider/getSystemJavaCompiler)
        classes (io/file "target/classes")
        args ["-classpath" (System/getProperty "java.class.path")
              "-d" (.getPath classes)
              "examples/java/demo/ILogger.java"
              "examples/java/demo/GreetingService.java"]]
    (when-not compiler
      (throw (ex-info "Running the Java example requires a JDK" {})))
    (when-not (zero? (.run compiler nil nil nil (into-array String args)))
      (throw (ex-info "Java example compilation failed" {})))
    (let [loader (RT/makeClassLoader)]
      (.addURL loader (.toURL (.toURI classes)))
      (with-bindings {Compiler/LOADER loader}
        ((requiring-resolve 'main/-main))))))
