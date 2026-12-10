(ns demo.main-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [demo.main :as demo]))

(deftest demo-runs-test
  (let [lines (str/split-lines (with-out-str (demo/-main)))]
    (is (= 2 (count lines)))
    (is (every? #(re-matches #"App @[0-9a-f]{8}, request @[0-9a-f]{8}" %)
                lines))))
