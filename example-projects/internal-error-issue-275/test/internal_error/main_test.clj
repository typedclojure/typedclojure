(ns internal-error.main-test
  (:require [clojure.core.typed :as t]
            [clojure.test :refer [deftest is]]))

(deftest internal-error-reported-test
  (let [{:keys [ex type-errors]} (t/check-ns-info 'internal-error.main)]
    (is (nil? ex))
    (is (= 1 (count type-errors)))
    (is (re-find #"No bounds" (:message (first type-errors))))))
