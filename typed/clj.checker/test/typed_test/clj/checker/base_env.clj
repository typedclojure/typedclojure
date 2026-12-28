(ns ^:typed.clojure typed-test.clj.checker.base-env
  (:require [clojure.test :refer [deftest is]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

(deftest persistent-queue-empty-test
  (let [e clojure.lang.PersistentQueue/EMPTY]
    (is (= 0 (count e)))
    (is (empty? e))
    (is (nil? (seq e)))
    (is (nil? (peek e)))
    (is (= [] (vec e)))
    (is (= 0 (.size e)))
    (is (.isEmpty e))
    (is (not (.hasNext (.iterator e))))
    (is (= 0 (alength (.toArray e))))
    (is (= e (pop e)))
    (is (= e (empty e))))
  (is-tc-e clojure.lang.PersistentQueue/EMPTY (t/Queue t/Nothing)))
