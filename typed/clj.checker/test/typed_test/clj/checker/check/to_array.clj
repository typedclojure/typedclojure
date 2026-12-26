(ns ^:typed.clojure typed-test.clj.checker.check.to-array
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

;; to-array special, see typed.clj.checker.check.special.to-array

(deftest to-array-test
  (testing "map destructuring expands to to-array, whatever the type of the map"
    (is-tc-e (t/fn [m :- (t/Map t/Keyword t/Any)]
               (let [{:keys [a]} m]
                 a)))
    (is-tc-e (t/fn [m :- t/Any]
               (let [{:keys [a]} m]
                 a))))
  (testing "to-array of an argument that is not a seq of keyword args"
    (is-tc-e (t/fn [x :- t/Any]
               (to-array x)))
    (is-tc-e (t/fn [x :- (t/Map t/Keyword t/Any)]
               (to-array x)))
    (is-tc-err (t/fn [x :- t/Any]
                 (t/ann-form (to-array x) t/Int)))))
