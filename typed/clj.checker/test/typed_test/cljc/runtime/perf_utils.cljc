;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.runtime.perf-utils
  "Platform-independent tests for typed.cljc.runtime.perf-utils. The same
  assertions run on the JVM, where the functions iterate with Iterators, and under
  Scittle, where they use clojure.core."
  (:refer-clojure :exclude [some every? reduce repeatedly])
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.runtime.perf-utils :as perf]))

(deftest some-test
  (testing "returns the first truthy result of f"
    (is (= :found (perf/some #(when (= % 2) :found) [1 2 3])))
    (is (= 2 (perf/some #(when (even? %) %) (list 1 2 3 4)))))
  (testing "returns nil when nothing matches"
    (is (nil? (perf/some #(when (= % 9) :found) [1 2 3])))
    (is (nil? (perf/some identity []))))
  (testing "a nil collection gives nil"
    (is (nil? (perf/some identity nil)))))

(deftest every?-test
  (testing "true when f holds for every element"
    (is (true? (perf/every? pos? [1 2 3])))
    (is (true? (perf/every? pos? []))))
  (testing "false as soon as f fails"
    (is (false? (perf/every? pos? [1 -2 3])))))

(deftest vrepeatedly-test
  (testing "calls f n times and returns a vector of the results"
    (let [n (atom 0)]
      (is (= [1 2 3] (perf/vrepeatedly 3 #(swap! n inc))))
      (is (= 3 @n))))
  (testing "zero times gives an empty vector"
    (is (= [] (perf/vrepeatedly 0 (fn [] (throw (ex-info "called" {}))))))))

(deftest reduce-test
  (testing "two collections are walked in step"
    (is (= 50 (perf/reduce (fn [acc a b] (+ acc (* a b))) 0 [1 2] [10 20]))))
  (testing "the shorter collection ends the walk"
    (is (= 10 (perf/reduce (fn [acc a b] (+ acc (* a b))) 0 [1 2 3] [10]))))
  (testing "three collections are walked in step"
    (is (= 6 (perf/reduce (fn [acc a b c] (+ acc a b c)) 0 [1] [2] [3]))))
  (testing "a nil collection gives init"
    (is (= :init (perf/reduce (fn [acc a b] acc) :init nil [1])))
    (is (= :init (perf/reduce (fn [acc a b c] acc) :init [1] nil [3]))))
  (testing "reduced stops the walk early"
    (is (= 1 (perf/reduce (fn [acc a b] (reduced acc)) 1 [1 2] [3 4])))))
