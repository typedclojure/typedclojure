;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed-test.clj.checker.numeric-equality-test
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

;; `case*` holds its integer constants as Integer, and = compares numbers of
;; the same category across classes.

(deftest case-integer-test
  (testing "the arm of a Long is reachable"
    (is-tc-e (t/fn [k :- Long] :- (t/U Long t/Str) (case k 1 k "other")))
    (is-tc-err (t/fn [k :- Long] :- t/Str (case k 1 k "other")))
    (is-tc-err (t/fn [k :- Short] :- t/Str (case k 1 k "other"))))
  (testing "the constant is a singleton of the class of the target"
    (is-tc-e (t/fn [k :- Long] :- (t/U '1 t/Str) (case k 1 k "other")))
    (is-tc-e (t/fn [k :- Integer] :- (t/U Integer t/Str) (case k 1 k "other")))
    (is-tc-err (t/fn [k :- Integer] :- (t/U Long t/Str) (case k 1 k "other"))))
  (testing "constants that do not fit in an Integer"
    (is-tc-e (t/fn [k :- Long] :- (t/U Long t/Str) (case k 300000000000 k "other")))))

(deftest equality-across-number-classes-test
  (testing "integers"
    (is-tc-err (t/fn [k :- Integer] :- t/Str (if (= k 1) k "other")))
    (is-tc-err (t/fn [k :- Integer] :- t/Str (if (not= k 1) "other" k)))
    (is-tc-err (t/fn [k :- Long] :- t/Str (if (= k 1N) k "other")))
    (is-tc-e (t/fn [k :- Integer] :- (t/U Integer t/Str) (if (= k 1) k "other"))))
  (testing "floating point numbers"
    (is-tc-err (t/fn [k :- Float] :- t/Str (if (= k 1.5) k "other")))
    (is-tc-e (t/fn [k :- Float] :- (t/U Float t/Str) (if (= k 1.5) k "other"))))
  (testing "numbers that are never ="
    ;; (= (float 0.1) 0.1), (= 1.0 1) and (= (byte _) 1000) are false
    (is-tc-e (t/fn [k :- Float] :- t/Str (if (= k 0.1) k "other")))
    (is-tc-e (t/fn [k :- Double] :- t/Str (if (= k 1) k "other")))
    (is-tc-e (t/fn [k :- Byte] :- t/Str (if (= k 1000) k "other")))))
