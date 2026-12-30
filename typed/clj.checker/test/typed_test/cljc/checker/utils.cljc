;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.utils
  "Tests for typed.cljc.checker.utils. The same assertions run on the JVM, with
  clojure.test, and under Scittle, with scittle.testing (see script/test-scittle).
  Only platform-independent behaviour is tested here."
  (:require [#?(:scittle scittle.testing :default clojure.test) :refer [deftest is testing]]
            [typed.cljc.checker.utils :as u]))

(u/defspecial thing)

(def-thing Pt [x y] "A point." [])

(deftest def-type-maker-test
  (testing "the maker and the predicate"
    (is (Pt? (Pt-maker 1 2)))
    (is (not (Pt? [1 2])))
    (is (= 1 (:x (Pt-maker 1 2))))
    (is (= 2 (get (Pt-maker 1 2) :y)))
    (is (thrown? Exception (get (Pt-maker 1 2) :z)) "a key that is not a field throws")))

(deftest def-type-equality-test
  (testing "values with equal fields are equal and hash alike"
    (is (= (Pt-maker 1 2) (Pt-maker 1 2)))
    (is (= (hash (Pt-maker 1 2)) (hash (Pt-maker 1 2))))
    (is (not= (Pt-maker 1 2) (Pt-maker 1 3)))))

(deftest def-type-metadata-test
  (testing "with-meta sets metadata and keeps the fields"
    (let [p (with-meta (Pt-maker 1 2) {:a 1})]
      (is (= {:a 1} (meta p)))
      (is (= (Pt-maker 1 2) p)))))

(deftest def-type-update-test
  (testing "update-<type> applies a function to a field, and returns an unchanged value as is"
    (let [p (Pt-maker 1 2)]
      (is (= (Pt-maker 2 2) (update-Pt p [:x inc])))
      (is (identical? p (update-Pt p [:x identity]))))))

(deftest def-type-compare-test
  (testing "values are ordered by their fields"
    (is (neg? (compare (Pt-maker 1 2) (Pt-maker 1 3))))
    (is (zero? (compare (Pt-maker 1 2) (Pt-maker 1 2))))))

(deftest pad-right-test
  (is (= [1 2 0 0] (vec (u/pad-right 4 [1 2] 0)))))

;; The options of mk, through def-thing. Each defines its type with one option.

(defprotocol Summed
  (sum-of [this]))

(def-thing Summing [x y] "A type with a method from :methods." []
  :methods [Summed (sum-of [this] (+ x y))])

(deftest def-thing-methods-test
  (testing ":methods implements protocols on the type"
    (is (= 3 (sum-of (Summing-maker 1 2))))))

(def-thing Named [x] "A type whose maker and predicate are renamed." []
  :maker-name make-named
  :pred-name named?)

(deftest def-thing-maker-name-test
  (testing ":maker-name renames the maker, and :pred-name the predicate"
    (is (named? (make-named 1)))
    (is (= 1 (:x (make-named 1))))
    (is (not (named? (Pt-maker 1 2))))))

(def-thing Doubled [x] "A type whose maker computes a field." []
  :computed-fields [x (* 2 x)])

(deftest def-thing-computed-fields-test
  (testing ":computed-fields rebinds a field in the maker, before the constructor"
    (is (= 6 (:x (Doubled-maker 3))))))

(def-thing Positive [x] "A type with an invariant." [(pos? x)])

(deftest def-thing-invariants-test
  (testing "an invariant is asserted by the maker"
    (is (= 1 (:x (Positive-maker 1))))
    (is (thrown? Throwable (Positive-maker -1)) "a negative x violates the invariant")))

(def-thing Typed [x :- Long y :- Long] "Fields may have type annotations." [])

(deftest def-thing-field-annotations-test
  (testing "keyword options after a field are not fields"
    (is (= [1 2] [(:x (Typed-maker 1 2)) (:y (Typed-maker 1 2))]))
    (is (thrown? Throwable (get (Typed-maker 1 2) :long)) "only x and y are fields")))

(def-thing Compared [x] "A type compared by a coerced field." []
  :compare-self {x str})

(deftest def-thing-compare-self-test
  (testing ":compare-self orders values by the coerced field"
    ;; As strings, "10" sorts before "9".
    (is (neg? (compare (Compared-maker 10) (Compared-maker 9))))
    (is (neg? (compare (Compared-maker 1) (Compared-maker 2))))))
