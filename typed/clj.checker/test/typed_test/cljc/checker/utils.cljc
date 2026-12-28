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
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :scittle [scittle.testing :refer [deftest is testing]])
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
