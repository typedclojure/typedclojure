;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.contract-utils
  "Platform-independent tests for clojure.core.typed.contract-utils and its
  platform-specific companion. The same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [clojure.core.typed.contract-utils :as con]
            [clojure.core.typed.coerce-utils :as coerce]))

(deftest hvector-c-test
  (testing "a vector whose elements match the constraints in order"
    (is ((con/hvector-c? number? keyword?) [1 :a]))
    (is (not ((con/hvector-c? number? keyword?) [1 1])))
    (is (not ((con/hvector-c? number? keyword?) (list 1 :a)))))
  (testing "no constraints accepts any vector"
    (is ((con/hvector-c?) [])))
  (testing "an empty constraint list over a non-vector fails"
    (is (not ((con/hvector-c? number?) "x")))))

(deftest hmap-c-test
  (let [c (con/hmap-c? :a number? (con/optional :b) keyword?)]
    (testing "mandatory keys must be present and match"
      (is (c {:a 1}))
      (is (c {:a 1 :b :x}))
      (is (not (c {:b :x})))
      (is (not (c {:a :no}))))
    (testing "optional keys may be absent, but must match when present"
      (is (not (c {:a 1 :b 2}))))))

(deftest set-vec-hash-c-test
  (is ((con/set-c? number?) #{1 2}))
  (is (not ((con/set-c? number?) #{1 :a})))
  (is (not ((con/set-c? number?) [1 2])))
  (is ((con/vec-c? number?) [1 2]))
  (is (not ((con/vec-c? number?) (list 1 2))))
  (is ((con/hash-c? keyword? number?) {:a 1}))
  (is (not ((con/hash-c? keyword? number?) {"a" 1}))))

(deftest sequential-and-misc-c-test
  (is ((con/sequential-c? number?) (list 1 2)))
  (is ((con/sequential-c? number?) [1 2]))
  (is (not ((con/sequential-c? number?) [1 :a])))
  (is (con/nne-seq? nil))
  (is (con/nne-seq? (list 1)))
  (is (not (con/nne-seq? [])))
  (is ((con/=-c? 1 1) 1))
  (is (not ((con/=-c? 1 2) 1)))
  (is (con/local-sym? 'x))
  (is (not (con/local-sym? 'a/b))))

(deftest reduced-c-test
  (is ((con/reduced-c? number?) (reduced 1)))
  (is (not ((con/reduced-c? number?) 1)))
  (is ((con/maybe-reduced-c? number?) 1))
  (is ((con/maybe-reduced-c? number?) (reduced 1)))
  (is (not ((con/maybe-reduced-c? number?) (reduced :a)))))

(deftest coerce-utils-test
  (is (= :x/y (coerce/sym->kw 'x/y)))
  (is (= 'a/b (coerce/kw->symbol :a/b))))
