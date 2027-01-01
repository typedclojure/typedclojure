;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.abo
  "Platform-independent tests for typed.cljc.checker.abo (abstraction of
  object, type and proposition names into de Bruijn indices). The same
  assertions run on the JVM and under Scittle, except the TypeProposition
  cases, which run on the JVM only (see proposition_rep.cljc)."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that abstraction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.abo :as abo]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.proposition-rep :as fr]
            [typed.cljc.checker.type-rep :as r]))

(deftest abstract-object-test
  (testing "a path to an abstracted name is replaced by its index"
    (let [res (abo/abstract-object '[x] [0] (obj/-id-path 'x) {})]
      (is (obj/Path? res))
      (is (= 0 (:id res)))))
  (testing "a path to a name that is not abstracted is dropped"
    (is (obj/EmptyObject? (abo/abstract-object '[x] [0] (obj/-id-path 'y) {})))))

(deftest abstract-type-test
  (testing "a type with no abstracted names is unchanged"
    (is (= r/-any (abo/abstract-type '[x] [0] r/-any {})))))

(deftest abo-test
  (testing "the top proposition is unchanged"
    (is (= fr/-top (abo/abo '[x] [0] fr/-top {})))))

(deftest abstract-result-test
  (testing "a result's object is abstracted over the argument names"
    (let [res (r/ret r/-any (fo/-FS fr/-top fr/-top) (obj/-id-path 'x))
          result (abo/abstract-result res '[x] {})]
      (is (r/Result? result))
      (is (= 0 (get-in result [:o :id]))))))

;; Scittle: instance? is false for records with a field named `type`, so the
;; TypeProposition cases run on the JVM only.
#?(:clj
(deftest abo-type-proposition-test
  (testing "a type proposition about an abstracted name is re-indexed"
    (let [f (fr/TypeProposition-maker r/-nil nil 'x)
          res (abo/abo '[x] [0] f {})]
      (is (fr/TypeProposition? res))
      (is (= 0 (:id res)))))
  ;; (is Any x) simplifies to top on its own, so use nil to keep the proposition
  (testing "a type proposition about a name that is not abstracted becomes top"
    (let [f (fr/TypeProposition-maker r/-nil nil 'y)]
      (is (= fr/-top (abo/abo '[x] [0] f {})))))))
