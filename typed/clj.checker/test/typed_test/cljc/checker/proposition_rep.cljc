;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.proposition-rep
  "Platform-independent tests for typed.cljc.checker.proposition-rep. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.impl-protocols :as p]
            [typed.cljc.checker.proposition-rep :as fr]
            [typed.cljc.checker.type-rep :as r]))

(deftest proposition-predicate-test
  (testing "the constant propositions are propositions"
    (is (fr/Proposition? fr/-top))
    (is (fr/Proposition? fr/-bot))
    (is (fr/Proposition? fr/-no-proposition)))
  (testing "values that are not propositions are not"
    (is (not (fr/Proposition? 1)))
    (is (not (fr/Proposition? nil)))))

(deftest infer-top-test
  (testing "the inference marker is kept only on the metadata-tagged top"
    (is (fr/infer-top? fr/-infer-top))
    (is (not (fr/infer-top? fr/-top)))))

(deftest name-ref-test
  (testing "symbols and non-negative integers are name refs"
    (is (fr/name-ref? 'x))
    (is (fr/name-ref? 0))
    (is (not (fr/name-ref? -1)))
    (is (not (fr/name-ref? "x")))))

(deftest and-or-test
  (testing "conjunction and disjunction are built from propositions"
    (is (fr/AndProposition? (fr/make-AndProposition fr/-top fr/-bot)))
    (is (fr/OrProposition? (fr/make-OrProposition fr/-top fr/-bot)))))

;; Scittle: instance? is false for a deftype with a field named `type` (both
;; TypeProposition and NotTypeProposition have one), so the predicates fail
;; there. Runs on the JVM only until Scittle handles that field name.
#?(:clj (do
(deftest type-proposition-test
  (testing "equal-paths? compares the id and path of type propositions"
    (let [p1 (fr/TypeProposition-maker r/-any nil 'x)
          p2 (fr/TypeProposition-maker r/-nil nil 'x)
          p3 (fr/TypeProposition-maker r/-any nil 'y)]
      (is (fr/equal-paths? p1 p2))
      (is (not (fr/equal-paths? p1 p3)))
      (is (= 'x (fr/proposition-id p1)))
      (is (nil? (fr/proposition-path p1))))))
))

(deftest propositionset-test
  (testing "a proposition set returns its then and else propositions"
    (let [ps (fr/PropositionSet-maker fr/-top fr/-bot)]
      (is (fr/PropositionSet? ps))
      (is (= fr/-top (p/then-proposition ps)))
      (is (= fr/-bot (p/else-proposition ps))))))
