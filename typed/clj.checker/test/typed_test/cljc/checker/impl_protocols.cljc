;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.impl-protocols
  "Tests for typed.cljc.checker.impl-protocols. The same assertions run on the JVM,
  where the predicates test interface membership, and under Scittle, where they
  test protocol satisfaction. A type implements a protocol by listing it in
  :methods."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.impl-protocols :as p]
            [typed.cljc.checker.utils :as u]))

(u/defspecial thing)

(def-thing Scope [] "A scope." [] :methods [p/IScope])

(def-thing Prop [] "A proposition." [] :methods [p/IProposition])

(def-thing PropSet [] "A proposition set, with then and else branches." []
  :methods [p/IPropositionSet
            (then-proposition [this] :then)
            (else-proposition [this] :else)])

(def-thing Bare [] "A type that implements no protocol." [])

(deftest predicate-membership-test
  (testing "a type that lists a protocol in :methods satisfies its predicate"
    (is (p/IScope? (Scope-maker)))
    (is (p/IProposition? (Prop-maker)))
    (is (p/IPropositionSet? (PropSet-maker))))
  (testing "a type satisfies only the predicates of the protocols it lists"
    (is (not (p/IProposition? (Scope-maker))))
    (is (not (p/IScope? (Prop-maker))))
    (is (not (p/IPropositionSet? (Prop-maker)))))
  (testing "a type that lists no protocol satisfies none"
    (is (not (p/IScope? (Bare-maker))))
    (is (not (p/IProposition? (Bare-maker)))))
  (testing "values that are not types satisfy none"
    (is (not (p/IScope? 1)))
    (is (not (p/IProposition? nil)))
    (is (not (p/IRObject? "x")))))

(deftest protocol-methods-test
  (testing "the methods of a protocol implemented by a type"
    (is (= :then (p/then-proposition (PropSet-maker))))
    (is (= :else (p/else-proposition (PropSet-maker))))))
