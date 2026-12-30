;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.subst-obj
  "Platform-independent tests for typed.cljc.checker.subst-obj. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that the substitution walk falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.fold-rep]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.proposition-rep :as fr]
            [typed.cljc.checker.subst-obj :as so]
            [typed.cljc.checker.type-rep :as r]))

(deftest subst-object-test
  (testing "objects that are not the substituted name are unchanged"
    (let [t (obj/-path nil 1)]
      (is (= t (so/subst-object t 0 (obj/-path nil 2) true {})))))
  (testing "substituting a path for the name renames the path"
    (let [t (obj/-path nil 0)
          res (so/subst-object t 0 (obj/-path nil 5) true {})]
      (is (obj/Path? res))
      (is (= 5 (:id res)))))
  (testing "substituting an empty object for the name yields an empty object"
    (is (obj/EmptyObject? (so/subst-object (obj/-path nil 0) 0 (obj/EmptyObject-maker) true {})))))

;; Scittle: instance? is false for a deftype with a field named `type` (see
;; proposition_rep.cljc), so the TypeProposition cases run on the JVM only.
#?(:clj
(deftest subst-proposition-test
  (testing "a type proposition on the substituted name becomes top when positive"
    (let [f (fr/TypeProposition-maker r/-any nil 0)]
      (is (= fr/-top (so/subst-proposition f 0 (obj/EmptyObject-maker) true {})))))
  (testing "a type proposition on the substituted name becomes bottom when negative"
    (let [f (fr/TypeProposition-maker r/-any nil 0)]
      (is (= fr/-bot (so/subst-proposition f 0 (obj/EmptyObject-maker) false {})))))))
