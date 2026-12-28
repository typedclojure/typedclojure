;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.runtime
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [scittle.testing :refer [deftest is testing]])
            [typed.scittle :as t]
            [typed.scittle.runtime :as rt]))

;; Unqualified names are qualified when the namespace is loaded, so they are
;; resolved against this namespace (not against *ns* at test run time).
(rt/ann a-var Long)
(rt/ann b-var (Vector Long))
(rt/ann other-ns/c-var String)

(deftest ann-test
  (testing "an unqualified name is qualified in the current namespace"
    (is (= 'Long (rt/annotation 'typed-test.scittle.runtime/a-var))))
  (testing "the type is stored unevaluated"
    (is (= '(Vector Long) (rt/annotation 'typed-test.scittle.runtime/b-var))))
  (testing "a qualified name is kept as written"
    (is (= 'String (rt/annotation 'other-ns/c-var))))
  (testing "ann returns the qualified name of the var"
    (is (= 'typed-test.scittle.runtime/d-var
           (rt/register-ann! 'typed-test.scittle.runtime/d-var 'Keyword)))))

(deftest annotation-test
  (testing "an unannotated var has no annotation"
    (is (nil? (rt/annotation 'typed-test.scittle.runtime/never-annotated))))
  (testing "annotations lists what was registered"
    (is (contains? (rt/annotations) 'typed-test.scittle.runtime/a-var))))

;; typed.scittle/ann is the user-facing macro; it expands to the runtime's ann.
(t/ann scittle-var (Vector Long))

(deftest scittle-ann-test
  (testing "typed.scittle/ann registers through the runtime"
    (is (= '(Vector Long)
           (rt/annotation 'typed-test.scittle.runtime/scittle-var)))))
