;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check.with-meta
  "Platform-independent tests for typed.cljc.checker.check.with-meta (checking
  metadata around an expression). The same assertions run on the JVM and under
  Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.with-meta :as wm]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

(deftest visit-tail-pos-test
  (let [f (fn [ast] (assoc ast :visited true))]
    (testing "a leaf expression is visited"
      (is (= {:op :const :visited true}
             (wm/visit-tail-pos {:op :const} f {}))))
    (testing "the tail of a do is visited"
      (is (= {:op :do :statements [{:op :const}] :ret {:op :const :visited true}}
             (wm/visit-tail-pos {:op :do :statements [{:op :const}] :ret {:op :const}} f {}))))
    (testing "the body of a let is visited"
      (is (= {:op :let :bindings [] :body {:op :const :visited true}}
             (wm/visit-tail-pos {:op :let :bindings [] :body {:op :const}} f {}))))))

;; A stand-in for check-expr: it records the expected type as the expr-type of
;; the expression it returns, so the result must be a TCResult (check-with-meta's
;; postcondition). Metadata is checked with no expected type.
(defn- fake-check-expr [expr expected _opts]
  (assoc expr u/expr-type (or expected (r/ret r/-nil))))

(def ^:private opts {::check/check-expr fake-check-expr})

(deftest check-with-meta-test
  (testing "without erasure, the expression and metadata are checked and the result is the expression's type"
    (let [expected (r/ret r/-any)
          res (wm/check-with-meta {:op :with-meta :expr {:op :const} :meta {:op :map}} expected opts)]
      (is (= expected (u/expr-type (:expr res))))
      (is (= (r/ret r/-nil) (u/expr-type (:meta res))))
      (is (= expected (u/expr-type res))))))
