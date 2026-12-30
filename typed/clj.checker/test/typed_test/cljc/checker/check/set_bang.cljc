;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check.set-bang
  "Platform-independent tests for typed.cljc.checker.check.set-bang (checking
  set! on a target and value). The same assertions run on the JVM and under
  Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.set-bang :as sb]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; A stand-in for check-expr: it records the expected type as the expr-type of
;; the expression it returns, and gives the target the type Any.
(defn- fake-check-expr [expr expected _opts]
  (if (= :target (:op expr))
    (assoc expr u/expr-type (r/ret r/-any))
    (assoc expr u/expr-type [:checked (:op expr) expected])))

(def ^:private opts {::check/check-expr fake-check-expr})

(deftest check-set!-test
  (testing "the value is checked against the type of the target, and the result is the value's type"
    (let [res (sb/check-set! {:op :set! :target {:op :target} :val {:op :const}} ::expected opts)]
      (is (= (r/ret r/-any) (u/expr-type (:target res))))
      (is (= [:checked :const (r/ret r/-any)] (u/expr-type (:val res))))
      (is (= [:checked :const (r/ret r/-any)] (u/expr-type res))))))
