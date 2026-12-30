;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check.binding
  "Platform-independent tests for typed.cljc.checker.check.binding (checking
  the init expression of a binding). The same assertions run on the JVM and
  under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.binding :as binding]
            [typed.cljc.checker.utils :as u]))

;; A stand-in for check-expr: it records the expected type and the expression
;; it was given as the expr-type of the expression it returns.
(defn- fake-check-expr [expr expected _opts]
  (assoc expr u/expr-type [:checked (:op expr) expected]))

(def ^:private opts {::check/check-expr fake-check-expr})

(deftest check-binding-test
  (testing "the init expression is checked and its type becomes the binding's type"
    (let [expr {:op :binding :name 'x :init {:op :const :val 1}}
          res (binding/check-binding expr ::expected opts)]
      (is (= [:checked :const ::expected] (u/expr-type (:init res))))
      (is (= [:checked :const ::expected] (u/expr-type res)))
      (is (= {:op :const :val 1} (dissoc (:init res) u/expr-type)))
      (is (= 'x (:name res))))))
