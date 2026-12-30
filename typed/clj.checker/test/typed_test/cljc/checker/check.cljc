;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check
  "Platform-independent tests for typed.cljc.checker.check (->check-expr, the
  checker entry point that wires ::check-expr into the opts). The same assertions
  run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.check :as check]))

(deftest ->check-expr-test
  (testing "the returned checker passes the expression and expected type to check-expr"
    (let [check-expr (check/->check-expr (fn [expr expected _opts] [expr expected]) {})]
      (is (= [:x nil] (check-expr :x)))
      (is (= [:x :t] (check-expr :x :t))))))
