;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check.multi
  "Platform-independent tests for typed.cljc.checker.check.multi (the expected
  type of a multimethod's dispatch function). The same assertions run on the
  JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.check.multi :as multi]
            [typed.cljc.checker.proposition-rep :as fl]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.type-rep :as r]))

(deftest expected-dispatch-type-test
  (testing "a function's range becomes a wildcard result with no filter or object"
    (let [mm (r/make-Function [r/-any] r/-any)
          res (multi/expected-dispatch-type mm {})]
      (is (r/Function? res))
      (is (= (r/make-Result r/-wild fl/-infer-FS obj/-infer-obj)
             (:rng res)))))
  (testing "a function's domain is kept"
    (let [mm (r/make-Function [r/-nil] r/-any)
          res (multi/expected-dispatch-type mm {})]
      (is (= [r/-nil] (:dom res))))))
