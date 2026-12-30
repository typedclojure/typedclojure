;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.collect-utils
  "Platform-independent tests for typed.cljc.checker.collect-utils. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.collect-utils :as cu]
            [typed.cljc.checker.type-rep :as r]))

(deftest protocol-method-var-ann-test
  (testing "with no type variables, the method type is returned as a type"
    (is (r/AnyType? (cu/protocol-method-var-ann r/-any [] [] {})))))
