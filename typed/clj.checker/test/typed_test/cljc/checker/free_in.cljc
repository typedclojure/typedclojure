;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.free-in
  "Platform-independent tests for typed.cljc.checker.free-in. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that free-in's walk falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.free-in :as fi]
            [typed.cljc.checker.type-rep :as r]))

(deftest index-free-in-test
  (testing "types with no index references are not free in any index"
    (is (false? (fi/index-free-in? 0 r/-any {})))
    (is (false? (fi/index-free-in? 3 r/-any {}))))
  (testing "a function type with no index references is not free in an index"
    (is (false? (fi/index-free-in? 0 (r/make-Function [r/-any] r/-any) {})))))
