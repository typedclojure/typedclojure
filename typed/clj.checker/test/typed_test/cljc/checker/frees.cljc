;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.frees
  "Platform-independent tests for typed.cljc.checker.frees (free names and
  their variances in types). The same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that the frees walk falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.frees :as frees]
            [typed.cljc.checker.type-rep :as r]))

(deftest fv-test
  (testing "a type with no free names has no free names"
    (is (= #{} (frees/fv r/-any {}))))
  (testing "a free type variable is a free name"
    (is (= #{'a} (frees/fv (r/make-F 'a) {})))))

(deftest fv-variances-test
  (testing "a free type variable is covariant in itself"
    (is (= {'a :covariant} (frees/fv-variances (r/make-F 'a) {})))))
