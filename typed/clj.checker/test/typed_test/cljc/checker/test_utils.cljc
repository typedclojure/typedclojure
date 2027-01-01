;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.test-utils
  "Platform-independent tests for the tc-e and tc-err macros, using a stub
  tc-common* that expands to a map of :ret, :ex and :type-errors."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]))

(defn- stub-ok
  "A tc-common* whose checked form has the return value `frm` and no errors."
  [frm _opts]
  `{:ret ~frm :ex nil :type-errors nil})

(defn- stub-type-error
  "A tc-common* whose checked form reports a type error."
  [frm _opts]
  `{:ret ~frm :ex nil :type-errors [:err]})

(deftest tc-e-test
  (testing "tc-e evaluates to the inferred return value when there are no errors"
    (is (= 42 (eval (tu/tc-e stub-ok 42))))))

(deftest tc-err-test
  (testing "tc-err returns nil when the form type checks"
    (is (nil? (eval (tu/tc-err stub-ok 42)))))
  (testing "tc-err returns the errors when the form does not type check"
    (is (some? (eval (tu/tc-err stub-type-error 42))))))
