;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.base-env-common
  "Platform-independent tests for the delay-and-cache-env macro."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.base-env-common :refer [delay-and-cache-env]]))

(delay-and-cache-env cached-sum (+ 1 2))

(deftest delay-and-cache-env-test
  (testing "the defined var is a thunk that evaluates the body"
    (is (fn? cached-sum))
    (is (= 3 (cached-sum)))))
