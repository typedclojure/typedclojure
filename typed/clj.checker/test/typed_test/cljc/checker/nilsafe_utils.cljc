;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.nilsafe-utils
  "Platform-independent tests for typed.cljc.checker.nilsafe-utils. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.nilsafe-utils :as nu]))

(deftest set-union-test
  (testing "nil is treated as the empty set"
    (is (= #{1 2} (nu/set-union nil #{1 2})))
    (is (= #{} (nu/set-union nil nil))))
  (testing "unions the sets"
    (is (= #{1 2 3} (nu/set-union #{1 2} #{3})))))

(deftest set-difference-test
  (testing "nil is treated as the empty set"
    (is (= #{} (nu/set-difference nil #{1 2}))))
  (testing "removes the elements of the second set"
    (is (= #{1} (nu/set-difference #{1 2} #{2 3})))))
