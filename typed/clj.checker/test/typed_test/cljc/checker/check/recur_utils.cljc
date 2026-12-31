;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check.recur-utils
  "Platform-independent tests for typed.cljc.checker.check.recur-utils (the
  target of recur). The same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.check.recur-utils :as recur-u]
            [typed.cljc.checker.type-rep :as r]))

(deftest recur-target-test
  (testing "a recur target with a fixed domain is a RecurTarget"
    (let [tgt (recur-u/RecurTarget-maker [r/-nil] nil nil nil)]
      (is (recur-u/RecurTarget? tgt))
      (is (= [r/-nil] (:dom tgt)))
      (is (nil? (:rest tgt)))))
  (testing "a recur target with a rest type keeps it"
    (let [tgt (recur-u/RecurTarget-maker [] r/-any nil nil)]
      (is (= r/-any (:rest tgt))))))

(deftest with-recur-target-test
  (testing "with-recur-target stores the target in the options"
    (let [tgt (recur-u/RecurTarget-maker [r/-nil] nil nil nil)]
      (is (= tgt (::recur-u/recur-target (recur-u/with-recur-target {} tgt)))))))
