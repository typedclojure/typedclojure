;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.analyzer.passes
  "Platform-independent tests for typed.cljc.analyzer.passes (scheduling of
  analyzer passes). The same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.analyzer.passes :as passes]))

(deftest schedule-before-test
  (testing "a pass that is before another is scheduled first, in one group"
    (is (= [:a :b]
           (mapcat :passes
                   (passes/schedule-passes {:a {:name :a :walk :pre :before #{:b}}
                                            :b {:name :b :walk :pre}}))))))

(deftest schedule-after-test
  (testing "a pass that is after another is scheduled second, even with a different walk"
    (is (= [:b :a]
           (mapcat :passes
                   (passes/schedule-passes {:a {:name :a :walk :pre :after #{:b}}
                                            :b {:name :b :walk :post}}))))))

(deftest schedule-single-pass-test
  (testing "a single pass is scheduled by itself"
    (is (= [[:only]]
           (map :passes (passes/schedule-passes {:only {:name :only :walk :pre}}))))))
