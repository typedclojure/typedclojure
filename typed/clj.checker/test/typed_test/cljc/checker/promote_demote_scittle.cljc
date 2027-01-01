;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.promote-demote-scittle
  "Platform-independent tests for typed.cljc.checker.promote-demote (eliminating
  variables from a type by promotion and demotion). The same assertions run on
  the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.promote-demote :as pd]
            [typed.cljc.checker.type-rep :as r]))

(deftest promote-demote-without-variables-test
  (testing "a type that mentions none of the eliminated variables is unchanged"
    (is (= r/-nil (pd/promote r/-nil #{'a} (tu/fresh-opts))))
    (is (= r/-nil (pd/demote r/-nil #{'a} (tu/fresh-opts))))))
