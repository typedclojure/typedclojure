;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.subst
  "Platform-independent tests for typed.cljc.checker.subst (substituting a type
  for a type variable). The same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            [typed.cljc.checker.subst :as subst]
            [typed.cljc.checker.type-rep :as r]))

(deftest substitute-test
  (testing "a variable is replaced by its image"
    (is (= r/-nil (subst/substitute r/-nil 'a (r/make-F 'a) (tu/fresh-opts)))))
  (testing "a target without the variable is unchanged"
    (is (= r/-any (subst/substitute r/-nil 'a r/-any (tu/fresh-opts)))))
  #?(:clj
     (testing "substitute-many replaces several variables at once"
       (let [opts (tu/fresh-opts)]
         (is (= [r/-nil r/-any]
                (:types (subst/substitute-many (r/-hvec [(r/make-F 'a) (r/make-F 'b)] {} opts)
                                               [r/-nil r/-any]
                                               ['a 'b]
                                               opts))))))))
