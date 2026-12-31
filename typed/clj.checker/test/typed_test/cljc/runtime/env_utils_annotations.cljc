;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.runtime.env-utils-annotations
  "Tests that typed.cljc.runtime.env-utils-annotations loads, and under Scittle
  that its aliases and annotations are registered."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.runtime.env-utils-annotations]
            #?(:scittle [typed.scittle.runtime :as rt])))

#?(:scittle
   (deftest env-utils-annotations-registered-test
     (testing "the aliases are registered"
       (is (some? (rt/alias 'typed.cljc.runtime.env-utils/ForcedType)))
       (is (some? (rt/alias 'typed.cljc.runtime.env-utils/DelayedType))))
     (testing "the annotations are registered"
       (is (some? (rt/annotation 'typed.cljc.runtime.env-utils/force-type)))
       (is (some? (rt/annotation 'typed.cljc.runtime.env-utils/invalidate-parsed-types!))))))

#?(:default
   (deftest env-utils-annotations-loads-test
     (testing "the namespace loads on the JVM"
       (is (some? (find-ns 'typed.cljc.runtime.env-utils-annotations))))))
