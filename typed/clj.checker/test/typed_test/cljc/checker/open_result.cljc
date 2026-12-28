;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.open-result
  "Platform-independent tests for typed.cljc.checker.open-result. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that the substitution walk falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.open-result :as or-]
            [typed.cljc.checker.type-rep :as r]))

(deftest open-result-test
  (testing "an empty object argument leaves the result object empty"
    (let [[t _ o] (or-/open-Result (r/make-Result r/-any) [obj/-empty] {})]
      (is (= r/-any t))
      (is (obj/EmptyObject? o))))
  (testing "a result object that is a path into the argument is renamed to the argument's object"
    (let [res (r/make-Result r/-any nil (obj/-path nil 0))
          [_ _ o] (or-/open-Result res [(obj/-path nil 7)] {})]
      (is (obj/Path? o))
      (is (= 7 (:id o))))))
