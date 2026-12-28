;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.remove
  "Platform-independent tests for typed.cljc.checker.remove (removing a type
  from another). The same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [clojure.core.typed.current-impl :as impl]
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.remove :as rm]
            [typed.cljc.checker.type-rep :as r]))

(def ^:private opts {impl/current-impl-kw impl/clojure})

(deftest remove*-test
  (testing "removing a type from itself leaves bottom"
    (is (r/Bottom? (rm/remove* r/-nil r/-nil opts))))
  (testing "removing an unrelated type leaves the type"
    (is (= r/-any (rm/remove* r/-any r/-nil opts)))))
