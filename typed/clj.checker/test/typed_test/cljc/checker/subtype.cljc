;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.subtype
  "Platform-independent tests for typed.clj.checker.subtype on simple types. The
  same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [clojure.core.typed.current-impl :as impl]
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.checker.type-rep :as r]))

(def ^:private opts {impl/current-impl-kw impl/clojure})

(deftest subtype-simple-test
  (testing "nil is a subtype of any"
    (is (true? (sub/subtype? r/-nil r/-any opts))))
  (testing "any is not a subtype of nil"
    (is (false? (sub/subtype? r/-any r/-nil opts))))
  (testing "a type is a subtype of itself"
    (is (true? (sub/subtype? r/-nil r/-nil opts)))))
