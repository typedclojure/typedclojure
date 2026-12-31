;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check.seq-ops
  "Platform-independent tests for typed.cljc.checker.check.seq-ops (the seq
  type of a sequential type). The same assertions run on the JVM and under
  Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.test-utils :as tu]
            [typed.cljc.checker.check.seq-ops :as seq-ops]
            [typed.cljc.checker.type-rep :as r]))

(deftest type-to-seq-test
  (testing "a non-empty heterogeneous sequential type is already a seq type"
    (let [opts (tu/fresh-opts)
          t (r/-hvec [r/-nil] {} opts)]
      (is (= t (seq-ops/type-to-seq t opts))))))
