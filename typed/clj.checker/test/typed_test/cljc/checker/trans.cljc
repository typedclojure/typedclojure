;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.trans
  "Platform-independent tests for typed.cljc.checker.trans (expanding dotted
  pretypes to a fixed domain). The same assertions run on the JVM and under
  Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.checker.trans :as trans]
            [typed.cljc.checker.type-rep :as r]))

(deftest trans-dots-function-test
  (testing "a dotted domain is expanded to one entry per type in the bound map"
    (let [opts (tu/fresh-opts)
          f (r/make-Function [] r/-any
                             :drest (r/DottedPretype1-maker (r/make-F 'a) 'a))
          res (trans/trans-dots f 'a [r/-nil r/-any] opts)]
      (is (= [r/-nil r/-any] (:dom res)))
      (is (nil? (:drest res)))
      (is (= r/-any (:t (:rng res))))))
  (testing "a function without dotted types keeps its domain"
    (let [opts (tu/fresh-opts)
          f (r/make-Function [r/-nil] r/-any)]
      (is (= [r/-nil] (:dom (trans/trans-dots f 'a [r/-any] opts)))))))
