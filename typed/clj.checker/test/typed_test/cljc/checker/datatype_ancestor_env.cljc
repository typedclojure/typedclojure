;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.datatype-ancestor-env
  "Platform-independent tests for typed.cljc.checker.datatype-ancestor-env. The
  same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            [typed.cljc.runtime.env :as env]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.datatype-ancestor-env :as dae]))

(deftest datatype-ancestors-test
  (testing "no ancestors are registered for a fresh checker"
    (let [opts (tu/fresh-opts)
          checker (env/checker opts)
          dt (r/DataType-maker 'my.Foo nil nil {} false)]
      (is (= #{} (dae/get-datatype-ancestors checker dt opts)))))
  (testing "reset-datatype-ancestors! registers the ancestors of a datatype"
    (let [opts (tu/fresh-opts)
          checker (env/checker opts)
          dt (r/DataType-maker 'my.Foo nil nil {} false)
          other (r/DataType-maker 'my.Bar nil nil {} false)]
      (dae/reset-datatype-ancestors! checker {'my.Foo {'a r/-nil}})
      (is (= #{r/-nil} (dae/get-datatype-ancestors checker dt opts)))
      (is (= #{} (dae/get-datatype-ancestors checker other opts))))))

(deftest inst-ancestors-test
  (testing "ancestors are returned as a set, without a polymorphic datatype"
    (let [opts (tu/fresh-opts)
          dt (r/DataType-maker 'my.Foo nil nil {} false)]
      (is (= #{} (dae/inst-ancestors dt nil opts)))
      (is (= #{r/-nil r/-false} (dae/inst-ancestors dt {'a r/-nil 'b r/-false} opts))))))
