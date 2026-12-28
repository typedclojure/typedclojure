;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.skittle
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [scittle.testing :refer [deftest is testing]])
            [typed.skittle :as t]
            [typed.scittle.runtime :as rt]))

(t/ann skittle-var (Vector Long))

(deftest skittle-ann-test
  (testing "typed.skittle/ann registers through the runtime"
    (is (= '(Vector Long)
           (rt/annotation 'typed-test.scittle.skittle/skittle-var)))))
