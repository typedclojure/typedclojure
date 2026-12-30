;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; TODO port to scittle
(ns typed-test.cljc.checker.promote-demote
  "Platform-independent tests for typed.cljc.checker.promote-demote. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            [typed.cljc.checker.free-ops :as free-ops]
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.promote-demote :as prmt]
            [typed.cljc.checker.type-rep :as r]))

(deftest promote-demote-bounded-tvar-test
  (testing "promoting and demoting a Poly or PolyDots whose body mixes a bounded tvar with an outer variable does not fail with No bounds"
    (let [y (r/make-F 'y)
          x (r/make-F 'x)
          bx (r/-bounds r/-any r/-nothing)
          o (-> (tu/fresh-opts)
                (free-ops/with-bounded-frees {y (r/-bounds r/-any r/-nothing)})
                (free-ops/with-bounded-frees {x bx}))
          poly (c/Poly* ['x] [bx] (c/Un [x y] o) o)
          polydots (c/PolyDots* ['x 'b] [bx r/dotted-no-bounds]
                                (r/make-FnIntersection
                                  (r/make-Function [x] (c/Un [x y] o)
                                                   :drest (r/DottedPretype-maker (r/make-F 'b) 'b)))
                                o)]
      (doseq [T [poly polydots]]
        (is (prmt/demote-var T #{'y} o))
        (is (prmt/promote-var T #{'y} o))))))

(deftest promote-demote-without-variables-test
  (testing "a type that mentions none of the eliminated variables is unchanged"
    (is (= r/-nil (prmt/promote r/-nil #{'a} (tu/fresh-opts))))
    (is (= r/-nil (prmt/demote r/-nil #{'a} (tu/fresh-opts))))))
