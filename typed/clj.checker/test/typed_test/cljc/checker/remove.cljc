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
            [typed.cljc.checker.test-utils :as tu]
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.free-ops :as free-ops]
            [typed.cljc.checker.remove :as rm]
            [typed.cljc.checker.type-rep :as r]))

(def ^:private opts (tu/fresh-opts))

(deftest remove*-test
  (testing "removing a type from itself leaves bottom"
    (is (r/Bottom? (rm/remove* r/-nil r/-nil opts))))
  (testing "removing an unrelated type leaves the type"
    (is (= r/-any (rm/remove* r/-any r/-nil opts)))))

(deftest remove-poly-bounded-tvar-test
  (testing "remove* on a Poly whose body uses a bounded tvar does not fail with No bounds"
    (let [x (r/make-F 'x)
          bnds (r/-bounds r/-any r/-nothing)
          opts (free-ops/with-bounded-frees opts {x bnds})
          body (c/Un [x r/-nil] opts)
          ty (c/Poly* ['x] [bnds] body opts)
          res (rm/remove* ty r/-false opts)]
      (is (r/Poly? res)))))
