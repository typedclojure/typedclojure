;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.check.unanalyzed
  "Platform-independent tests for typed.cljc.checker.check.unanalyzed (typing
  rules for unanalyzed AST nodes). The same assertions run on the JVM and under
  Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            [typed.cljc.checker.check.unanalyzed :as unan]))

(deftest unanalyzed-special-dispatch-test
  (testing "a non-seq form has no special dispatch"
    (let [opts (tu/fresh-opts)]
      (is (nil? (unan/-unanalyzed-special-dispatch {:op :unanalyzed :form 1 :env {}} nil opts)))))
  (testing "with no special rule installed, -unanalyzed-special gives control back to the checker"
    (let [opts (tu/fresh-opts)]
      (is (nil? (unan/-unanalyzed-special {:op :unanalyzed :form 1 :env {}} nil opts))))))
