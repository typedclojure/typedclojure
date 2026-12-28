;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.runtime.parse-ast
  "Platform-independent tests for clojure.core.typed.parse-ast. The same
  assertions run on the JVM and under Scittle. Parsing type symbols needs the
  namespace-based resolution of the Clojure checker, so only the syntax that
  needs no resolution is tested here."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            [clojure.core.typed.parse-ast :as pa]))

(deftest parse-singleton-test
  (testing "nil, true and false are singleton types"
    (is (= {:op :singleton :val nil :form nil} (pa/parse nil (tu/fresh-opts))))
    (is (= {:op :singleton :val true :form true} (pa/parse true (tu/fresh-opts))))
    (is (= {:op :singleton :val false :form false} (pa/parse false (tu/fresh-opts))))))

(deftest with-frees-test
  (testing "with-frees adds the free variables to the tvar scope"
    (let [opts (pa/with-frees (tu/fresh-opts) {'a :a-free})]
      (is (= {'a :a-free} (get opts ::pa/tvar-scope)))))
  (testing "with-dfrees adds the dotted free variables to the dotted scope"
    (let [opts (pa/with-dfrees (tu/fresh-opts) {'b :b-free})]
      (is (= {'b :b-free} (get opts ::pa/dotted-scope))))))
