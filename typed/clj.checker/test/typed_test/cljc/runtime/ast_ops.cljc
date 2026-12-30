;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.runtime.ast-ops
  "Platform-independent tests for clojure.core.typed.ast-ops (generic AST
  walking and free replacement). The same assertions run on the JVM and under
  Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [clojure.core.typed.ast-ops :as ast]
            [typed.cljc.checker.test-utils :as tu]))

(deftest update-children-test
  (testing "update-children applies f to each child"
    (is (= {:op :x :children [:a :b] :a 2 :b 3}
           (ast/update-children {:op :x :children [:a :b] :a 1 :b 2} inc))))
  (testing "a node without children is unchanged"
    (is (= {:op :leaf :v 1} (ast/update-children {:op :leaf :v 1} inc)))))

(deftest postwalk-test
  (testing "postwalk rewrites the children of an AST"
    (is (= {:op :x :children [:a] :a 2}
           (ast/postwalk {:op :x :children [:a] :a 1}
                         #(if (number? %) (inc %) %))))))

(deftest replace-frees-test
  (testing "replace-frees replaces a free variable by name"
    (is (= :replacement
           (ast/replace-frees {:op :F :name 'x} {'x :replacement}))))
  (testing "replace-frees leaves unmapped frees alone"
    (is (= {:op :F :name 'y}
           (ast/replace-frees {:op :F :name 'y} {'x :replacement})))))

(deftest fully-resolve-type-test
  (testing "a type with no aliases resolves to itself"
    (let [opts (tu/fresh-opts)
          t {:op :Value :val 1}]
      (is (= t (ast/fully-resolve-type t opts))))))
