;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.internal
  "Tests of the destructuring blame forms of clojure.core.typed.internal under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [clojure.core.typed.internal :as internal]))

(deftest add-fn-destructure-blame-form-test
  (testing "a destructuring argument of a single arity gets the blame form of the fn"
    (is (= {::internal/destructure-blame-form '(clojure.core/fn foo ([a] a))}
           (-> (internal/add-fn-destructure-blame-form '(clojure.core/fn foo ([a] a)))
               (nth 2) first first meta))))
  (testing "the blame form defaults to the form itself"
    (is (= {::internal/destructure-blame-form '(clojure.core/fn ([a] a))}
           (-> (internal/add-fn-destructure-blame-form '(clojure.core/fn ([a] a)))
               second first first meta))))
  (testing "the rest argument of a single-arity fn gets the blame form"
    (is (= {::internal/destructure-blame-form '(clojure.core/fn [a & b] a)}
           (-> (internal/add-fn-destructure-blame-form '(clojure.core/fn [a & b] a))
               second last meta))))
  (testing "every arity gets the blame form"
    (let [f (internal/add-fn-destructure-blame-form '(clojure.core/fn ([a] a) ([a & b] a)))]
      (is (= {::internal/destructure-blame-form '(clojure.core/fn ([a] a) ([a & b] a))}
             (-> f second first first meta)
             (-> f last first last meta))))))

(deftest add-blame-form-keeps-form-test
  (testing "the blame form annotation does not change the form"
    (let [form '(clojure.core/fn ([a] a) ([a & b] a))]
      (is (= form (internal/add-fn-destructure-blame-form form))))))
