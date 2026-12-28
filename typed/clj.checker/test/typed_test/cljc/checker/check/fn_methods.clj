(ns ^:typed.clojure typed-test.cljc.checker.check.fn-methods
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clj.checker.test-utils :refer :all]))

(deftest not-a-function-type-error-test
  (is-tc-e (do (t/ann item-validator [Validator :-> [t/Any t/Any t/Int t/Any t/Any :-> t/Any]])
               (defn item-validator [valid?]
                 (fn [_ _ pos coll k])))))

(deftest split-rest-arity-test
  (is-tc-e (fn ([] [1])
             ([a & rst] (cons a rst)))
           [t/Int :* :-> (t/Coll t/Int)])
  (is-tc-e (fn ([] [])
               ([a] [a])
               ([a b & rst] (cons a (cons b rst))))
             [t/Int :* :-> (t/Coll t/Int)])
  (is-tc-err (fn ([] [])
               ([a b & rst] (cons a (cons b rst))))
             [t/Int :* :-> (t/Coll t/Int)])
  (is-tc-err (fn ([] [])
               ([a] [a]))
             [t/Int :* :-> (t/Coll t/Int)]))

(deftest refine-rest-arg-test
  (is-tc-err (fn [& rst] (first rst))
             [t/Int :* :-> t/Int])
  (is-tc-e (fn [& rst] (first rst))
           [t/Int :+ :-> t/Int]))

(deftest poly-expected-scopes-tvars-test
  (testing "a method checked against a polymorphic expected type can refer to the type variables by name, with their bounds"
    (is-tc-e (fn [a] (let [b :- x a] (inc b) b))
             (t/All [[x :< t/Num]] [x :-> x]))))
