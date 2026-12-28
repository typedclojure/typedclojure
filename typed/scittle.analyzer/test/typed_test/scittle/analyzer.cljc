;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.analyzer
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [scittle.testing :refer [deftest is testing]])
            [typed.scittle.analyzer :as an]))

(defn- trim
  "The keys every node has, to compare a node against an expected shape."
  [ast]
  (select-keys ast [:op :typed.cljc.analyzer/op :form]))

(defn- ns-sym [] (ns-name *ns*))

(defn- var-sym [s] (symbol (str (ns-sym)) (str s)))

(deftest analyze-const-test
  (testing "numbers, booleans, nil, strings and keywords are constants"
    (doseq [form [1 1.5 true false nil "s" :k]]
      (let [ast (an/analyze form)]
        (is (= :const (:op ast)))
        (is (= :typed.cljc.analyzer/const (:typed.cljc.analyzer/op ast)))
        (is (= form (:val ast)))
        (is (= form (:form ast)))
        (is (true? (:literal? ast)))
        (is (nil? (:meta ast)))
        (is (= [] (:children ast))))))
  (testing "the type of a constant is its class"
    (is (= 'Long (:type (an/analyze 1))))
    (is (= 'Double (:type (an/analyze 1.5))))
    (is (= 'Boolean (:type (an/analyze true))))
    (is (nil? (:type (an/analyze nil))))))

(deftest analyze-vector-test
  (testing "an empty vector"
    (let [ast (an/analyze [])]
      (is (= :vector (:op ast)))
      (is (= :typed.cljc.analyzer/vector (:typed.cljc.analyzer/op ast)))
      (is (= [] (:items ast)))
      (is (= [] (:form ast)))))
  (testing "items are analyzed, and listed as children"
    (let [ast (an/analyze [1 :a])]
      (is (= [:items] (:children ast)))
      (is (= [:const :const] (map :op (:items ast))))
      (is (= [1 :a] (map :val (:items ast)))))))

(deftest analyze-map-test
  (testing "a map has its keys and values analyzed"
    (let [ast (an/analyze {:a 1})]
      (is (= {:op :map
              :typed.cljc.analyzer/op :typed.cljc.analyzer/map
              :form {:a 1}}
             (trim ast)))
      (is (= [:keys :vals] (:children ast)))
      (is (= [:a] (map :val (:keys ast))))
      (is (= [1] (map :val (:vals ast)))))))

(deftest analyze-set-test
  (testing "a set has its items analyzed"
    (let [ast (an/analyze #{1})]
      (is (= {:op :set
              :typed.cljc.analyzer/op :typed.cljc.analyzer/set
              :form #{1}}
             (trim ast)))
      (is (= [:items] (:children ast)))
      (is (= [1] (map :val (:items ast)))))))

(deftest analyze-var-test
  (testing "a symbol is a var, qualified in the current namespace"
    (let [ast (an/analyze 'x)]
      (is (= :var (:op ast)))
      (is (= :typed.scittle.analyzer/var (:typed.cljc.analyzer/op ast)))
      (is (= (var-sym 'x) (:var ast)))
      (is (= 'x (:form ast)))
      (is (false? (:assignable? ast)))))
  (testing "a qualified symbol is kept"
    (is (= 'other/y (:var (an/analyze 'other/y))))))

(deftest analyze-quote-test
  (testing "a quoted form is a constant, and is not analyzed"
    (let [ast (an/analyze '(quote (a b)))]
      (is (= {:op :quote
              :typed.cljc.analyzer/op :typed.cljc.analyzer/quote
              :form '(quote (a b))}
             (trim ast)))
      (is (= '(a b) (:val ast)))
      (is (true? (:literal? ast)))
      (is (= [:expr] (:children ast)))
      (is (= :const (:op (:expr ast)))))))

(deftest analyze-do-test
  (testing "the last form is the return value, the others are statements"
    (let [ast (an/analyze '(do 42 x))]
      (is (= {:op :do
              :typed.cljc.analyzer/op :typed.cljc.analyzer/do
              :form '(do 42 x)}
             (trim ast)))
      (is (= [:const] (map :op (:statements ast))))
      (is (= :var (:op (:ret ast))))
      (is (= [:statements :ret] (:children ast)))))
  (testing "an empty do returns nil"
    (let [ast (an/analyze '(do))]
      (is (= [] (:statements ast)))
      (is (= nil (:val (:ret ast)))))))

(deftest analyze-if-test
  (testing "the test, then and else branches are analyzed"
    (let [ast (an/analyze '(if true 1 x))]
      (is (= {:op :if
              :typed.cljc.analyzer/op :typed.cljc.analyzer/if
              :form '(if true 1 x)}
             (trim ast)))
      (is (= [:const :const :var] [(:op (:test ast)) (:op (:then ast)) (:op (:else ast))]))
      (is (= [:test :then :else] (:children ast)))))
  (testing "a missing else branch is nil"
    (is (= nil (:val (:else (an/analyze '(if true 1)))))))
  (testing "the wrong number of arguments is rejected"
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze '(if true))))
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze '(if true 1 2 3))))))

(deftest analyze-let-test
  (testing "bindings are analyzed in turn, and the body is a do"
    (let [ast (an/analyze '(let* [a 1 b a] (inc b) b))]
      (is (= {:op :let
              :typed.cljc.analyzer/op :typed.cljc.analyzer/let
              :form '(let* [a 1 b a] (inc b) b)}
             (trim ast)))
      (is (= [:bindings :body] (:children ast)))
      (is (= [{:op :binding
               :typed.cljc.analyzer/op :typed.cljc.analyzer/binding
               :name 'a
               :local :let}
              {:op :binding
               :typed.cljc.analyzer/op :typed.cljc.analyzer/binding
               :name 'b
               :local :let}]
             (map #(select-keys % [:op :typed.cljc.analyzer/op :name :local])
                  (:bindings ast))))
      (is (= :local (:op (:init (second (:bindings ast))))))
      (is (true? (:body? (:body ast))))
      (is (= :do (:op (:body ast))))))
  (testing "a symbol bound by let* is a local, and is a var after the let*"
    (let [ast (an/analyze '(let* [a 1] a))]
      (is (= :local (:op (:ret (:body ast)))))
      (is (= 'a (:name (:ret (:body ast))))))
    (let [ast (an/analyze '(do (let* [a 1] a) a))]
      (is (= :var (:op (:ret ast))))))
  (testing "malformed bindings are rejected"
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze '(let* [a] a))))
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze '(let* (a 1) a))))
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze '(let* [ns/a 1] a))))))

(deftest analyze-invoke-test
  (testing "a list headed by an expression is an invocation"
    (let [ast (an/analyze '(inc 1))]
      (is (= {:op :invoke
              :typed.cljc.analyzer/op :typed.cljc.analyzer/invoke
              :form '(inc 1)}
             (trim ast)))
      (is (= :var (:op (:fn ast))))
      (is (= [1] (map :val (:args ast))))
      (is (= [:fn :args] (:children ast))))))

(deftest analyze-env-test
  (testing "every node carries the env of the namespace it was analyzed in"
    (let [ns (ns-sym)]
      (is (= ns (:ns (:env (an/analyze 1)))))
      (is (= ns (:ns (:env (first (:items (an/analyze [1])))))))))
  (testing "items are analyzed in an expression context, and statements in a statement context"
    (is (= :ctx/expr (:context (:env (first (:items (an/analyze [1])))))))
    (is (= :ctx/statement (:context (:env (first (:statements (an/analyze '(do 1 2))))))))
    (is (= :ctx/expr (:context (:env (:ret (an/analyze '(do 1 2))))))))
  (testing "a let* binding is in the env of the body only"
    (is (contains? (:locals (:env (:body (an/analyze '(let* [a 1] a))))) 'a))
    (is (not (contains? (:locals (:env (an/analyze 'a))) 'a)))))

(deftest analyze-unsupported-test
  (testing "special forms and macros that are not supported are rejected"
    (doseq [form '[(def x 1) (fn [x] x) (let [a 1] a) (loop [a 1] a) (recur 1)
                   (set! x 1) (new Object) (var x) (throw e) (when true 1)]]
      (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze form))
          (str "expected " form " to be rejected"))))
  (testing "an empty list and other unknown forms are rejected"
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze '())))
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze #"x")))))
