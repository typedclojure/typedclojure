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
            [typed.cljc.analyzer :as ana]
            [typed.scittle.analyzer :as an]))

(defn- trim
  "The keys every node has, to compare a node against an expected shape."
  [ast]
  (select-keys ast [:op ::ana/op :form]))

(defn- ns-sym [] (ns-name *ns*))

(defn- var-sym [s] (symbol (str (ns-sym)) (str s)))

(defn- throws? [f]
  (try (f) false
       (catch #?(:clj Throwable :cljs :default) _ true)))

(deftest analyze-const-test
  (testing "numbers, booleans, nil, strings and keywords are constants"
    (doseq [form [1 1.5 true false nil "s" :k]]
      (let [ast (analyze1 form)]
        (is (= :const (:op ast)))
        (is (= ::ana/const (::ana/op ast)))
        (is (= form (:val ast)))
        (is (= form (:form ast)))
        (is (true? (:literal? ast)))
        (is (empty? (:children ast))))))
  (testing "the type of a constant is its class, as typed.cljc.analyzer gives it"
    (is (= :number (:type (an/analyze 1))))
    (is (= :bool (:type (an/analyze true))))
    (is (= :nil (:type (an/analyze nil))))))

(deftest analyze-vector-test
  (testing "an empty vector"
    (let [ast (an/analyze [])]
      (is (= {:op :vector
              ::ana/op ::ana/vector
              :form []}
             (trim ast)))
      (is (= [] (:items ast)))))
  (testing "items are analyzed, and listed as children"
    (let [ast (analyze1 [1 :a])]
      (is (= [:items] (:children ast)))
      (is (= [:const :const] (map :op (:items ast))))
      (is (= [1 :a] (map :val (:items ast)))))))

(deftest analyze-map-test
  (testing "a map has its keys and values analyzed"
    (let [ast (an/analyze {:a 1})]
      (is (= {:op :map ::ana/op ::ana/map :form {:a 1}} (trim ast)))
      (is (= [:keys :vals] (:children ast)))
      (is (= [:a] (map :val (:keys ast))))
      (is (= [1] (map :val (:vals ast)))))))

(deftest analyze-set-test
  (testing "a set has its items analyzed"
    (let [ast (an/analyze #{1})]
      (is (= {:op :set ::ana/op ::ana/set :form #{1}} (trim ast)))
      (is (= [:items] (:children ast)))
      (is (= [1] (map :val (:items ast)))))))

(deftest analyze-with-meta-test
  (testing "metadata on a collection is analyzed as a :with-meta node, whose meta is evaluated"
    (let [ast (an/analyze (with-meta #{'a} {'b 'c}))]
      (is (= {:op :with-meta ::ana/op ::ana/with-meta} (select-keys ast [:op ::ana/op])))
      (is (= :set (-> ast :expr :op)))
      (is (= :map (-> ast :meta :op))))))

(deftest analyze-var-test
  (testing "a symbol is a var, qualified in the current namespace"
    (let [ast (an/analyze 'x)]
      (is (= {:op :var ::ana/op ::ana/var :form 'x} (trim ast)))
      (is (= (var-sym 'x) (:var ast)))
      (is (not (:assignable? ast)))))
  (testing "a qualified symbol is kept"
    (is (= 'other/y (:var (analyze1 'other/y))))))

(deftest analyze-var-special-test
  (testing "(var x) is the-var, whose var is the qualified symbol"
    (let [ast (analyze1 '(var x))]
      (is (= {:op :the-var ::ana/op ::ana/the-var :form '(var x)} (trim ast)))
      (is (= (var-sym 'x) (:var ast))))))

(deftest analyze-quote-test
  (testing "a quoted form is a constant, and is not analyzed"
    (let [ast (analyze1 '(quote (a b)))]
      (is (= {:op :quote ::ana/op ::ana/quote :form '(quote (a b))} (trim ast)))
      (is (= '(a b) (-> ast :expr :val)))
      (is (true? (:literal? ast)))
      (is (= [:expr] (:children ast))))))

(deftest analyze-do-test
  (testing "the last form is the return value, the others are statements"
    (let [ast (analyze1 '(do 42 x))]
      (is (= {:op :do ::ana/op ::ana/do :form '(do 42 x)} (trim ast)))
      (is (= [:const] (map :op (:statements ast))))
      (is (= :var (:op (:ret ast))))
      (is (= [:statements :ret] (:children ast)))))
  (testing "an empty do returns nil"
    (let [ast (analyze1 '(do))]
      (is (= [] (:statements ast)))
      (is (nil? (-> ast :ret :val))))))

(deftest analyze-if-test
  (testing "the test, then and else branches are analyzed"
    (let [ast (analyze1 '(if true 1 x))]
      (is (= {:op :if ::ana/op ::ana/if :form '(if true 1 x)} (trim ast)))
      (is (= [:const :const :var]
             (map :op [(:test ast) (:then ast) (:else ast)])))
      (is (= [:test :then :else] (:children ast)))))
  (testing "a missing else branch is nil"
    (is (nil? (-> (analyze1 '(if true 1)) :else :val))))
  (testing "the wrong number of arguments is rejected"
    (is (throws? #(analyze1 '(if true))))
    (is (throws? #(analyze1 '(if true 1 2 3))))))

(deftest analyze-let-test
  (testing "bindings are analyzed in turn, and the body is a do"
    (let [ast (analyze1 '(let* [a 1 b a] (inc b) b))]
      (is (= {:op :let ::ana/op ::ana/let :form '(let* [a 1 b a] (inc b) b)}
             (trim ast)))
      (is (= [:bindings :body] (:children ast)))
      (is (= ['a 'b] (map :name (:bindings ast))))
      (is (= [:const] (map (comp :op :init) [(first (:bindings ast))])))
      (is (= :local (-> ast :bindings second :init :op)) "b's init sees a")
      (is (true? (:body? (:body ast))))
      (is (= :do (:op (:body ast))))))
  (testing "a let*-bound symbol is a local in the body"
    (let [ast (analyze1 '(let* [a 1] a))]
      (is (= :local (-> ast :body :ret :op)))
      (is (= 'a (-> ast :body :ret :name)))))
  (testing "a let*-bound symbol is not a local after the let*"
    (let [ast (analyze1 '(do (let* [a 1] a) a))]
      (is (= :var (-> ast :ret :op)))))
  (testing "malformed bindings are rejected"
    (is (throws? #(analyze1 '(let* [a] a))))
    (is (throws? #(analyze1 '(let* (a 1) a))))
    (is (throws? #(analyze1 '(let* [ns/a 1] a))))))

(deftest analyze-loop-test
  (testing "loop* binds like let*, and recur is analyzed in its body"
    (let [ast (analyze1 '(loop* [a 1] (recur (inc a))))]
      (is (= {:op :loop ::ana/op ::ana/loop :form '(loop* [a 1] (recur (inc a)))}
             (trim ast)))
      (is (= :recur (-> ast :body :ret :op))))))

(deftest analyze-fn-test
  (testing "fn* has its methods analyzed"
    ;; the form is read with metadata, which would wrap it in a :with-meta node
    (let [ast (analyze1 (with-meta '(fn* [a] 1 (inc a)) nil))]
      (is (= {:op :fn ::ana/op ::ana/fn :form '(fn* [a] 1 (inc a))} (trim ast)))
      (is (= 1 (count (:methods ast))))
      (is (= :fn-method (-> ast :methods first :op))))))

(deftest analyze-throw-test
  (testing "throw analyzes its exception"
    (let [ast (analyze1 '(throw 1))]
      (is (= {:op :throw ::ana/op ::ana/throw :form '(throw 1)} (trim ast)))
      (is (= :const (-> ast :exception :op))))))

(deftest analyze-invoke-test
  (testing "a list headed by a symbol that is not a special form is an invocation"
    (let [ast (analyze1 '(inc 1))]
      (is (= {:op :invoke ::ana/op ::ana/invoke :form '(inc 1)} (trim ast)))
      (is (= :var (-> ast :fn :op)))
      (is (= [1] (map :val (:args ast))))
      (is (= [:fn :args] (:children ast)))))
  (testing "the head may be any supported form"
    (is (= :invoke (:op (analyze1 '((quote f) 1)))))))

(deftest analyze-var-special-test
  (testing "(var x) is the-var, whose var is the qualified symbol"
    (let [ast (an/analyze '(var x))]
      (is (= {:op :the-var ::ana/op ::ana/the-var :form '(var x)} (trim ast)))
      (is (= (var-sym 'x) (:var ast))))))

(deftest analyze-quote-test
  (testing "a quoted form is a constant, and is not analyzed"
    (let [ast (an/analyze '(quote (a b)))]
      (is (= {:op :quote ::ana/op ::ana/quote :form '(quote (a b))} (trim ast)))
      (is (= '(a b) (-> ast :expr :val)))
      (is (true? (:literal? ast)))
      (is (= [:expr] (:children ast))))))

(deftest analyze-do-test
  (testing "the last form is the return value, the others are statements"
    (let [ast (an/analyze '(do 42 x))]
      (is (= {:op :do ::ana/op ::ana/do :form '(do 42 x)} (trim ast)))
      (is (= [:const] (map :op (:statements ast))))
      (is (= :var (:op (:ret ast))))
      (is (= [:statements :ret] (:children ast)))))
  (testing "an empty do returns nil"
    (let [ast (an/analyze '(do))]
      (is (= [] (:statements ast)))
      (is (nil? (-> ast :ret :val))))))

(deftest analyze-if-test
  (testing "the test, then and else branches are analyzed"
    (let [ast (an/analyze '(if true 1 x))]
      (is (= {:op :if ::ana/op ::ana/if :form '(if true 1 x)} (trim ast)))
      (is (= [:const :const :var]
             (map :op [(:test ast) (:then ast) (:else ast)])))
      (is (= [:test :then :else] (:children ast)))))
  (testing "a missing else branch is nil"
    (is (nil? (-> (an/analyze '(if true 1)) :else :val))))
  (testing "the wrong number of arguments is rejected"
    (is (throws? #(an/analyze '(if true))))
    (is (throws? #(an/analyze '(if true 1 2 3))))))

(deftest analyze-let-test
  (testing "bindings are analyzed in turn, and the body is a do"
    (let [ast (an/analyze '(let* [a 1 b a] (inc b) b))]
      (is (= {:op :let ::ana/op ::ana/let :form '(let* [a 1 b a] (inc b) b)}
             (trim ast)))
      (is (= [:bindings :body] (:children ast)))
      (is (= ['a 'b] (map :name (:bindings ast))))
      (is (= [:const] (map (comp :op :init) [(first (:bindings ast))])))
      (is (= :local (-> ast :bindings second :init :op)) "b's init sees a")
      (is (true? (:body? (:body ast))))
      (is (= :do (:op (:body ast))))))
  (testing "a let*-bound symbol is a local in the body"
    (let [ast (an/analyze '(let* [a 1] a))]
      (is (= :local (-> ast :body :ret :op)))
      (is (= 'a (-> ast :body :ret :name)))))
  (testing "a let*-bound symbol is not a local after the let*"
    (let [ast (an/analyze '(do (let* [a 1] a) a))]
      (is (= :var (-> ast :ret :op)))))
  (testing "malformed bindings are rejected"
    (is (throws? #(an/analyze '(let* [a] a))))
    (is (throws? #(an/analyze '(let* (a 1) a))))
    (is (throws? #(an/analyze '(let* [ns/a 1] a))))))

(deftest analyze-loop-test
  (testing "loop* binds like let*, and recur is analyzed in its body"
    (let [ast (an/analyze '(loop* [a 1] (recur (inc a))))]
      (is (= {:op :loop ::ana/op ::ana/loop :form '(loop* [a 1] (recur (inc a)))}
             (trim ast)))
      (is (= :recur (-> ast :body :ret :op))))))

(deftest analyze-fn-test
  (testing "fn* has its methods analyzed"
    ;; the form is read with metadata, which would wrap it in a :with-meta node
    (let [ast (an/analyze (with-meta '(fn* [a] 1 (inc a)) nil))]
      (is (= {:op :fn ::ana/op ::ana/fn :form '(fn* [a] 1 (inc a))} (trim ast)))
      (is (= 1 (count (:methods ast))))
      (is (= :fn-method (-> ast :methods first :op))))))

(deftest analyze-throw-test
  (testing "throw analyzes its exception"
    (let [ast (an/analyze '(throw 1))]
      (is (= {:op :throw ::ana/op ::ana/throw :form '(throw 1)} (trim ast)))
      (is (= :const (-> ast :exception :op))))))

(deftest analyze-invoke-test
  (testing "a list headed by a symbol that is not a special form is an invocation"
    (let [ast (an/analyze '(inc 1))]
      (is (= {:op :invoke ::ana/op ::ana/invoke :form '(inc 1)} (trim ast)))
      (is (= :var (-> ast :fn :op)))
      (is (= [1] (map :val (:args ast))))
      (is (= [:fn :args] (:children ast)))))
  (testing "the head may be any supported form"
    (is (= :invoke (:op (an/analyze '((quote f) 1)))))))

(deftest analyze-env-test
  (testing "every node carries the namespace it was analyzed in"
    (is (= (ns-sym) (-> (an/analyze 1) :env :ns)))
    (is (= (ns-sym) (-> (an/analyze [1]) :items first :env :ns))))
  (testing "items are analyzed in an expression context, statements in a statement context"
    (is (= :ctx/expr (:context (:env (first (:items (an/analyze [1])))))))
    (is (= :ctx/statement (:context (:env (first (:statements (an/analyze '(do 1 2))))))))))

(deftest analyze-unsupported-test
  (testing "special forms and macros that are not supported are rejected"
    (doseq [form '[(def x 1) (set! x 1) (new Object) (. x foo) (try 1 (catch x e e))
                   (letfn* [f (fn* [] 1)] 1) (let [a 1] a) (fn [x] x) (when true 1)
                   (defn f [] 1) (ns foo) (-> 1 inc)]]
      (is (throws? #(an/analyze form)) (str "expected " form " to be rejected"))))
  (testing "a macro in a nested position is rejected too"
    (is (throws? #(an/analyze '[1 (when true 2)]))))
  (testing "() is a constant, as in typed.cljc.analyzer"
    (is (= :const (:op (an/analyze '()))))))
