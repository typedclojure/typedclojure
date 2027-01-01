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

(def this-ns (ns-name *ns*))
(defn empty-env [] {:ns this-ns :locals {}})

(defn analyze1
  "Analyzes `form`, leaving its children unanalyzed."
  [form]
  (an/analyze form (empty-env)))

(defn- var-sym [s] (symbol (str this-ns) (str s)))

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
    (is (= :number (:type (analyze1 1))))
    (is (= :bool (:type (analyze1 true))))
    (is (= :nil (:type (analyze1 nil))))))

(deftest analyze-vector-test
  (testing "an empty vector"
    (let [ast (analyze1 [])]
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
    (let [ast (analyze1 {:a 1})]
      (is (= {:op :map ::ana/op ::ana/map :form {:a 1}} (trim ast)))
      (is (= [:keys :vals] (:children ast)))
      (is (= [:a] (map :val (:keys ast))))
      (is (= [1] (map :val (:vals ast)))))))

(deftest analyze-set-test
  (testing "a set has its items analyzed"
    (let [ast (analyze1 #{1})]
      (is (= {:op :set ::ana/op ::ana/set :form #{1}} (trim ast)))
      (is (= [:items] (:children ast)))
      (is (= [1] (map :val (:items ast)))))))

(deftest analyze-with-meta-test
  (testing "metadata on a collection is analyzed as a :with-meta node, whose meta is evaluated"
    (let [ast (analyze1 (with-meta #{'a} {'b 'c}))]
      (is (= {:op :with-meta ::ana/op ::ana/with-meta} (select-keys ast [:op ::ana/op])))
      (is (= :set (-> ast :expr :op)))
      (is (= :map (-> ast :meta :op))))))

(deftest analyze-var-test
  (testing "a symbol is a var, qualified in the current namespace"
    (let [ast (analyze1 'x)]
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

(deftest analyze-env-test
  (testing "every node carries the namespace it was analyzed in"
    (is (= this-ns (-> (analyze1 1) :env :ns)))
    (is (= this-ns (-> (analyze1 [1]) :items first :env :ns))))
  (testing "items are analyzed in an expression context, statements in a statement context"
    (is (= :ctx/expr (:context (:env (first (:items (analyze1 [1])))))))
    (is (= :ctx/statement (:context (:env (first (:statements (analyze1 '(do 1 2))))))))))

(deftest analyze-desugared-macros-test
  (testing "let, loop and fn are analyzed as let*, loop* and fn*"
    (is (= :let (:op (analyze1 '(let [a 1] a)))))
    (is (= :loop (:op (analyze1 '(loop [a 1] (recur a))))))
    ;; Scittle's fn expands to fn* with metadata, so the node may be wrapped in :with-meta.
    (is (contains? #{:fn :with-meta} (:op (analyze1 '(fn [a] a))))))
  (testing "when, cond and the threading macros are analyzed as their expansions"
    (is (= :if (:op (analyze1 '(when true 1)))))
    (is (= :if (:op (analyze1 '(cond true 1 :else 2)))))
    (is (= :invoke (:op (analyze1 '(-> 1 inc))))))
  (testing "and and or expand through a let, so they bind a temporary"
    (is (= :let (:op (analyze1 '(and 1 2))))))
  (testing "a cond with an odd number of forms is rejected"
    (is (throws? #(analyze1 '(cond true))))))

(deftest analyze-unsupported-test
  (testing "special forms and macros that are not supported are rejected"
    (doseq [form '[(def x 1) (set! x 1) (new Object) (. x foo) (try 1 (catch x e e))
                   (letfn* [f (fn* [] 1)] 1) (defn f [] 1) (ns foo)]]
      (is (throws? #(analyze1 form)) (str "expected " form " to be rejected"))))
  (testing "a rejected macro is rejected, also in a nested position"
    (is (throws? #(analyze1 '[1 (defn f [] 2)]))))
  (testing "destructuring is rejected by the desugared macros"
    (is (throws? #(analyze1 '(let [[a b] [1 2]] a))))
    (is (throws? #(analyze1 '(fn [{:keys [a]}] a)))))
  (testing "a symbol bound as a local is not a macro"
    (is (= :let (:op (analyze1 '(let [when 1] when))))))
  (testing "() is a constant, as in typed.cljc.analyzer"
    (is (= :const (:op (analyze1 '()))))))

(defn- hook
  "The default opts hook named by `k`, and the opts it is called with."
  [k]
  (let [opts (an/default-opts)]
    [(get opts k) opts]))

(deftest unanalyzed-test
  (testing "unanalyzed makes an :unanalyzed node holding the form and its env"
    (let [[unanalyzed opts] (hook ::ana/unanalyzed)
          env (empty-env)
          node (unanalyzed '(f 1) env opts)]
      (is (= :unanalyzed (:op node)))
      (is (= ::ana/unanalyzed (::ana/op node)))
      (is (= '(f 1) (:form node)))
      (is (= env (:env node)))
      (is (= {} (::ana/config node)))))
  (testing "the node is not analyzed until analyze-outer is applied"
    (let [[unanalyzed opts] (hook ::ana/unanalyzed)]
      (is (= :unanalyzed (:op (unanalyzed 1 (empty-env) opts)))))))

(deftest analyze-outer-test
  (testing "an :unanalyzed node is analyzed from its form and env"
    (let [[unanalyzed opts] (hook ::ana/unanalyzed)
          [analyze-outer _] (hook ::ana/analyze-outer)
          node (unanalyzed 1 (empty-env) opts)
          ast (analyze-outer node opts)]
      (is (= :const (:op ast)))
      (is (= 1 (:val ast)))))
  (testing "a macro form is expanded one step: the expansion is left :unanalyzed"
    (let [[unanalyzed opts] (hook ::ana/unanalyzed)
          [analyze-outer _] (hook ::ana/analyze-outer)
          node (analyze-outer (unanalyzed '(when true 1) (empty-env) opts) opts)]
      (is (= :unanalyzed (:op node)))
      (is (= '(if true (do 1)) (:form node)))))
  (testing "the config of the :unanalyzed node is kept on the analyzed node"
    (let [[analyze-outer opts] (hook ::ana/analyze-outer)
          node (assoc ((get (an/default-opts) ::ana/unanalyzed) 1 (empty-env) opts)
                      ::ana/config {:k :v})
          ast (analyze-outer node opts)]
      (is (= {:k :v} (::ana/config ast)))))
  (testing "a node that is not :unanalyzed is returned unchanged"
    (let [[analyze-outer opts] (hook ::ana/analyze-outer)
          node {:op :const ::ana/op ::ana/const :val 1}]
      (is (identical? node (analyze-outer node opts))))))

(deftest empty-env-test
  (testing "empty-env is the expression context, with no locals, in the namespace"
    (is (= {:context :ctx/expr :locals {} :ns 'foo} (an/empty-env 'foo)))))

(deftest resolve-ns-test
  (testing "Scittle has no namespace objects, so no symbol names a namespace"
    (is (nil? (an/resolve-ns 'str (empty-env) {})))))

(deftest resolve-sym-test
  (testing "an unqualified symbol is qualified in the namespace of the env"
    (is (= 'foo/x (an/resolve-sym 'x {:ns 'foo :locals {}} {}))))
  (testing "a qualified symbol is kept"
    (is (= 'bar/x (an/resolve-sym 'bar/x {:ns 'foo :locals {}} {})))))

(deftest var->sym-test
  (testing "a symbol standing for a var is returned"
    (is (= 'foo/x (an/var->sym 'foo/x {}))))
  (testing "anything else is nil"
    (is (nil? (an/var->sym 1 {})))
    (is (nil? (an/var->sym "x" {})))))

(deftest current-ns-name-test
  (testing "the namespace of the env is the current namespace"
    (let [[current-ns-name opts] (hook ::ana/current-ns-name)]
      (is (= 'foo (current-ns-name {:ns 'foo} opts))))))

(deftest var?-test
  (testing "a symbol is a var, anything else is not"
    (let [[var? opts] (hook ::ana/var?)]
      (is (true? (var? 'x opts)))
      (is (false? (var? 1 opts))))))

(deftest default-opts-test
  (testing "default-opts has a hook for each of the portable analyzer's host hooks"
    (is (= #{::ana/resolve-ns ::ana/current-ns-name ::ana/parse ::ana/unanalyzed
             ::ana/macroexpand-1 ::ana/analyze-outer ::ana/var? ::ana/var->sym
             ::ana/resolve-sym}
           (set (keys (an/default-opts)))))))

(deftest macroexpand-1-test
  (let [env (empty-env)
        opts (an/default-opts)
        mexp (fn [form] (an/macroexpand-1 form env opts))]
    (testing "a core macro is expanded with Scittle's macroexpand-1"
      (is (= '(if true (do 1)) (mexp '(when true 1)))))
    (testing "a form that is not a macro call is returned unchanged"
      (let [form '(inc 1)]
        (is (identical? form (mexp form))))
      (is (= 'x (mexp 'x)))
      (is (= 1 (mexp 1))))
    (testing "a local shadows a macro of the same name"
      (let [env {:ns 'user :locals {'when {}}}
            form '(when 1)]
        (is (identical? form (an/macroexpand-1 form env opts)))))
    (testing "a qualified core macro name is expanded, as the expansions of and and if-let use"
      (is (= 'let* (first (mexp (list #?(:clj 'clojure.core/let :cljs 'cljs.core/let) '[a 1] 'a))))))
    (testing "a qualified name outside the core namespaces is returned unchanged"
      (let [form '(foo/when true 1)]
        (is (identical? form (mexp form)))))
    (testing "a rejected macro is rejected, also when qualified by a core namespace"
      (is (throws? #(mexp '(defn f [] 1))))
      (is (throws? #(mexp '(cljs.core/ns foo)))))
    (testing "destructuring is rejected in the bindings of each binding macro"
      (is (throws? #(mexp '(loop [[a] [1]] a))))
      (is (throws? #(mexp '(when-let [[a] [1]] a))))
      (is (throws? #(mexp '(if-let [[a] [1]] a 2))))
      (is (throws? #(mexp '(fn [[a]] a)))))
    (testing "if-let takes exactly one binding"
      (is (throws? #(mexp '(if-let [a 1 b 2] a 3)))))
    (testing "when-let and loop take a binding vector of symbol/value pairs"
      (is (throws? #(mexp '(when-let [a 1 b] a))))
      (is (throws? #(mexp '(loop [a] a)))))
    (testing "a fn with a name and several arities is accepted"
      (is (= 'fn* (first (mexp '(fn f ([a] a) ([a b] b)))))))))

(deftest parse-test
  (testing "parse rejects the rejected special forms and macros"
    (is (throws? #(an/parse '(def x 1) (empty-env) (an/default-opts))))
    (is (throws? #(an/parse '(ns foo) (empty-env) (an/default-opts))))))

(deftest analyze-arities-test
  (testing "the one-argument analyze uses the current namespace"
    (let [ast (an/analyze 1)]
      (is (= :const (:op ast)))
      (is (= (ns-name *ns*) (-> ast :env :ns)))))
  (testing "the two-argument analyze is the three-argument analyze with no opts"
    (is (= (:op (an/analyze '(inc x) (empty-env)))
           (:op (an/analyze '(inc x) (empty-env) {})))))
  (testing "opts are merged over the default opts"
    (let [ast (an/analyze 'x (empty-env)
                          {::ana/resolve-sym (fn [_sym _env _opts] 'custom/x)})]
      (is (= 'custom/x (:var ast))))))
