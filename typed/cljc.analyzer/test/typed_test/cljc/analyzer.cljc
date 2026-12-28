;; Tests for the portable analyzer. These use a small host, defined here, that
;; supplies the hooks typed.cljc.analyzer expects in its opts. The host has no
;; macros, and resolves only the symbols in `known-vars`. It runs on the JVM and
;; under Scittle.
(ns ^:typed.clojure typed-test.cljc.analyzer
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :bb [clojure.test :refer [deftest is testing]]
               :cljr [clojure.test :refer [deftest is testing]]
               :default [scittle.testing :refer [deftest is testing]])
            [typed.cljc.analyzer :as ana]
            [typed.cljc.analyzer.ast :as ast]))

(def ^:private ns-sym (ns-name *ns*))

(def ^:private known-vars
  "The symbols the host resolves, to vars."
  '#{+ inc str})

(defn- var-value
  "The host's value for a var named `sym`."
  [sym]
  {::var true
   :sym (symbol "clojure.core" (name sym))})

(defn- host-unanalyzed
  "An :unanalyzed node for `form`, analyzed later by the analyze-outer hook."
  [form env opts]
  {:op :unanalyzed
   ::ana/op ::ana/unanalyzed
   :form form
   :env env
   ::ana/config {}})

(defn- host-analyze-outer
  "Analyzes an :unanalyzed node, and records the namespace in its env."
  [ast opts]
  (if (= :unanalyzed (:op ast))
    (-> (ana/analyze-form (:form ast) (:env ast) opts)
        (assoc ::ana/config (::ana/config ast))
        (assoc-in [:env :ns] ns-sym))
    ast))

(defn- host-opts []
  {::ana/unanalyzed host-unanalyzed
   ::ana/analyze-outer host-analyze-outer
   ::ana/parse ana/-parse
   ::ana/macroexpand-1 (fn [form _env _opts] form)
   ::ana/resolve-sym (fn [sym _env _opts]
                       (when (known-vars sym)
                         (var-value sym)))
   ::ana/var? (fn [x _opts] (boolean (and (map? x) (::var x))))
   ::ana/var->sym (fn [v _opts] (when (and (map? v) (::var v)) (:sym v)))
   ::ana/create-var (fn [sym _env _opts] {::var true :sym (symbol (str ns-sym) (name sym))})
   ::ana/current-ns-name (fn [_env _opts] ns-sym)
   ::ana/resolve-ns (fn [_sym _env _opts] nil)})

(defn- empty-env [] {:ns ns-sym :locals {}})

(defn- analyze1
  "Analyzes `form`, leaving its children unanalyzed."
  [form]
  (ana/analyze form (empty-env) (host-opts)))

(defn- expand
  "Analyzes the unanalyzed nodes of `ast` and its children until a fixed point."
  [ast]
  (-> (ana/analyze-outer-root ast (host-opts))
      (ast/update-children expand)))

(defn- analyze-all
  "Analyzes `form` and all of its children."
  [form]
  (-> form analyze1 expand))

(defn- trim-unanalyzed [ast]
  (select-keys ast [:op :form ::ana/op]))

(defn- trim-do-body [ast]
  (-> ast
      (select-keys [:op ::ana/op :form :statements :ret :body?])
      (update :statements #(mapv trim-unanalyzed %))
      (update :ret trim-unanalyzed)))

(defn- throws? [f]
  (try (f) false
       (catch #?(:clj Throwable :cljs :default) _ true)))

(deftest unanalyzed-test
  (testing "an unanalyzed node holds its form, unexpanded"
    (is (= {:op :unanalyzed
            ::ana/op ::ana/unanalyzed
            :form 1}
           (trim-unanalyzed (host-unanalyzed 1 (empty-env) (host-opts)))))
    (is (= {:op :unanalyzed
            ::ana/op ::ana/unanalyzed
            :form '(do)}
           (trim-unanalyzed (host-unanalyzed '(do) (empty-env) (host-opts))))))
  (testing "the unanalyzed hook must be bound"
    (is (throws? #(ana/unanalyzed 1 (empty-env) {})))))

(deftest analyze-outer-test
  (testing "analyze-outer analyzes an unanalyzed node, and leaves other nodes alone"
    (let [ast (ana/analyze-outer (host-unanalyzed '(let* []) (empty-env) (host-opts))
                                 (host-opts))]
      (is (= {:op :let
              ::ana/op ::ana/let
              :form '(let* [])}
             (select-keys ast [:op ::ana/op :form]))))
    (let [ast (ana/analyze-outer {:op :const :form 1} (host-opts))]
      (is (= :const (:op ast))))))

(deftest analyze-const-test
  (testing "numbers, booleans, nil, strings and keywords are constants"
    (doseq [form [1 1.5 true false nil "s" :k]]
      (let [ast (analyze-all form)]
        (is (= :const (:op ast)))
        (is (= :typed.cljc.analyzer/const (::ana/op ast)))
        (is (= form (:val ast)))
        (is (= form (:form ast)))
        (is (true? (:literal? ast))))))
  (testing "a top-level form is marked :top-level"
    (is (true? (:top-level (analyze1 1))))
    (is (true? (:top-level (analyze-all 1))))))

(deftest analyze-vector-test
  (testing "vector items are unanalyzed until expanded"
    (let [ast (analyze1 [1 'a])]
      (is (= {:op :vector
              ::ana/op ::ana/vector
              :form [1 'a]}
             (select-keys ast [:op ::ana/op :form])))
      (is (= [{:op :unanalyzed ::ana/op ::ana/unanalyzed :form 1}
              {:op :unanalyzed ::ana/op ::ana/unanalyzed :form 'a}]
             (mapv trim-unanalyzed (:items ast))))))
  (testing "expanding a vector analyzes its items"
    (is (= [:const :local]
           (let [ast (-> (ana/analyze-form [1 'a] {:ns ns-sym :locals {'a {:op :const}}}
                                           (host-opts))
                         expand)]
             (mapv :op (:items ast)))))))

(deftest analyze-map-test
  (testing "a map has its keys and vals analyzed"
    (let [ast (analyze-all {1 2})]
      (is (= {:op :map
              ::ana/op ::ana/map}
             (select-keys ast [:op ::ana/op])))
      (is (= [:const] (map :op (:keys ast))))
      (is (= [:const] (map :op (:vals ast)))))))

(deftest analyze-set-test
  (testing "a set has its items analyzed"
    (let [ast (analyze-all #{1})]
      (is (= {:op :set
              ::ana/op ::ana/set}
             (select-keys ast [:op ::ana/op])))
      (is (= [:const] (map :op (:items ast)))))))

(deftest analyze-with-meta-test
  (testing "metadata on a collection literal is analyzed as its own node"
    (let [ast (analyze-all (with-meta #{'a} {'b 'c}))]
      (is (= {:op :with-meta
              ::ana/op ::ana/with-meta}
             (select-keys ast [:op ::ana/op])))
      (is (= :set (-> ast :expr :op)))
      (is (= :map (-> ast :meta :op))))))

(deftest analyze-do-test
  (testing :do
    (let [ast (analyze-all '(do 42 1))]
      (is (= {:op :do
              ::ana/op ::ana/do
              :form '(do 42 1)}
             (select-keys ast [:op ::ana/op :form])))
      (is (= [:const] (map :op (:statements ast))))
      (is (= :const (-> ast :ret :op))))
    (let [ast (analyze-all '(do))]
      (is (= [] (:statements ast)))
      (is (= :const (-> ast :ret :op)))
      (is (nil? (-> ast :ret :val))))))

(deftest analyze-if-test
  (testing :if
    (let [ast (analyze-all '(if 1 2 3))]
      (is (= {:op :if
              ::ana/op ::ana/if
              :form '(if 1 2 3)}
             (select-keys ast [:op ::ana/op :form])))
      (is (= [1 2 3] (map :val [(:test ast) (:then ast) (:else ast)])))
      (is (= [:test :then :else] (:children ast)))))
  (testing "if takes two or three arguments"
    (is (throws? #(analyze-all '(if 1))))
    (is (throws? #(analyze-all '(if 1 2 3 4))))))

(deftest analyze-quote-test
  (testing :quote
    (let [ast (analyze-all ''1)]
      (is (= {:op :quote
              ::ana/op ::ana/quote}
             (select-keys ast [:op ::ana/op])))
      (is (= :const (-> ast :expr :op)))
      (is (= 1 (-> ast :expr :val))))))

(deftest analyze-let-test
  (testing :let*
    (let [ast (analyze-all '(let* [a 1] (inc 42) (+ a)))]
      (is (= {:op :let
              ::ana/op ::ana/let
              :form '(let* [a 1] (inc 42) (+ a))}
             (select-keys ast [:op ::ana/op :form])))
      (is (= [{:op :binding
               ::ana/op ::ana/binding
               :name 'a}]
             (mapv #(select-keys % [:op ::ana/op :name]) (:bindings ast))))
      (is (= :const (-> ast :bindings first :init :op)))
      (is (= {:op :do
              ::ana/op ::ana/do
              :form '(do (inc 42) (+ a))
              :body? true}
             (select-keys (:body ast) [:op ::ana/op :form :body?])))))
  (testing "a let* local is a :local node in the body"
    (let [ast (analyze-all '(let* [a 1] a))]
      (is (= :local (-> ast :body :ret :op)))
      (is (= 'a (-> ast :body :ret :name)))))
  (testing "the let* local does not leak out of the let*: the host does not resolve a"
    (let [ast (analyze-all '(do (let* [a 1] a) a))]
      (is (= :maybe-class (-> ast :ret :op))))))

(deftest analyze-loop-test
  (testing :loop*
    (let [ast (analyze-all '(loop* [a 1] (inc 42) (+ a)))]
      (is (= {:op :loop
              ::ana/op ::ana/loop
              :form '(loop* [a 1] (inc 42) (+ a))}
             (select-keys ast [:op ::ana/op :form])))
      (is (= :binding (-> ast :bindings first :op)))))
  (testing :recur
    (let [ast (analyze-all '(loop* [a 1] (recur (+ a))))
          recur-node (-> ast :body :ret)]
      (is (= :recur (:op recur-node)))
      (is (= [:invoke] (map :op (:exprs recur-node)))))))

(deftest analyze-the-var-test
  (testing :the-var
    (let [ast (analyze-all '(var +))]
      (is (= {:op :the-var
              ::ana/op ::ana/the-var
              :form '(var +)}
             (select-keys ast [:op ::ana/op :form])))
      (is (= {::var true :sym 'clojure.core/+} (:var ast))))))

(deftest analyze-var-test
  (testing :var
    (let [ast (analyze-all '+)]
      (is (= {:op :var
              ::ana/op ::ana/var}
             (select-keys ast [:op ::ana/op])))
      (is (= '+ (:form ast)))
      (is (= {::var true :sym 'clojure.core/+} (:var ast)))))
  (testing "a symbol that is neither local nor resolvable is a maybe-class"
    (let [ast (analyze-all 'Unknown)]
      (is (= :maybe-class (:op ast))))))

(deftest analyze-local-test
  (testing :local
    (let [ast (ana/analyze 'a {:ns ns-sym
                               :locals {'a {:op :binding
                                            ::ana/op ::ana/binding
                                            :name 'a}}}
                           (host-opts))]
      (is (= {:op :local
              ::ana/op ::ana/local}
             (select-keys ast [:op ::ana/op])))
      (is (= 'a (:name ast))))))

(deftest analyze-fn-test
  (testing :fn*
    ;; source forms carry metadata, which wrapping-meta wraps in :with-meta
    (let [ast (analyze-all (with-meta '(fn* [a] 1 (+ a 2)) nil))]
      (is (= {:op :fn
              ::ana/op ::ana/fn
              :form '(fn* [a] 1 (+ a 2))}
             (select-keys ast [:op ::ana/op :form])))
      (is (= 1 (count (:methods ast))))
      (is (= :fn-method (-> ast :methods first :op)))
      (is (= :do (-> ast :methods first :body :op))))))

(deftest analyze-def-test
  (testing :def
    (let [ast (analyze-all '(def a 1))]
      (is (= {:op :def
              ::ana/op ::ana/def}
             (select-keys ast [:op ::ana/op])))
      (is (= 'typed-test.cljc.analyzer/a
             (-> ast :var :sym)))
      (is (= :const (-> ast :init :op))))))

(deftest analyze-throw-test
  (testing :throw
    (let [ast (analyze-all '(throw 1))]
      (is (= {:op :throw
              ::ana/op ::ana/throw
              :form '(throw 1)}
             (select-keys ast [:op ::ana/op :form])))
      (is (= :const (-> ast :exception :op))))))

(deftest analyze-try-test
  (testing :try
    (let [ast (analyze-all '(try 1 (catch Exception e (inc e)) (finally 3)))]
      (is (= {:op :try
              ::ana/op ::ana/try
              :form '(try 1 (catch Exception e (inc e)) (finally 3))}
             (select-keys ast [:op ::ana/op :form])))
      (is (= :do (-> ast :body :op)))
      (is (= :do (-> ast :finally :op))))))

(deftest analyze-set!-test
  (testing :set!
    (let [ast (analyze-all '(set! x 1))]
      (is (= {:op :set!
              ::ana/op ::ana/set!}
             (select-keys ast [:op ::ana/op])))
      (is (= :const (-> ast :val :op))))))

(deftest analyze-invoke-test
  (testing :invoke
    (let [ast (analyze-all '(a 1))]
      (is (= {:op :invoke
              ::ana/op ::ana/invoke}
             (select-keys ast [:op ::ana/op])))
      (is (= :maybe-class (-> ast :fn :op)))
      (is (= [:const] (map :op (:args ast)))))))

(deftest analyze-new-test
  (testing :new
    (let [ast (analyze-all '(new Foo 1))]
      (is (= {:op :new
              ::ana/op ::ana/new}
             (select-keys ast [:op ::ana/op])))
      (is (= :maybe-class (-> ast :class :op)))
      (is (= [:const] (map :op (:args ast)))))))

(deftest analyze-errors-test
  (testing "a nil head is rejected"
    (is (throws? #(analyze-all '(nil 1))))))

(deftest analyze-env-test
  (testing "analyzed nodes carry the namespace of the form"
    (is (= ns-sym (-> (analyze-all 1) :env :ns)))
    (is (= ns-sym (-> (analyze-all [1]) :items first :env :ns)))))
