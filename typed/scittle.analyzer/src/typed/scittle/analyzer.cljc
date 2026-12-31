;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.analyzer
  "Analyzes a Scittle form into an AST, using typed.cljc.analyzer as typed.clj.analyzer
  does. The portable analyzer does the work; this namespace supplies the host
  hooks (in `default-opts`) for Scittle, where there are no Var objects and no
  macroexpansion of the host's own.

  Nodes are typed.cljc.analyzer nodes, with the same ops and keys. The
  differences from the JVM are:
    * a symbol that is not let*-bound is a :var node whose :var is its
      qualified symbol (Scittle has no Var objects), so every such symbol
      resolves, to the current namespace unless it is qualified.
    * a macro or special form that is not supported is rejected with an
      ex-info, instead of being analyzed as an invocation. Forms are not
      macroexpanded. See `rejected-heads`.

  Supported forms: constants, vectors, maps, sets, symbols, metadata on
  collections, (quote x), (do ...), (if ...), (let* ...), (loop* ...),
  (recur ...), (fn* ...), (var x), (throw x) and invocations.

  The common macros are desugared to these forms, without destructuring:
  let, loop, fn, when, when-not, if-let, when-let, cond, and, or, -> and ->>.

  Entry points: `analyze` (a form to a fully analyzed AST, in the current
  namespace) and `default-opts`."
  (:refer-clojure :exclude [macroexpand-1])
  (:require [typed.cljc.analyzer :as ana]
            [typed.cljc.analyzer.ast :as ast]))

(def ^:private rejected-heads
  "Special forms and macros that the portable analyzer would otherwise analyze.
  Those that need host support it does not have are rejected. The macros in
  `desugarers` are expanded before this check, so they are not listed here."
  '#{def set! new . try catch finally letfn* monitor-enter monitor-exit
     reify* deftype* case* import* js* defn ns})

(defn- binding-pairs
  "The [sym init] pairs of the binding vector `bindings` of `form`. Rejects
  destructuring, which is not supported."
  [bindings form]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (throw (ex-info (str "Bindings must be a vector of symbol/value pairs: " (pr-str form))
                    {:form form})))
  (let [pairs (partition 2 bindings)]
    (doseq [[sym _] pairs]
      (when-not (symbol? sym)
        (throw (ex-info (str "Destructuring is not supported: " (pr-str form))
                        {:form form}))))
    pairs))

(defn- desugar-let [form]
  (let [[_ bindings & body] form]
    (binding-pairs bindings form)
    `(let* ~bindings (do ~@body))))

(defn- desugar-loop [form]
  (let [[_ bindings & body] form]
    (binding-pairs bindings form)
    `(loop* ~bindings (do ~@body))))

(defn- desugar-fn [form]
  (let [[_ & args] form
        [fn-name args] (if (symbol? (first args))
                         [(first args) (rest args)]
                         [nil args])
        arities (if (vector? (first args)) [args] args)]
    (doseq [[params] arities]
      (when-not (and (vector? params) (every? #(or (symbol? %) (= '& %)) params))
        (throw (ex-info (str "Destructuring is not supported: " (pr-str form))
                        {:form form}))))
    `(fn* ~@(when fn-name [fn-name])
          ~@(for [[params & body] arities]
              (list params (cons 'do body))))))

(defn- desugar-when [form]
  (let [[_ test & body] form]
    `(if ~test (do ~@body) nil)))

(defn- desugar-when-not [form]
  (let [[_ test & body] form]
    `(if ~test nil (do ~@body))))

(defn- desugar-if-let [form]
  (let [[_ bindings then else] form
        [[sym init] :as pairs] (binding-pairs bindings form)
        tmp (gensym "if-let-tmp")]
    (when-not (= 1 (count pairs))
      (throw (ex-info (str "if-let takes one binding: " (pr-str form)) {:form form})))
    `(let* [~tmp ~init]
       (if ~tmp (let* [~sym ~tmp] ~then) ~else))))

(defn- desugar-when-let [form]
  (let [[_ bindings & body] form
        [[sym init] :as pairs] (binding-pairs bindings form)
        tmp (gensym "when-let-tmp")]
    (when-not (= 1 (count pairs))
      (throw (ex-info (str "when-let takes one binding: " (pr-str form)) {:form form})))
    `(let* [~tmp ~init]
       (if ~tmp (let* [~sym ~tmp] (do ~@body)) nil))))

(defn- desugar-cond [form]
  (let [clauses (rest form)]
    (when (odd? (count clauses))
      (throw (ex-info (str "cond requires an even number of forms: " (pr-str form))
                      {:form form})))
    (reduce (fn [acc [test expr]] `(if ~test ~expr ~acc))
            nil
            (reverse (partition 2 clauses)))))

(defn- desugar-and [form]
  (let [[_ & xs] form]
    (cond
      (empty? xs) true
      (empty? (rest xs)) (first xs)
      :else (let [tmp (gensym "and-tmp")]
              `(let* [~tmp ~(first xs)]
                 (if ~tmp ~(list* 'and (rest xs)) ~tmp))))))

(defn- desugar-or [form]
  (let [[_ & xs] form]
    (cond
      (empty? xs) nil
      (empty? (rest xs)) (first xs)
      :else (let [tmp (gensym "or-tmp")]
              `(let* [~tmp ~(first xs)]
                 (if ~tmp ~tmp ~(list* 'or (rest xs))))))))

(defn- thread-step
  "Threads `acc` into `step` as the first argument (when `first?`) or the last."
  [first? acc step]
  (cond
    (seq? step) (if first?
                  (list* (first step) acc (rest step))
                  (apply list (concat step [acc])))
    :else (list step acc)))

(defn- desugar-thread [first?]
  (fn [form]
    (let [[_ x & steps] form]
      (reduce (fn [acc step] (thread-step first? acc step)) x steps))))

(def ^:private desugarers
  "Macros expanded by the Scittle analyzer, from the macro name to a function of
  the form. Each expansion uses only special forms, these macros, and the
  functions they call. Destructuring is rejected."
  {'let desugar-let
   'loop desugar-loop
   'fn desugar-fn
   'when desugar-when
   'when-not desugar-when-not
   'if-let desugar-if-let
   'when-let desugar-when-let
   'cond desugar-cond
   'and desugar-and
   'or desugar-or
   '-> (desugar-thread true)
   '->> (desugar-thread false)})

(defn- qualify
  "Qualifies `sym` in the namespace of `env`, unless it is already qualified."
  [env sym]
  (if (qualified-symbol? sym)
    sym
    (symbol (str (:ns env)) (name sym))))

(defn- unanalyzed
  "An :unanalyzed node for `form`, which analyze-outer analyzes."
  [form env _opts]
  {:op :unanalyzed
   ::ana/op ::ana/unanalyzed
   :form form
   :env env
   ::ana/config {}})

(defn- analyze-outer
  "Analyzes an :unanalyzed node, and returns every other node unchanged."
  [ast opts]
  (if (= :unanalyzed (:op ast))
    (-> (ana/analyze-form (:form ast) (:env ast) opts)
        (assoc ::ana/config (::ana/config ast)))
    ast))

(defn- parse
  "Parses a special form or invocation. Rejects the forms in `rejected-heads`."
  [form env opts]
  (let [head (first form)]
    (when (contains? rejected-heads head)
      (throw (ex-info (str "Unsupported special form or macro: " head)
                      {:form form})))
    (ana/-parse form env opts)))

;;FIXME use normal macroexpand-1
(defn- macroexpand-1
  "Expands the desugared macros in `desugarers`, unless the head is a local.
  Any other form is returned unchanged."
  [form env _opts]
  (let [head (when (seq? form) (first form))]
    (if (and (symbol? head)
             (not (qualified-symbol? head))
             (not (contains? (:locals env) head))
             (contains? desugarers head))
      ((get desugarers head) form)
      form)))

(defn default-opts
  "The opts for typed.cljc.analyzer under Scittle. Each hook is a function of
  the arguments the portable analyzer passes it."
  []
  {::ana/unanalyzed unanalyzed
   ::ana/analyze-outer analyze-outer
   ::ana/parse parse
   ::ana/macroexpand-1 macroexpand-1
   ::ana/resolve-sym (fn [sym env _opts] (qualify env sym))
   ::ana/var? (fn [x _opts] (symbol? x))
   ::ana/var->sym (fn [v _opts] (when (symbol? v) v))
   ::ana/resolve-ns (fn [_sym _env _opts] nil)
   ::ana/current-ns-name (fn [env _opts] (:ns env))})

(defn- expand
  "Analyzes the unanalyzed nodes of `ast` and of its children, to a fixed point."
  [ast opts]
  (-> (ana/analyze-outer-root ast opts)
      (ast/update-children #(expand % opts))))

(defn analyze
  "Returns the AST of `form`, analyzed in the current namespace, with every
  child analyzed. Throws an ex-info for an unsupported form."
  ([form] (analyze {:ns (ns-name *ns*)
                    :context :ctx/expr
                    :locals {}}))
  ([form env]
   (let [opts (default-opts)]
     (expand (ana/analyze form env opts) opts))))
