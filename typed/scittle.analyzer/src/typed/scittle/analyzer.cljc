;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.scittle.analyzer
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
      ex-info, instead of being analyzed as an invocation. See `rejected-heads`.
    * a macro is expanded with Scittle's own `macroexpand-1`, as the Scittle
      REPL expands it, so `let`, `fn`, `cond`, `->` and the other macros expand
      to their Scittle expansions. Destructuring in their bindings is rejected.

  Supported forms: constants, vectors, maps, sets, symbols, metadata on
  collections, (quote x), (do ...), (if ...), (let* ...), (loop* ...),
  (recur ...), (fn* ...), (var x), (throw x) and invocations.

  Entry points: `analyze` (a form to a fully analyzed AST) and `default-opts`."
  (:refer-clojure :exclude [macroexpand-1])
  (:require [typed.cljc.analyzer :as ana]
            [typed.cljc.analyzer.ast :as ast]))

(def ^:private rejected-heads
  "Special forms and macros that the portable analyzer would otherwise analyze.
  Those that need host support it does not have are rejected. A rejected macro
  is checked before it is expanded, so its expansion is never analyzed."
  '#{def set! new . try catch finally letfn* monitor-enter monitor-exit
     reify* deftype* case* import* js* defn ns})

(def ^:private destructuring-heads
  "Macros whose bindings are checked for destructuring, which is not supported."
  '#{let loop fn if-let when-let})

(defn empty-env
  "Returns an empty env map"
  [nsym]
  {:context :ctx/expr
   :locals {}
   :ns nsym})

(defn- binding-pairs
  "The [sym init] pairs of the binding vector `bindings` of `form`. Rejects
  destructuring, which is not supported."
  [bindings form]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (throw (ex-info (str "Bindings must be a vector of symbol/value pairs: " (pr-str form))
                    {:form form})))
  (doseq [[sym _] (partition 2 bindings)]
    (when-not (symbol? sym)
      (throw (ex-info (str "Destructuring is not supported: " (pr-str form))
                      {:form form}))))
  (partition 2 bindings))

(defn- check-fn-params
  "Rejects a fn form whose parameters are destructured."
  [form]
  (let [[_ & args] form
        args (if (symbol? (first args)) (rest args) args)
        arities (if (vector? (first args)) [args] args)]
    (doseq [[params] arities]
      (when-not (and (vector? params) (every? #(or (symbol? %) (= '& %)) params))
        (throw (ex-info (str "Destructuring is not supported: " (pr-str form))
                        {:form form}))))))

(defn- check-destructuring
  "Rejects destructuring in the bindings of `form`, a macro whose head is `head`."
  [head form]
  (case head
    fn (check-fn-params form)
    (let loop when-let) (binding-pairs (second form) form)
    if-let (let [pairs (binding-pairs (second form) form)]
             (when-not (= 1 (count pairs))
               (throw (ex-info (str "if-let takes one binding: " (pr-str form)) {:form form}))))
    nil))

(defn- core-name
  "The name of the core macro `head` refers to: an unqualified symbol, or a symbol
  qualified by cljs.core or clojure.core (as the expansions of Scittle's macros
  are). Nil for any other head."
  [head]
  (cond
    (not (symbol? head)) nil
    (not (qualified-symbol? head)) head
    (contains? #{"cljs.core" "clojure.core"} (namespace head)) (symbol (name head))
    :else nil))

(defn macroexpand-1
  "If form represents a macro form, returns its expansion, else returns form.
  Expands with Scittle's `clojure.core/macroexpand-1`, unless the head is a local
  (locals shadow macros) or is not a core macro name. A rejected head is rejected
  first, and the bindings of a macro in `destructuring-heads` are checked first."
  [form env opts]
  (let [head (when (seq? form) (first form))
        core (core-name head)]
    (if (and core (not (contains? (:locals env) head)))
      (do
        (when (contains? rejected-heads core)
          (throw (ex-info (str "Unsupported special form or macro: " core)
                          {:form form})))
        (when (contains? destructuring-heads core)
          (check-destructuring core form))
        (clojure.core/macroexpand-1 form))
      form)))

(defn resolve-ns
  "Scittle has no namespace objects, so no symbol names a namespace."
  [ns-sym env opts]
  nil)

(defn resolve-sym
  "Qualifies `sym` in the current namespace of `env`, unless it is already qualified."
  [sym env opts]
  (if (qualified-symbol? sym)
    sym
    (symbol (str (:ns env)) (name sym))))

(defn var->sym
  "If given a symbol standing for a var, returns it, otherwise nil."
  [v opts]
  (when (symbol? v) v))

(defn parse
  "Parses a special form or invocation. Rejects the forms in `rejected-heads`."
  [form env opts]
  (let [head (first form)]
    (when (contains? rejected-heads head)
      (throw (ex-info (str "Unsupported special form or macro: " head)
                      {:form form})))
    (ana/-parse form env opts)))

(defn unanalyzed
  "An :unanalyzed node for `form`, which analyze-outer analyzes."
  [form env opts]
  {:op :unanalyzed
   ::ana/op ::ana/unanalyzed
   :form form
   :env env
   ::ana/config {}})

(defn -analyze-outer
  "If ast is :unanalyzed, then call analyze-form on it, otherwise returns ast."
  [ast {::ana/keys [current-ns-name] :as opts}]
  (case (:op ast)
    :unanalyzed (let [{::ana/keys [config]
                       :keys [form env]} ast
                      ast (-> form
                              (ana/analyze-form env opts)
                              (assoc ::ana/config config)
                              (assoc-in [:env :ns] (current-ns-name env opts)))]
                  ast)
    ast))

(defn- expand
  "Analyzes the unanalyzed nodes of `ast` and of its children, to a fixed point."
  [ast opts]
  (-> (ana/analyze-outer-root ast opts)
      (ast/update-children #(expand % opts))))

(declare default-opts)

(defn analyze
  "Returns the AST of `form`, analyzed in `env` (by default the current namespace),
  with every child analyzed. Throws an ex-info for an unsupported form.

  opts are merged into `default-opts`."
  ([form] (analyze form (empty-env (ns-name *ns*)) {}))
  ([form env] (analyze form env {}))
  ([form env opts]
   (let [opts (merge (default-opts) opts)]
     (expand (ana/analyze form env opts) opts))))

(defn current-ns-name
  "Returns the current namespace symbol of `env`."
  [env opts]
  (:ns env))

(defn default-opts
  "The opts for typed.cljc.analyzer under Scittle. Each hook is a function of
  the arguments the portable analyzer passes it."
  []
  {::ana/resolve-ns resolve-ns
   ::ana/current-ns-name current-ns-name
   ::ana/parse parse
   ::ana/unanalyzed unanalyzed
   ::ana/macroexpand-1 macroexpand-1
   ::ana/analyze-outer -analyze-outer
   ::ana/var? (fn [x _opts] (symbol? x))
   ::ana/var->sym var->sym
   ::ana/resolve-sym resolve-sym})
