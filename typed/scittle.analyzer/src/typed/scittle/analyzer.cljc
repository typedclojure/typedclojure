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

  Entry points: `analyze` (a form to a fully analyzed AST, in the current
  namespace) and `default-opts`."
  (:require [typed.cljc.analyzer :as ana]
            [typed.cljc.analyzer.ast :as ast]))

(def ^:private rejected-heads
  "Special forms and macros that the portable analyzer would otherwise analyze.
  Those that need host support it does not have are rejected, and so are the
  macros, which are not macroexpanded here."
  '#{def set! new . try catch finally letfn* monitor-enter monitor-exit
     reify* deftype* case* import* js* let fn defn loop when when-not when-let
     if-let cond and or -> ->> ns})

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

(defn default-opts
  "The opts for typed.cljc.analyzer under Scittle. Each hook is a function of
  the arguments the portable analyzer passes it."
  []
  {::ana/unanalyzed unanalyzed
   ::ana/analyze-outer analyze-outer
   ::ana/parse parse
   ::ana/macroexpand-1 (fn [form _env _opts] form)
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
  [form]
  (let [opts (default-opts)
        env {:ns (ns-name *ns*)
             :context :ctx/expr
             :locals {}}]
    (expand (ana/analyze form env opts) opts)))
