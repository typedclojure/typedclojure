;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.analyzer
  "Analyzes a Scittle form into an AST, as typed.cljc.analyzer does. Each node is
  a plain map with a plain :op (eg :const) and a namespace-qualified
  :typed.cljc.analyzer/op. Where a node has the same keys and meaning as the
  typed.cljc.analyzer node, it uses that analyzer's op value (eg
  :typed.cljc.analyzer/const for a const node). Each node also has :env, :form
  and :children, and the keys of its op. Nodes are maps, not records.

  The implementation-agnostic helpers (contexts, butlast+last) come from
  typed.cljc.analyzer.utils, which is portable to Scittle. The full
  typed.cljc.analyzer is not: it depends on clj-only forms.

  Supported forms:
    constants (nil, booleans, numbers, strings, keywords)
    vectors, maps, sets
    symbols, which are :local when let*-bound and :var otherwise
    (quote x), (do ...), (if test then else?), (let* [bindings] body...)
    invocations, (f args...), where f is any supported form

  Other special forms and macros (def, fn, let, loop, ...) are rejected with an
  ex-info. Forms are not macroexpanded.

  Keys:
    :const    :val :literal? true :type :meta nil
    :vector   :items
    :map      :keys :vals
    :set      :items
    :var      :var (the qualified symbol: Scittle has no Var objects) :meta nil
              :assignable? false
    :local    :name :local :let :assignable? false
    :quote    :expr (a :const node) :val :literal? true
    :do       :statements :ret (:body? true when it is a let* body)
    :if       :test :then :else
    :let      :bindings (each a :binding node) :body (a :do node)
    :binding  :name :init :local :let
    :invoke   :fn :args
  :env is {:ns <the namespace symbol the form is analyzed in>
           :context <:ctx/expr or :ctx/statement>
           :locals <map of let*-bound symbol to its :binding node>}."
  (:require [typed.cljc.analyzer.utils :as u]))

(declare analyze-form)

(def ^:private unsupported-heads
  "Special forms and macros that are not supported, so a list headed by one is
  rejected rather than analyzed as an invocation."
  '#{. def fn fn* if-let let letfn letfn* loop loop* new recur set! throw try var
     when when-let when-not cond and or -> ->> defn ns})

(defn- classify
  "The class of the constant `v`, as typed.cljc.analyzer's u/classify gives it."
  [v]
  (cond
    (nil? v) nil
    (boolean? v) 'Boolean
    (integer? v) 'Long
    (number? v) 'Double
    (string? v) 'String
    (keyword? v) 'Keyword
    (symbol? v) 'Symbol
    :else 'Object))

(defn- qualify
  "Qualifies `sym` in the namespace of `env`, unless it is already qualified."
  [env sym]
  (if (qualified-symbol? sym)
    sym
    (symbol (str (:ns env)) (name sym))))

(defn- node
  "A node with op `op` (eg :const), analyzed in `env` from `form`, with the
  typed.cljc.analyzer op of the same name, plus the keys in `extra`."
  [op env form extra]
  (merge {:op op
          :typed.cljc.analyzer/op (keyword "typed.cljc.analyzer" (name op))
          :env env
          :form form}
         extra))

(defn- analyze-const [env form]
  (node :const env form {:val form
                         :literal? true
                         :type (classify form)
                         :meta nil
                         :children []}))

(defn- analyze-items
  "Analyzes each of `forms` in an expression context."
  [env forms]
  (let [env (u/ctx env :ctx/expr)]
    (mapv #(analyze-form env %) forms)))

(defn- analyze-symbol [env sym]
  (if-let [binding (get (:locals env) sym)]
    (node :local env sym {:name sym
                          :local (:local binding)
                          :assignable? false
                          :children []})
    (node :var env sym {:var (qualify env sym)
                        :meta nil
                        :assignable? false
                        :children []
                        :typed.cljc.analyzer/op :typed.scittle.analyzer/var})))

(defn- analyze-quote [env [_ x :as form]]
  (when-not (= 2 (count form))
    (throw (ex-info (str "Wrong number of args to quote, had: " (dec (count form)))
                    {:form form})))
  (node :quote env form {:expr (analyze-const env x)
                         :val x
                         :literal? true
                         :children [:expr]}))

(defn- analyze-do
  "Analyzes the body of a do form. Its last expression is the return value, and
  an empty do returns nil."
  [env form]
  (let [[statements ret] (u/butlast+last (rest form))
        statements (mapv #(analyze-form (u/ctx env :ctx/statement) %) statements)
        ret (analyze-form env ret)]
    (node :do env form {:statements statements
                        :ret ret
                        :children [:statements :ret]})))

(defn- analyze-if [env [_ test then else :as form]]
  (let [n (count form)]
    (when-not (<= 3 n 4)
      (throw (ex-info (str "Wrong number of args to if, had: " (dec n))
                      {:form form}))))
  (node :if env form {:test (analyze-form (u/ctx env :ctx/expr) test)
                      :then (analyze-form env then)
                      :else (analyze-form env else)
                      :children [:test :then :else]}))

(defn- analyze-let* [env [_ bindings & body :as form]]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (throw (ex-info "let* requires a vector of an even number of forms for its bindings"
                    {:form form})))
  (let [[env* bs]
        (reduce (fn [[env* bs] [sym init]]
                  (when-not (and (symbol? sym) (not (qualified-symbol? sym)))
                    (throw (ex-info (str "Bad binding name: " (pr-str sym))
                                    {:form form})))
                  (let [b (node :binding env sym {:name sym
                                                  :init (analyze-form (u/ctx env* :ctx/expr) init)
                                                  :local :let
                                                  :children [:init]})]
                    [(assoc-in env* [:locals sym] b) (conj bs b)]))
                [env []]
                (partition 2 bindings))]
    (node :let env form {:bindings bs
                         :body (assoc (analyze-do env* (cons 'do body)) :body? true)
                         :children [:bindings :body]})))

(defn- analyze-invoke [env [f & args :as form]]
  (node :invoke env form {:fn (analyze-form (u/ctx env :ctx/expr) f)
                          :args (analyze-items env args)
                          :children [:fn :args]}))

(defn- analyze-form [env form]
  (cond
    (or (nil? form) (boolean? form) (number? form) (string? form) (keyword? form))
    (analyze-const env form)

    (vector? form)
    (let [items (analyze-items env form)]
      (node :vector env form {:items items
                              :children [:items]}))

    (map? form)
    (let [ks (analyze-items env (keys form))
          vs (analyze-items env (vals form))]
      (node :map env form {:keys ks
                           :vals vs
                           :children [:keys :vals]}))

    (set? form)
    (node :set env form {:items (analyze-items env form)
                         :children [:items]})

    (symbol? form)
    (analyze-symbol env form)

    (and (seq? form) (seq form))
    (let [head (first form)]
      (cond
        (and (symbol? head) (contains? unsupported-heads head))
        (throw (ex-info (str "Unsupported special form or macro: " head)
                        {:form form}))

        (= 'quote head) (analyze-quote env form)
        (= 'do head) (analyze-do env form)
        (= 'if head) (analyze-if env form)
        (= 'let* head) (analyze-let* env form)
        :else (analyze-invoke env form)))

    :else
    (throw (ex-info (str "Unsupported form: " (pr-str form)) {:form form}))))

(defn analyze
  "Returns the AST of `form`, analyzed in the current namespace. Throws an ex-info
  for an unsupported form."
  [form]
  (analyze-form {:ns (ns-name *ns*)
                 :context :ctx/expr
                 :locals {}}
                form))
