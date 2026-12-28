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

  Only constants, vectors and symbols are supported for now. Other forms are
  rejected with an ex-info.

  Keys:
    :const   :val :literal? true :type :meta nil
    :vector  :items
    :var     :var (the qualified symbol: Scittle has no Var objects) :meta nil
             :assignable? false
  :env is {:ns <the namespace symbol the form is analyzed in>}.")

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

(defn- analyze-form [env form]
  (cond
    (or (nil? form) (boolean? form) (number? form) (string? form) (keyword? form))
    {:op :const
     :typed.cljc.analyzer/op :typed.cljc.analyzer/const
     :env env
     :form form
     :val form
     :type (classify form)
     :literal? true
     :meta nil
     :children []}

    (vector? form)
    (let [items (mapv #(analyze-form env %) form)]
      {:op :vector
       :typed.cljc.analyzer/op :typed.cljc.analyzer/vector
       :env env
       :form form
       :items items
       :children [:items]})

    (symbol? form)
    {:op :var
     :typed.cljc.analyzer/op :typed.scittle.analyzer/var
     :env env
     :form form
     :var (qualify env form)
     :meta nil
     :assignable? false
     :children []}

    :else
    (throw (ex-info (str "Unsupported form: " (pr-str form))
                    {:form form}))))

(defn analyze
  "Returns the AST of `form`, analyzed in the current namespace. Throws an ex-info
  for an unsupported form."
  [form]
  (analyze-form {:ns (ns-name *ns*)} form))
