;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.runtime.resolve
  "Type symbol resolution for the Scittle parse. The Clojure parse resolves a symbol
  through the namespace it is parsed in (parse-in-ns): its aliases and refers, and
  the vars and classes they name. This namespace does the same under Scittle, where
  the namespace is found by name with find-ns.

  Loaded only when checking Scittle, by requiring-resolve from the parsers. The
  namespaces of typed (typed.clojure and typed.scittle) both become typed.clojure,
  so the typed.clojure method keys of the parsers apply to them too."
  (:require [clojure.core.typed.errors :as err]
            [typed.scittle.runtime :as rt]))

(def ^:private scittle-builtin-syms
  '{Any typed.clojure/Any
    Nothing typed.clojure/Nothing
    U typed.clojure/U})

(def ^:private scittle-atomic-syms
  '#{Nil Boolean Long Double String Keyword Symbol})

(def ^:private ns-rewrites-scittle {'typed.scittle 'typed.clojure})

(defn- parse-in-ns
  "The namespace symbol the type is parsed in, as clojure.core.typed.parse-ast
  finds it."
  [opts]
  (or (:typed.clj.checker.parse-unparse/parse-type-in-ns opts)
      (throw (ex-info "parse-type-in-ns unbound" {}))))

(defn resolve-type-scittle-sym
  "Canonical name of the type symbol `sym`, parsed in the namespace named by
  ::parse-type-in-ns in `opts`. A qualified symbol is qualified with the namespace
  its alias names in that namespace, or the namespace it names when it is not an
  alias. An unqualified symbol is resolved to the namespace it refers to, or to its
  built-in name. typed.scittle becomes typed.clojure."
  [sym opts]
  {:pre [(symbol? sym)]
   :post [(symbol? %)]}
  (let [nsym (parse-in-ns opts)]
    (if-some [ns (find-ns nsym)]
      (if-some [sym-ns (some-> sym namespace symbol)]
        (let [target (or (some-> ((ns-aliases ns) sym-ns) ns-name)
                         sym-ns)]
          (symbol (name (ns-rewrites-scittle target target)) (name sym)))
        (or (scittle-builtin-syms sym)
            (when-some [v (ns-resolve ns sym)]
              (when-some [vns (some-> v meta :ns ns-name)]
                (symbol (str vns) (name sym))))
            sym))
      (err/int-error (str "Cannot find namespace: " nsym) opts))))

(defn scittle-type-symbol
  "The type for the canonical symbol `sym`, which is not a built-in or a free
  variable. Atomic Scittle types become :Atomic, and a qualified name registered as a
  Scittle type alias becomes :Name. Throws otherwise."
  [sym opts]
  (cond
    (scittle-atomic-syms sym)
    {:op :Atomic :name sym :form sym}

    (and (qualified-symbol? sym)
         (rt/alias sym))
    {:op :Name :name sym :form sym}

    :else
    (err/int-error (str "Cannot resolve type: " (pr-str sym)) opts)))
