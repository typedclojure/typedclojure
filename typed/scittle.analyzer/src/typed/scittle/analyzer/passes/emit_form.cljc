;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.scittle.analyzer.passes.emit-form
  "Returns the form an AST from typed.scittle.analyzer represents. This is the Scittle
  counterpart of typed.clj.analyzer.passes.emit-form. The portable emit-form of
  typed.cljc.analyzer does the work for every op; this namespace overrides the ops whose
  output depends on the host, and keeps the metadata and option handling of the JVM pass.

  The differences from the JVM are:
    * a :var node's :var is already the qualified symbol (Scittle has no Var objects), so
      :qualified-symbols and :qualified-vars use it rather than the Var's namespace and name.
    * a :the-var node is emitted as (var <qualified symbol>).
    * a host class is never a constant or a node's class, so :const and the Java ops
      (:method, :deftype, :reify, :case, :static-field, ...) are not overridden: the analyzer
      does not produce them. `def` is rejected by the analyzer, so :def is not overridden
      either."
  (:require [typed.cljc.analyzer.passes.emit-form :as default]))

(defmulti -emit-form
  "Emits the form of `ast`, with `opts`. Dispatches on :op, and falls back to the portable
  emit-form for the ops not overridden here."
  (fn [{:keys [op]} _] op))

(defn- can-carry-meta?
  "Whether `x` can have metadata attached. Scittle has no IObj check that is portable, so
  the collections and symbols the portable emit-form produces are listed."
  [x]
  (or (symbol? x) (seq? x) (vector? x) (map? x) (set? x)))

(defn -emit-form*
  "Emits the form of `ast`, carrying the metadata of its source form over to the result."
  [{:keys [form] :as ast} opts]
  (let [expr (-emit-form ast opts)]
    (if-let [m (and (can-carry-meta? expr)
                    (meta form))]
      (with-meta expr (merge m (meta expr)))
      expr)))

(defn emit-form
  "Returns the form represented by `ast`. Opts is a set of options, valid options are:
    * :hygienic
    * :qualified-vars (DEPRECATED, use :qualified-symbols instead)
    * :qualified-symbols"
  ([ast] (emit-form ast #{}))
  ([ast opts]
   (binding [default/-emit-form* -emit-form*]
     (-emit-form* ast opts))))

(defn emit-hygienic-form
  "Returns the hygienic form represented by `ast`."
  [ast]
  (emit-form ast #{:hygienic}))

(defmethod -emit-form :default
  [ast opts]
  (default/-emit-form ast opts))

(defmethod -emit-form :var
  [{:keys [form var]} opts]
  (if (or (:qualified-symbols opts)
          (:qualified-vars opts))
    (with-meta var (meta form))
    form))

(defmethod -emit-form :the-var
  [{:keys [var]} _opts]
  (list 'var var))
