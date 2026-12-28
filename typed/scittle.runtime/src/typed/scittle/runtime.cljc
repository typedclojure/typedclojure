;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.runtime
  "Runtime support for Typed Clojure under Scittle.

  `ann` expands into a call to `register-ann!`, which records the annotation in
  the checker state when the form is evaluated. It does not call the checker.
  The checker state is the handoff: typed.scittle.checker reads it later, when
  it checks a form. The type syntax is stored unevaluated, and the checker
  parses it.

  typed.clojure's `ann` is similar. It expands into a runtime call to
  clojure.core.typed.impl/ann*, which parses the type and stores it in the
  checker environment (see clojure.core.typed.current-impl). The Scittle
  version stores the raw syntax instead, because parsing needs the checker.

  The checker state is an atom in typed.scittle.runtime.env, as typed.clojure's
  is in typed.clj.runtime.env and typed.cljs.runtime.env."
  (:require [typed.cljc.runtime.env :as env]
            [typed.scittle.runtime.env :as scittle-env]))

(defn- namespace-sym [ns]
  (if (symbol? ns) ns (ns-name ns)))

(defn qualify-sym
  "Qualifies the symbol `sym` as the annotation macros do, for the namespace
  `current-ns` (a symbol or namespace) whose aliases are `aliases` (a map from
  alias symbol to namespace symbol or namespace).

  An unqualified `sym` is qualified in `current-ns`. A qualified `sym` whose
  namespace part is an alias is qualified with the aliased namespace, so
  `env/X` becomes `full.ns.name/X`. Any other qualified `sym` is returned as it
  is."
  [current-ns aliases sym]
  (if (qualified-symbol? sym)
    (if-let [target (get aliases (symbol (namespace sym)))]
      (symbol (str (namespace-sym target)) (name sym))
      sym)
    (symbol (str (namespace-sym current-ns)) (name sym))))

(defn register-ann!
  "Records that the qualified symbol `qsym` is annotated with the unevaluated
  type syntax `type-syntax`. Returns `qsym`."
  [qsym type-syntax]
  (env/swap-checker! (::env/checker (scittle-env/scittle-opts))
                     assoc-in [scittle-env/annotations-kw qsym] type-syntax)
  qsym)

(defn register-alias!
  "Records that the qualified symbol `qsym` is a type alias for the unevaluated
  type syntax `type-syntax`. Returns `qsym`."
  [qsym type-syntax]
  (env/swap-checker! (::env/checker (scittle-env/scittle-opts))
                     assoc-in [scittle-env/aliases-kw qsym] type-syntax)
  qsym)

(defn alias
  "Returns the type syntax of the type alias `qsym`, or nil."
  [qsym]
  (get-in (env/deref-checker scittle-env/scittle-checker-atom)
          [scittle-env/aliases-kw qsym]))

(defn annotation
  "Returns the type syntax annotated for the qualified symbol `qsym`, or nil."
  [qsym]
  (get-in (env/deref-checker scittle-env/scittle-checker-atom)
          [scittle-env/annotations-kw qsym]))

(defn annotations
  "Returns every annotation, as a map from qualified symbol to type syntax."
  []
  (get (env/deref-checker scittle-env/scittle-checker-atom)
       scittle-env/annotations-kw {}))

(defn reset-annotations!
  "Removes every annotation."
  []
  (env/swap-checker! scittle-env/scittle-checker-atom
                     dissoc scittle-env/annotations-kw)
  nil)
