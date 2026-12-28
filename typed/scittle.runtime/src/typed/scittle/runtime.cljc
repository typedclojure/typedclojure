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

(defn register-ann!
  "Records that the qualified symbol `qsym` is annotated with the unevaluated
  type syntax `type-syntax`. Returns `qsym`."
  [qsym type-syntax]
  (env/swap-checker! (::env/checker (scittle-env/scittle-opts))
                     assoc-in [scittle-env/annotations-kw qsym] type-syntax)
  qsym)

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

(defmacro ann
  "Annotates `varsym` with the type `type`, at runtime. Like typed.clojure/ann,
  an unqualified `varsym` is qualified in the current namespace. `type` is not
  evaluated.

  eg. (ann foo Long)
      (ann another.ns/bar (Vector Long))"
  [varsym type]
  (let [qsym (if (qualified-symbol? varsym)
               varsym
               (symbol (str (ns-name *ns*)) (name varsym)))]
    `(register-ann! '~qsym '~type)))
