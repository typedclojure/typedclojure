;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.runtime
  "Runtime support for Typed Clojure under Scittle.

  Scittle has no compile step, so `ann` cannot expand into a checker call as
  typed.clojure's macros do. Instead it records the annotation in a registry at
  runtime, and typed.scittle.checker reads the registry when it checks a form.
  Type syntax is stored unevaluated, and the checker parses it.")

(defonce ^:private registry (atom {}))

(defn register-ann!
  "Records that the qualified symbol `qsym` is annotated with the unevaluated
  type syntax `type-syntax`. Returns `qsym`."
  [qsym type-syntax]
  (swap! registry assoc qsym type-syntax)
  qsym)

(defn annotation
  "Returns the type syntax annotated for the qualified symbol `qsym`, or nil."
  [qsym]
  (get @registry qsym))

(defn annotations
  "Returns every annotation, as a map from qualified symbol to type syntax."
  []
  @registry)

(defn reset-annotations!
  "Removes every annotation."
  []
  (reset! registry {}))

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
