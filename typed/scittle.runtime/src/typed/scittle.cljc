;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle
  "The Scittle counterpart of typed.clojure: the namespace user code requires
  to write type annotations. It re-exports the runtime macros, so that
  `(:require [typed.scittle :as t])` then `(t/ann foo Long)` works under Scittle.
  As parity with typed.clojure grows, more macros go here, and typed.clojure
  can later dispatch to this namespace for Scittle with a reader conditional."
  (:require [clojure.core.typed.internal :as internal]))

(defmacro ann
  "Annotates `varsym` with the type `type`, at runtime. An unqualified `varsym` is
  qualified in the current namespace. `type` is not evaluated. Expands to a call
  of the function typed.scittle.runtime/ann."
  [varsym type]
  (let [qsym ((requiring-resolve 'typed.scittle.runtime/qualify-sym) *ns* (ns-aliases *ns*) varsym)]
    `((requiring-resolve 'typed.scittle.runtime/register-ann!) '~qsym '~type)))

(defmacro defalias
  "Defines the type alias `name` for `type`, at runtime. An optional docstring may
  come before the type. `name` is qualified as `ann` qualifies its var. Neither
  argument is evaluated. Expands to a call of typed.scittle.runtime/register-alias!."
  [name & args]
  (let [type (last args)
        qsym ((requiring-resolve 'typed.scittle.runtime/qualify-sym) *ns* (ns-aliases *ns*) (symbol (str name)))]
    `((requiring-resolve 'typed.scittle.runtime/register-alias!) '~qsym '~type '~(ns-name *ns*))))

(defmacro anns
  "Annotates each var in the pairs `name type ...`, as typed.clojure's anns does. The
  names must be qualified. The types are not evaluated."
  [& body]
  (assert (even? (count body)) "Uneven arguments to anns")
  `(do ~@(for [[n t] (partition 2 body)]
           `(ann ~n ~t))))

(defmacro ann-protocol
  "Annotates the protocol `varsym` with its method types, as clojure.core.typed/ann-protocol
  does. An optional binder vector comes first. The method types are a map from method
  name to type syntax, given as pairs. Nothing is evaluated, and the checker parses the
  types when it first uses the protocol."
  [& args]
  (let [binder? (vector? (first args))
        binder (when binder? (first args))
        [varsym & methods] (if binder? (rest args) args)
        qsym ((requiring-resolve 'typed.scittle.runtime/qualify-sym) *ns* (ns-aliases *ns*) varsym)]
    `((requiring-resolve 'typed.scittle.runtime/register-protocol!)
      '~qsym '~(ns-name *ns*) '~binder '~(apply array-map methods))))

(defmacro ann-datatype
  "Declares the datatype `varsym`, with an optional binder vector first, as
  clojure.core.typed/ann-datatype does. Only the name and binder are recorded, so the
  datatype has no fields. Nothing is evaluated."
  [& args]
  (let [binder? (vector? (first args))
        binder (when binder? (first args))
        [varsym] (if binder? (rest args) args)
        qsym ((requiring-resolve 'typed.scittle.runtime/qualify-sym) *ns* (ns-aliases *ns*) varsym)]
    `((requiring-resolve 'typed.scittle.runtime/register-datatype!)
      '~qsym '~(ns-name *ns*) '~binder)))

(defmacro ann-many
  "Annotates each of the vars `varsyms` with the type `type`, as `ann` does."
  [type & varsyms]
  `(do ~@(for [varsym varsyms]
           `(ann ~varsym ~type))))

(defmacro ann-form
  "Returns `form`. The type is not checked at runtime: it is for the checker, which
  reads the form, and is not evaluated."
  [form _type]
  form)

(defmacro def
  "Defines the var `name`, as clojure.core/def does, and annotates it with `type`
  when the form has `:- type`. Like typed.clojure's t/def, the annotation syntax is
  (t/def name :- type val) or (t/def name val). `type` is not evaluated. Expands to
  an ann and a def."
  [name & args]
  (if (= :- (first args))
    (let [[_ type val] args]
      `(do (ann ~name ~type)
           (def ~name ~val)))
    `(def ~name ~(first args))))

(defmacro tc-ignore
  "Evaluates `body` without checking it. The checker does not check the body, so
  at runtime this is just `do`."
  [& body]
  `(do ~@body))

(defmacro fn
  "Like clojure.core/fn, but with optional annotations. Parses the form with the
  same parser as clojure.core.typed/fn, and expands to the untyped fn form."
  [& _]
  (:fn (internal/parse-fn* &form)))

(defmacro letfn>
  "Like clojure.core/letfn, but each function may be annotated as `name :- type`
  before its function form, as in `(letfn> [f :- type (f [x] body)] ...)`. The
  annotations are dropped, and the functions are expanded to clojure.core/letfn."
  [fnspecs & body]
  (let [specs (loop [xs (seq fnspecs), out []]
                (if (empty? xs)
                  out
                  (if (= :- (second xs))
                    (recur (drop 4 xs) (conj out (nth xs 3)))
                    (recur (drop 2 xs) (conj out (second xs))))))]
    `(letfn ~specs ~@body)))
