;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle
  "The Scittle counterpart of typed.clojure: the namespace the macros of typed.clojure
  expand into under Scittle (see typed.clojure). User code may also require it directly,
  as `(:require [typed.scittle :as t])`, then `(t/ann foo Long)`.

  Annotations are recorded at runtime, and the type syntax is stored unevaluated for the
  checker (typed.scittle.checker), which parses it when it checks a form. The macros
  that annotate a fn, def or protocol register the same annotations that typed.clojure's
  do, from the same parse as typed.clojure.internal.

  Ops that the Scittle checker does not check, such as `atom`, `ref` and `loop`, expand
  to their clojure.core form and keep their annotations as `ann-form`, which is identity
  at runtime. Declarations (`declare-names` and the like) expand to nil: the checker
  parses a stored alias when it checks a form, so a name can be used before its defalias
  is evaluated.

  Not ported: refs (Scittle has no clojure.core/ref), kinds (`declare-alias-kind`), and
  records with field types (`ann-record` records the datatype and its maker only)."
  (:refer-clojure :exclude [def fn defn loop atom ref defprotocol])
  (:require [clojure.core.typed.internal :as internal]
            [clojure.walk :as walk]))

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

(defmacro defn
  "Like clojure.core/defn, with optional annotations as typed.clojure's defn. The
  annotation is the function type that parse-fn* reassembles from the parameter and
  return types, and the var is defined with `def` and that type."
  [& args]
  (let [{:keys [name args]} (internal/parse-defn* args)
        init `(fn ~@args)
        {:keys [reassembled-fn-type]} (internal/parse-fn* init)]
    `(typed.scittle/def ~name :- ~reassembled-fn-type ~init)))

(clojure.core/defn- colon-args
  "Returns [provided? type args] for the optional `:- type` at the front of `args`."
  [args]
  (if (= :- (first args))
    [true (second args) (drop 2 args)]
    [false nil args]))

(defmacro atom
  "Like clojure.core/atom, with an optional `:- type` before the initial value. The
  type is kept as ann-form around the value, so it is for the checker only.

  eg. (atom 1) (atom :- Long 1)"
  [& args]
  (let [[provided? t args] (colon-args args)
        [init & more] args]
    `(clojure.core/atom ~(if provided? `(ann-form ~init ~t) init) ~@more)))

(defmacro ref
  "Refs are not supported under Scittle, which has no clojure.core/ref. Throws at
  macroexpansion."
  [& _args]
  (throw (ex-info "ref is not supported under Scittle" {})))

(clojure.core/defn- typed-bindings
  "The clojure.core bindings for `bindings`, a vector of `sym [:- type] init` entries.
  Each init with a type is wrapped in ann-form."
  [bindings]
  (assert (vector? bindings) "loop bindings must be a vector")
  (clojure.core/loop [bs (seq bindings), out []]
    (if (nil? bs)
      out
      (let [[provided? t rst] (colon-args (next bs))
            init (first rst)]
        (recur (next rst)
               (into out [(first bs) (if provided? `(ann-form ~init ~t) init)]))))))

(defmacro loop
  "Like clojure.core/loop, with optional `:- type` annotations on the bindings.

  eg. (loop [a :- Long 1
             b :- (U nil Long) nil]
        ...)"
  [bindings & exprs]
  `(clojure.core/loop ~(typed-bindings bindings) ~@exprs))

(defmacro inst
  "Instantiates a polymorphic `inst-of` with `types`. Returns inst-of: the instantiation
  is for the checker only."
  [inst-of & _types]
  inst-of)

(defmacro inst-ctor
  "Instantiates a call to a constructor `inst-of` with `types`. Returns inst-of."
  [inst-of & _types]
  inst-of)

(defmacro declare-datatypes
  "Declares datatypes. Expands to nil: a datatype is resolved when the checker uses it."
  [& _syms]
  nil)

(defmacro declare-protocols
  "Declares protocols. Expands to nil: a protocol is resolved when the checker uses it."
  [& _syms]
  nil)

(defmacro declare-names
  "Declares names for forward references between defaliases. Expands to nil: a name
  is resolved when the checker uses it."
  [& _syms]
  nil)

(defmacro declare-alias-kind
  "Declares a kind for an alias. Kinds are not supported under Scittle."
  [& _args]
  (throw (ex-info "declare-alias-kind is not supported under Scittle" {})))

(defmacro ann-record
  "Declares the record `nme`, a datatype, and annotates its maker (`->nme` by default,
  or :maker-name) with the field types and an optional map, as clojure.core.typed's
  ann-record does. The record's field types are not recorded for the checker."
  [nme fields & {:keys [maker-name]}]
  (let [maker (with-meta (or maker-name (symbol (str (name nme) "-maker"))) {:no-check true})
        ftypes (map #(nth % 2) (partition 3 fields))]
    `(do (ann-datatype ~nme)
         (ann ~maker [~@ftypes (typed.clojure/Option (typed.clojure/Map typed.clojure/Any typed.clojure/Any))
                      :? :-> ~nme]))))

(clojure.core/defn- protocol-ann-form
  "Rewrites the clojure.core.typed names in the ann-protocol form `form` to typed.clojure,
  the names the checker reads under Scittle, and makes the head typed.scittle/ann-protocol."
  [form]
  (walk/postwalk (fn [x]
                   (if (and (symbol? x) (= "clojure.core.typed" (namespace x)))
                     (symbol "typed.clojure" (name x))
                     x))
                 (cons 'typed.scittle/ann-protocol (rest form))))

(defmacro defprotocol
  "Like clojure.core/defprotocol, with optional type annotations for the methods, as
  typed.clojure's defprotocol. Omitted annotations default to Any. The annotations are
  recorded with ann-protocol."
  [& body]
  (let [{:keys [ann-protocol defprotocol]} (internal/parse-defprotocol* body)]
    `(do ~(protocol-ann-form ann-protocol)
         (clojure.core/defprotocol ~@(rest defprotocol)))))

(defmacro cf
  "Type checks `form` with the Scittle checker, against the optional expected type
  syntax `expected`. Returns the checker's result, as typed.scittle.checker/check-form
  does. Needs typed.scittle.checker loaded."
  ([form]
   `((requiring-resolve 'typed.scittle.checker/check-form) '~form))
  ([form expected]
   `((requiring-resolve 'typed.scittle.checker/check-form) '~form '~expected)))

(defmacro letfn>
  "Like letfn, but each function may be annotated as `name :- type` before its function
  form, as in `(letfn> [f :- type (f [x] body)] ...)`. The annotations are dropped, and
  the functions are expanded to clojure.core/letfn."
  [fnspecs & body]
  (let [specs (clojure.core/loop [xs (seq fnspecs), out []]
                (if (empty? xs)
                  out
                  (if (= :- (second xs))
                    (recur (drop 4 xs) (conj out (nth xs 3)))
                    (recur (drop 2 xs) (conj out (second xs))))))]
    `(letfn ~specs ~@body)))
