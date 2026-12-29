;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker
  "A type checker for Scittle forms.

  -check is this namespace's own multimethod. Its default method calls the shared
  typed.cljc.checker.check-impl/-check, so every op the shared checker supports is
  checked by its typed.cljc.checker.check.<op> namespace. Ops that differ under
  Scittle are overridden in this namespace's own dispatch table, and no method of
  check-impl/-check is redefined here.

  Scittle's var op: a var's type is its annotation, parsed in the var's namespace.

  check-form returns {:type T}, the type of the form. With an expected type syntax, the
  form is checked with check-below, and a mismatch adds :error with the message.
  An unsupported form throws, and check-form returns {:error msg}."
  (:require [typed.scittle.runtime :as rt]
            [typed.scittle.analyzer :as an]
            [clojure.core.typed.current-impl :as impl]
            [clojure.core.typed.util-vars :as vs]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check-impl :as check-impl]
            [typed.cljc.checker.lex-env :as lex-env]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.runtime.env :as env]
            [typed.clj.checker.parse-unparse :as prs]))

(defmulti -check
  "Type checks expr at an optional expected TCResult. Dispatches on the operator of expr,
  like check-impl/-check."
  (fn [expr _expected _opts] (::ana2/op expr)))

(defmethod -check :default [expr expected opts]
  (check-impl/-check expr expected opts))

(defmethod -check ::ana2/invoke [{:keys [form] :as expr} _expected _opts]
  (throw (ex-info (str "No type checking for invoke in " (pr-str form)) {:form form})))

(defmethod -check ::ana2/var [expr expected opts]
  (let [v (:var expr)]
    (if-some [syn (rt/annotation v)]
      (let [t (prs/parse-type syn (assoc opts ::prs/parse-type-in-ns (symbol (namespace v))))]
        (assoc expr u/expr-type (below/maybe-check-below (r/ret t) expected opts)))
      (throw (ex-info (str "No annotation for " v) {:var v})))))

(defn default-opts
  "Options for a fresh checker state. The current impl is ClojureScript."
  []
  {impl/current-impl-kw impl/clojurescript
   ::env/checker (env/init-checker)
   ::prs/unparse-type-in-ns 'typed.scittle.checker
   ::vs/lexical-env (lex-env/init-lexical-env)
   ::vs/already-checked (atom #{})
   ::vs/type-errors (atom [])
   ::vs/can-rewrite true
   ::vs/in-check-form true})

(defn unparse
  "The type syntax of the type t."
  [t opts]
  (prs/unparse-type t opts))

(defn- error-message [e]
  (or (ex-message e) (str e)))

(defn check-form
  "Type checks form, optionally against the expected type syntax. See the namespace docstring."
  ([form] (check-form form nil (default-opts)))
  ([form expected] (check-form form expected (default-opts)))
  ([form expected opts]
   (try
     (let [opts (assoc opts ::vs/type-errors (atom []))
           opts (assoc opts ::check/check-expr (check/->check-expr -check opts))
           expected-tr (when (some? expected)
                         (r/ret (prs/parse-type expected (assoc opts ::prs/parse-type-in-ns 'typed.scittle.checker))))
           checked (-check (an/analyze form) expected-tr opts)
           errors @(::vs/type-errors opts)]
       (cond-> {:type (r/ret-t (u/expr-type checked))}
         (seq errors) (assoc :error (:message (first errors)))))
     (catch #?(:clj Exception :cljs :default) e
       {:error (error-message e)}))))
