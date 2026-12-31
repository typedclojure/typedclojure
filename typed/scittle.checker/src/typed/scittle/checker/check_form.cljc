;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker.check-form
  "Entry points for type checking a Scittle form: the checker state, unparsing,
  and check-form. The checking itself is in typed.scittle.checker.check.

  check-form returns {:type T}, the type of the form. With an expected type syntax, the
  form is checked with check-below, and a mismatch adds :error with the message.
  An unsupported form throws, and check-form returns {:error msg}."
  (:require [typed.scittle.checker.base-env :as base-env]
            [typed.scittle.checker.check :as chk]
            [clojure.core.typed.current-impl :as impl]
            [clojure.core.typed.util-vars :as vs]
            [typed.cljc.checker.lex-env :as lex-env]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.runtime.env :as env]
            [typed.clj.checker.parse-unparse :as prs]))

(defn default-opts
  "Options for a fresh checker state, with the aliases registered under Scittle. The
  current impl is ClojureScript."
  []
  (let [opts {impl/current-impl-kw impl/clojurescript
              ::env/checker (env/init-checker)
              ::prs/unparse-type-in-ns 'typed.scittle.checker
              ::vs/lexical-env (lex-env/init-lexical-env)
              ::vs/already-checked (atom #{})
              ::vs/type-errors (atom [])
              ::vs/can-rewrite true
              ::vs/in-check-form true}]
    (base-env/populate! opts)))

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
           expected-tr (when (some? expected)
                         ; the expected type is parsed in the namespace of opts, as
                         ; typed.clojure parses it in *ns*; default to the checker's own ns
                         (r/ret (prs/parse-type expected (assoc opts ::prs/parse-type-in-ns
                                                                (get opts ::prs/parse-type-in-ns 'typed.scittle.checker)))))
           checked (chk/check-top-level form expected-tr opts)
           errors @(::vs/type-errors opts)]
       (cond-> {:type (r/ret-t (u/expr-type checked))}
         (seq errors) (assoc :error (:message (first errors)))))
     (catch #?(:clj Exception :cljs :default) e
       {:error (error-message e)}))))
