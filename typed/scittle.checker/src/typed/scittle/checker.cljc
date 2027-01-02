;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker
  "A type checker for Scittle forms. The public API is here; the implementation is in
  typed.scittle.checker.check (checking an analyzed form) and
  typed.scittle.checker.check-form (the checker state and check-form).

  check-form returns {:type T}, the type of the form. With an expected type syntax, the
  form is checked with check-below, and a mismatch adds :error with the message.
  An unsupported form throws, and check-form returns {:error msg}."
  (:require [typed.scittle.checker.check-form :as check-form]))

(defn default-opts
  "Options for a fresh checker state. The current impl is ClojureScript."
  []
  (check-form/default-opts))

(defn unparse
  "The type syntax of the type t."
  [t opts]
  (check-form/unparse t opts))

(defn check-form
  "Type checks form, optionally against the expected type syntax. See the namespace docstring."
  ([form] (check-form/check-form form))
  ([form expected] (check-form/check-form form expected))
  ([form expected opts] (check-form/check-form form expected opts)))
