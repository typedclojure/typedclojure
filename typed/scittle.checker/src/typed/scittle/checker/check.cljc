;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker.check
  "Checks an analyzed Scittle form. -check is this namespace's own multimethod. Its
  default method calls the shared typed.cljc.checker.check-impl/-check, so every op the
  shared checker supports is checked by its typed.cljc.checker.check.<op> namespace.
  Ops that differ under Scittle are overridden in this namespace's own dispatch table,
  and no method of check-impl/-check is redefined here.

  Scittle's var op: a var's type is its annotation, parsed in the var's namespace."
  (:require [typed.scittle.runtime :as rt]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check-impl :as check-impl]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.analyzer :as ana2]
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
