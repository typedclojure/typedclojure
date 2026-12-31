;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker.check
  "Checks an analyzed Scittle form, with the same public vars as typed.clj.checker.check:

  - check-expr: type checks an analyzed expression at an optional expected TCResult.
  - check-top-level: type checks a top-level form, analyzing it first.
  - -check: this namespace's own multimethod, which check-expr calls. Its default method
    calls the shared typed.cljc.checker.check-impl/-check, so every op the shared checker
    supports is checked by its typed.cljc.checker.check.<op> namespace. Ops that differ
    under Scittle are overridden in this namespace's own dispatch table, and no method of
    check-impl/-check is redefined here.

  Scittle's var op: a var's type is its annotation, parsed in the var's namespace."
  (:require [typed.scittle.runtime :as rt]
            [typed.scittle.analyzer :as an]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check-impl :as check-impl]
            [typed.cljc.checker.check.invoke :as invoke]
            [typed.cljc.checker.check.do :as chk-do]
            [clojure.core.typed.errors :as err]
            [typed.cljc.checker.lex-env :as lex-env]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.analyzer :as ana2]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.parse-unparse :as prs]))

(defmulti -check
  "Type checks expr at an optional expected TCResult. Dispatches on the operator of expr,
  like check-impl/-check."
  (fn [expr _expected _opts] (::ana2/op expr)))

(defmethod -check :default [expr expected opts]
  (check-impl/-check expr expected opts))

(defmulti -invoke-special
  "Checks a special invoke, like typed.clj.checker.check/-invoke-special. Returns nil when
  the invoke is not special, and so falls through to the default invoke checking.
  Scittle has no special invokes yet, so only the default method exists."
  (fn [{{:keys [form env] :as fexpr} :fn :as expr} expected opts]
    {:pre [(= :invoke (:op expr))
           (= :unanalyzed (:op fexpr))]
     :post [((some-fn nil? symbol?) %)]}
    (-> form
        (ana2/resolve-sym env opts)
        (ana2/var->sym opts))))

(defmethod -invoke-special :default [expr expected opts])

;; ::chk-do/-do-special: internal special forms are not supported under Scittle
(defn -do-special [expr expected opts]
  (when (chk-do/internal-form? expr)
    (err/nyi-error "internal special forms are not supported under Scittle" opts)))

(defmethod -check ::ana2/var [expr expected opts]
  (let [v (:var expr)]
    (if-some [syn (rt/annotation v)]
      (let [t (prs/parse-type syn (assoc opts ::prs/parse-type-in-ns (symbol (namespace v))))]
        (assoc expr u/expr-type (below/maybe-check-below (r/ret t) expected opts)))
      (throw (ex-info (str "No annotation for " v) {:var v})))))

(defn check-expr
  "Type checks expr at optional expected type. expr must not have a u/expr-type entry.

  The returned expr has a u/expr-type entry giving the TCResult of the whole expression."
  [expr expected opts]
  {:pre [(map? expr)
         ((some-fn nil? r/TCResult?) expected)]
   :post [(r/TCResult? (u/expr-type %))]}
  (assert (not (u/expr-type expr))
          "Expression already has type information when passed to check-expr")
  (-check expr expected opts))

(defn check-top-level
  "Type checks a top-level form at an expected TCResult, returning its analyzed expression
  with a u/expr-type entry giving its TCResult."
  [form expected opts]
  (let [opts (-> opts
                 (assoc ::check/check-expr check-expr)
                 (assoc ::invoke/-invoke-special -invoke-special)
                 (assoc ::check-impl/check-def
                        (fn [_expr _expected opts]
                          (err/nyi-error "def is not checked under Scittle: Scittle analysis rejects def" opts)))
                 (assoc ::chk-do/-do-special -do-special)
                 (assoc ::vs/lexical-env (lex-env/init-lexical-env)))]
    (check-expr (an/analyze form) expected opts)))
