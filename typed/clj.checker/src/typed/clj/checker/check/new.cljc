;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.new
  (:require [typed.clj.checker.check.new :as-alias new]
            [clojure.core.typed.ast-utils :as ast-u]
            [clojure.core.typed.current-impl :as impl]
            [clojure.core.typed.errors :as err]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.check.host-interop :as host-interop]
            [typed.clj.checker.check.type-hints :as type-hints]
            [typed.clj.checker.ctor-override-env :as ctor-override]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.funapp :as funapp]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.datatype-env :as dt-env]
            [typed.cljc.checker.inst :as inst]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.runtime.env :as cenv]))

(defn check-new
  [expr expected -new-special {::check/keys [check-expr] :as opts}]
  {:post [(-> % u/expr-type r/TCResult?)
          (vector? (:args %))]}
  ;(prn ":new" (mapv (juxt :op :tag) (cons (:class expr) (:args expr))))
  (impl/assert-clojure opts)
  (let [opts (-> opts
                 (assoc ::vs/current-env (:env expr))
                 (assoc ::vs/current-expr expr))]
    (or (-new-special expr expected opts)
        (let [checker (cenv/checker opts)
              inst-types (::new/inst-ctor-types opts)
              expr (-> expr
                       (update :class check-expr nil opts)
                       (update :args #(let [opts (assoc opts ::new/inst-ctor-types nil)]
                                        (mapv (fn [e] (check-expr e nil opts)) %)))
                       ;delegate eval to check-expr
                       (ana2/run-post-passes opts))
              ;; call when we're convinced there's no way to rewrite this AST node
              ;; in a non-reflective way.
              give-up (fn [expr]
                        (let [clssym (cu/NewExpr->qualsym expr)]
                          (err/tc-delayed-error (str "Unresolved constructor invocation " 
                                                     (type-hints/suggest-type-hints 
                                                       nil 
                                                       nil 
                                                       (map (comp r/ret-t u/expr-type) (:args expr))
                                                       {:constructor-call clssym}
                                                       opts)
                                                     ".\n\nHint: add type hints")
                                                {:form (ast-u/emit-form-fn expr opts)
                                                 :return (assoc expr
                                                                u/expr-type (cu/error-ret expected))}
                                                opts)))
              ;; returns the function type for this constructor, or nil if
              ;; it is reflective.
              ctor-fn (fn [expr]
                        (when (:validated? expr)
                          (let [clssym (cu/NewExpr->qualsym expr)]
                            (or (ctor-override/get-constructor-override checker clssym opts)
                                (and (dt-env/get-datatype checker clssym opts)
                                     (cu/DataType-ctor-type clssym opts))
                                (when-let [ctor (cu/NewExpr->Ctor expr)]
                                  (cu/Constructor->Function ctor opts))))))
              ;; check a non-reflective constructor
              check-validated (fn [expr]
                                (let [ifn (-> (ctor-fn expr)
                                              (cond-> inst-types
                                                (inst/manual-inst inst-types {} opts))
                                              r/ret)
                                      ;_ (prn "Expected constructor" (prs/unparse-type (r/ret-t ifn) opts))
                                      res-type (funapp/check-funapp expr (:args expr) ifn (map u/expr-type (:args expr)) expected {} opts)]
                                  (assoc expr
                                         u/expr-type res-type)))]
          ;; try to rewrite, otherwise error on reflection
          (cond
            (:validated? expr) (check-validated expr)

            (cu/should-rewrite? opts) (let [expr (update expr :args #(mapv host-interop/add-type-hints %))
                                            rexpr (host-interop/try-resolve-reflection expr opts)]
                                        ;; rexpr can only be :new
                                        (case (:op rexpr)
                                          (:new) (if (:validated? rexpr)
                                                   (check-validated rexpr)
                                                   (give-up rexpr))))
            :else (give-up expr))))))
