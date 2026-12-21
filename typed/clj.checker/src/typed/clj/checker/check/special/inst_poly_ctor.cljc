;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.core.typed/inst-poly-ctor
(ns ^:typed.clojure typed.clj.checker.check.special.inst-poly-ctor
  (:require [clojure.core.typed.ast-utils :as ast-u]
            [typed.clj.checker.check.new :as new]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;TODO this should be a special :do op
;manual instantiation for calls to polymorphic constructors
;; -invoke-special 'clojure.core.typed/inst-poly-ctor
(defn check-special-inst-poly-ctor
  [expr expected {::check/keys [check-expr] :as opts}]
  {:pre [(= 2 (count (:args expr)))]
   :post [(-> % u/expr-type r/TCResult?)]}
  (let [{[ctor-expr targs-exprs] :args :as expr} (-> expr
                                                     (update-in [:args 1] ana2/run-passes opts))
        opts (assoc opts ::prs/parse-type-in-ns (cu/expr-ns expr opts))
        targs (mapv #(prs/parse-type % opts) (ast-u/quote-expr-val targs-exprs))
        cexpr (check-expr ctor-expr nil (assoc opts ::new/inst-ctor-types targs))]
    (-> expr 
        (assoc-in [:args 0] cexpr)
        (assoc u/expr-type (u/expr-type cexpr)))))
