;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.core.typed/into-array>
(ns ^:typed.clojure typed.clj.checker.check.special.into-array-gt
  (:require [typed.clojure :as t]
            [clojure.core.typed.ast-utils :as ast-u]
            [clojure.core.typed.errors :as err]
            [typed.clj.checker.array-ops :as arr-ops]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; (into-array> javat cljt coll)
;; (into-array> cljt coll)
;; -invoke-special 'clojure.core.typed/into-array>*
(defn check-invoke-into-array>*
  [{:keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(and (r/TCResult? (u/expr-type %))
               (vector? (:args %)))]}
  (when-not (<= 2 (count args) 4)
    (err/int-error "Wrong number of args to into-array>*" opts))
  (let [has-java-syn? (<= 3 (count args) 4)
        [javat-syn cljt-syn coll-expr]
        (cond 
          (= 3 (count args)) args
          (= 4 (count args)) (next args) ;handle temporary hacky case
          :else (cons nil args))
        opts (assoc opts ::prs/parse-type-in-ns (cu/expr-ns expr opts))
        javat-syn (some-> javat-syn (ana2/run-passes opts))
        cljt-syn (some-> cljt-syn (ana2/run-passes opts))
        javat (let [syn (or (when has-java-syn? (ast-u/quote-expr-val javat-syn))  ; generalise javat-syn if provided, otherwise cljt-syn
                            (ast-u/quote-expr-val cljt-syn))
                    c (-> (prs/parse-type syn opts)
                          (arr-ops/Type->array-member-Class opts))]
                (assert (class? c))
                c)
        cljt (prs/parse-type (ast-u/quote-expr-val cljt-syn) opts)
        ccoll (check-expr coll-expr (r/ret (c/Un [r/-nil (c/-name `t/Seqable cljt)]
                                                 opts))
                          opts)]
    (-> expr
        ; into-array>* is internal, don't check it
        #_(update :fn check-expr nil opts)
        ; the coll is always last
        (assoc :args (-> args pop (conj ccoll))
               u/expr-type (below/maybe-check-below
                             (r/ret (r/PrimitiveArray-maker javat cljt cljt))
                             expected
                             opts)))))
