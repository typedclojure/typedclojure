;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.special.seq-huh
  (:require [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/seq?
; ignore some keyword argument related intersections
(defn check-special-seq?
  [{:keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(or (nil? %)
              (and (r/TCResult? (u/expr-type %))
                   (vector? (:args %))))]}
  (when (= 1 (count args))
    (let [{[ctarget] :args :as cexpr}
          (-> expr
              (update :fn check-expr nil opts)
              (update :args #(mapv (fn [t] (check-expr t nil opts)) %)))
          targett (-> ctarget u/expr-type r/ret-t (c/fully-resolve-type opts))]
      (cond 
        ; records never extend ISeq
        ;; TODO move this to subtyping
        (r/Record? targett)
        (assoc cexpr
               u/expr-type (below/maybe-check-below
                             (r/ret r/-false (fo/-false-proposition))
                             expected
                             opts))))))
