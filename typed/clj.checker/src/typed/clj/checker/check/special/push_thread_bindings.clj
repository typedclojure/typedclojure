;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.special.push-thread-bindings
  (:require [clojure.core.typed.coerce-utils :as coerce]
            [clojure.core.typed.errors :as err]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.checker.var-env :as var-env]))

;FIXME use `check-normal-def`
;FIXME record checked-var-def info
;; -invoke-special 'clojure.core/push-thread-bindings
(defn check-special-push-thread-bindings
  [{[bindings-expr :as args] :args :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [((every-pred vector? #(= 1 (count %))) (:args %))
          (-> % u/expr-type r/TCResult?)]}
  (when-not (= 1 (count args))
    (err/int-error (str "push-thread-bindings expected one argument, given " (count args)) opts))
  (let [bindings-expr (-> bindings-expr (ana2/analyze-outer-root opts) (ana2/run-pre-passes opts))
        bindings-expr (cond-> bindings-expr 
                        (= :invoke (-> bindings-expr :op))
                        (update :fn ana2/run-passes opts))
        ; only support (push-thread-bindings (hash-map ~@[var bnd ...]))
        ; like `binding`s expansion
        _ (when-not (and (= :invoke (-> bindings-expr :op))
                         (= #'hash-map (-> bindings-expr :fn :var))
                         (even? (count (-> bindings-expr :args))))
            (err/nyi-error (str "Can only check push-thread-bindings with a well-formed call to hash-map as first argument"
                                " (like bindings expansion)")
                           opts))
        new-bindings-exprs (partition 2 (-> bindings-expr :args))
        cargs
        [(assoc bindings-expr
                :args
                (into []
                      (mapcat (fn [[var-expr bnd-expr]]
                                (let [{:keys [op var] :as var-expr} (-> var-expr (ana2/analyze-outer-root opts) (ana2/run-pre-passes opts))]
                                  (when-not (= :the-var op)
                                    (err/int-error (str "push-thread-bindings must have var literals for keys") opts))
                                  (let [expected (var-env/type-of (coerce/var->symbol var) opts)
                                        cvar-expr (check-expr var-expr nil opts)
                                        cexpr (check-expr bnd-expr (r/ret expected) opts)
                                        actual (-> cexpr u/expr-type r/ret-t)]
                                    (when-not (sub/subtype? actual expected opts)
                                      (err/tc-delayed-error (str "Expected binding for "
                                                                 (coerce/var->symbol var)
                                                                 " to be: " (prs/unparse-type expected opts)
                                                                 ", Actual: " (prs/unparse-type actual opts))
                                                            opts))
                                    [cvar-expr cexpr]))))
                      new-bindings-exprs))]]
    (-> expr
        ; push-thread-bindings is unannotated
        #_(update :fn check-expr nil opts)
        (assoc :args cargs
               u/expr-type (below/maybe-check-below
                             (r/ret r/-nil)
                             expected
                             opts)))))
