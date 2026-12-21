;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.lang.MultFn
(ns ^:typed.clojure typed.clj.checker.check.special.multi-fn
  (:require [clojure.core.typed.ast-utils :as ast-u]
            [clojure.core.typed.coerce-utils :as coerce]
            [clojure.core.typed.errors :as err]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.mm-env :as mm]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.multi :as multi]
            [typed.cljc.checker.check.multi-utils :as-alias multi-u]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.ns-options :as ns-opts]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.checker.var-env :as var-env]
            [typed.cljc.runtime.env :as cenv])
  (:import (clojure.lang MultiFn)))

; FIXME this needs a line number from somewhere!
;; -host-call-special '[:instance-call clojure.lang.MultiFn/addMethod]
(defn check-instance-call-addMethod
  [expr expected {::vs/keys [check-config]
                  ::check/keys [check-expr] :as opts}]
  {:pre [(every? (every-pred (complement u/expr-type)
                             (comp #{:unanalyzed} :op))
                 (cons (:target expr) (:args expr)))]
   :post [#_(every? :post-done (cons (:target %) (:args %)))]}
  (when-not (= 2 (count (:args expr)))
    (err/int-error "Wrong arguments to clojure.lang.MultiFn/addMethod" opts))
  (let [checker (cenv/checker opts)
        {[dispatch-val-expr _] :args target :target :keys [env] :as expr}
        (cond-> expr
          (-> expr :target :form symbol?) (update :target ana2/run-passes opts))
        _ (when-not (= :var (:op target))
            (err/int-error "Must call addMethod with a literal var" opts))
        var (:var target)
        _ (assert (var? var))
        mmsym (coerce/var->symbol var)
        expr (assoc expr
                    u/expr-type (below/maybe-check-below
                                  (r/ret (c/RClass-of MultiFn opts))
                                  expected
                                  (assoc opts ::vs/current-expr expr)))
        default? (cu/default-defmethod? var (ast-u/emit-form-fn dispatch-val-expr opts))
        unannotated-def (:unannotated-def check-config)]
    (cond
      (and (= :unchecked unannotated-def)
           (not (var-env/lookup-Var-nofail mmsym opts)))
      (-> expr
          (update :args #(mapv (fn [e] (ana2/run-passes e opts)) %)))

      ;skip if warn-on-unannotated-vars is in effect
      (or (and (ns-opts/warn-on-unannotated-vars? checker (cu/expr-ns expr opts))
               (not (var-env/lookup-Var-nofail mmsym opts)))
          (not (var-env/check-var? checker mmsym)))
      (do (u/tc-warning (str "Not checking defmethod " mmsym " with dispatch value: " 
                             (pr-str (ast-u/emit-form-fn dispatch-val-expr opts)))
                        opts)
          (-> expr
              (update :args #(mapv (fn [e] (ana2/run-passes e opts)) %))))
      :else
      (let [{[dispatch-val-expr method-expr] :args :as expr}
            (-> expr
                (update :args #(-> %
                                   (update 0 check-expr nil opts)
                                   (update 1 (fn [e] (-> e (ana2/analyze-outer-root opts) (ana2/run-pre-passes opts)))))))
            _ (assert (= :var (:op target)))
            _ (when-not (= :fn (:op method-expr))
                (err/int-error (str "Method must be a fn") opts))
            dispatch-type (mm/multimethod-dispatch-type mmsym opts)]
        (if-not dispatch-type
          (err/tc-delayed-error (str "Multimethod requires dispatch type: " mmsym
                                     "\n\nHint: defmulti must be checked before its defmethods")
                                {:return (-> expr
                                             (update-in [:args 1] ana2/run-passes opts))}
                                (assoc opts ::vs/current-env env))
          (let [method-expected (var-env/type-of mmsym opts)
                cmethod-expr 
                (let [opts (assoc opts ::multi-u/current-mm (when-not default?
                                                              {:dispatch-fn-type dispatch-type
                                                               :dispatch-val-ret (u/expr-type dispatch-val-expr)}))]
                  (check-expr method-expr (r/ret method-expected) opts))]
            (-> expr
                (assoc-in [:args 1] cmethod-expr))))))))

;; TODO share this logic with a macro rule for `clojure.core/defmulti`
;; -new-special 'clojure.lang.MultiFn
(defn check-new-MultiFn
  [expr expected {::check/keys [check-expr] :as opts}]
  {:post [(-> % u/expr-type r/TCResult?)]}
  (when-not (= 4 (count (:args expr)))
    (err/int-error "Wrong arguments to clojure.lang.MultiFn constructor" opts))
  (when-not expected
    (err/int-error "Expected type needed for defmulti" opts))
  (let [expected-t (r/ret-t expected)
        expected-d (multi/expected-dispatch-type expected-t opts)
        {[nme-expr cdispatch-expr default-expr hierarchy-expr] :args :as expr}
        (-> expr
            (update :class check-expr nil opts)
            ;name
            (update-in [:args 0] check-expr nil opts)
            ;dispatch-expr
            (update-in [:args 1] check-expr nil opts)
            ;default
            (update-in [:args 2] check-expr nil opts)
            ;hierarchy
            (update-in [:args 3] check-expr nil opts))
        _ (when-not (= (:val hierarchy-expr) #'clojure.core/global-hierarchy)
            (err/int-error "Multimethod hierarchy cannot be customised" opts))
        _ (when-not (= (:val default-expr) :default)
            (err/int-error "Non :default default dispatch value NYI" opts))
        mm-name (:val nme-expr)
        _ (when-not (string? mm-name)
            (err/int-error "MultiFn name must be a literal string" opts))
        inferred-dispatch-t (c/fully-resolve-type (r/ret-t (u/expr-type cdispatch-expr)) opts)
        inferred-dispatch-t (if (r/Intersection? inferred-dispatch-t)
                              (first (filter (some-fn r/SymbolicClosure? r/FnIntersection? r/Poly? r/PolyDots?)
                                             (:types inferred-dispatch-t)))
                              inferred-dispatch-t)
        _ (when-not inferred-dispatch-t
            (err/nyi-error (str "defmulti dispatch not a function: " (pr-str (r/ret-t (u/expr-type cdispatch-expr)))) opts))
        _ (when ((some-fn r/Union? r/Intersection?) inferred-dispatch-t)
            (err/nyi-error "defmulti dispatch function inferred as union or intersection" opts))
        ;_ (prn "inferred-dispatch-t" inferred-dispatch-t)
        ;_ (prn "expected-d" expected-d)
        resolved-dispatch-t (cond-> inferred-dispatch-t
                              (r/SymbolicClosure? inferred-dispatch-t) (-> (sub/check-symbolic-closure expected-d opts)
                                                                           u/expr-type
                                                                           r/ret-t))
        ;_ (prn "resolved-dispatch-t" resolved-dispatch-t)
        mm-qual (symbol (str (cu/expr-ns expr opts)) mm-name)
        _ (mm/add-multimethod-dispatch-type mm-qual resolved-dispatch-t opts)]
    (-> expr
        (assoc u/expr-type (below/maybe-check-below
                             (r/ret (c/In [#_(c/RClass-of clojure.lang.MultiFn opts) 
                                           expected-t]
                                          opts))
                             expected
                             opts)))))
