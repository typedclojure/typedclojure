;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.cljc.checker.check.special.extend
  (:require [clojure.core.typed.coerce-utils :as coerce]
            [clojure.core.typed.current-impl :as impl]
            [clojure.core.typed.errors :as err]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.recur-utils :as recur-u]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.protocol-env :as ptl-env]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.runtime.env :as cenv]))

;; -invoke-special 'clojure.core/extend
(defn check-special-extend
  [expr expected {::check/keys [check-expr] :as opts}]
  {:post [(and (r/TCResult? (u/expr-type %))
               (vector? (:args %)))]}
  (when-not ((every-pred odd? pos?) (count (:args expr)))
    (err/int-error (str "Wrong number of arguments to extend, expected at least one with an even "
                        "number of variable arguments, given " (count (:args expr)))
                   opts))
  (let [checker (cenv/checker opts)
        {[catype & protos :as args] :args :as expr}
        (-> expr
            ;atype
            (update-in [:args 0] check-expr nil opts))
        expr (-> expr
                 ; don't check extend
                 ;(update :fn check-expr nil opts)
                 (assoc u/expr-type (below/maybe-check-below
                                      (r/ret r/-nil (fo/-false-proposition))
                                      expected
                                      opts)))
        ; this is a Value type containing a java.lang.Class instance representing
        ; the type extending the protocol, or (Value nil) if extending to nil
        target-literal-class (r/ret-t (u/expr-type catype))]
    (cond
      (not (and (r/Value? target-literal-class)
                ((some-fn class? nil?) (:val target-literal-class))))
      (err/tc-delayed-error
        (str "Must provide a Class or nil as first argument to extend, "
             "got " (pr-str (prs/unparse-type target-literal-class opts)))
        {:return expr}
        opts)

      (and expected (not (sub/subtype? r/-any (r/ret-t expected) opts)))
      (do (cu/expected-error r/-any expected opts)
          expr)
      :else
      (let [; this is the actual core.typed type of the thing extending the protocol
            target-type (let [v (:val target-literal-class)]
                          (if (nil? v)
                            r/-nil
                            (c/RClass-of-with-unknown-params v opts)))
            ; build expected types for each method map
            extends (for [[prcl-expr mmap-expr] (partition 2 protos)]
                      (let [prcl-expr (-> prcl-expr (ana2/analyze-outer-root opts) (ana2/run-pre-passes opts))
                            protocol (do (when-not (= :var (:op prcl-expr))
                                           (err/int-error "Must reference protocol directly with var in extend" opts))
                                         (ptl-env/resolve-protocol checker (coerce/var->symbol (:var prcl-expr)) opts))
                            _ (when-not (r/Protocol? protocol)
                                (err/int-error (str "Expecting Protocol type, found " protocol) opts))
                            expected-mmap (c/make-HMap opts
                                                       ;get all combinations
                                                       {:optional
                                                        (into {}
                                                              (map
                                                                (fn [[msym mtype]]
                                                                  [(r/-val (keyword (name msym))) 
                                                                   (cu/extend-method-expected target-type mtype opts)]))
                                                              (:methods protocol))})]
                        {:expected-hmap expected-mmap
                         :prcl-expr prcl-expr
                         :mmap-expr mmap-expr}))
            cargs (into [catype]
                        (mapcat
                          (fn [{:keys [mmap-expr expected-hmap prcl-expr]}]
                            (let [cprcl-expr (check-expr prcl-expr nil opts)
                                  cmmap-expr (check-expr mmap-expr (r/ret expected-hmap) opts)]
                              [cprcl-expr cmmap-expr])))
                        extends)
            _ (assert (= (count cargs)
                         (count args)))]
        (assoc expr
               :args cargs)))))
