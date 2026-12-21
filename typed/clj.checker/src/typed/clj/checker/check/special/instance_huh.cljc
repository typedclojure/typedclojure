;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.core/instance?
(ns ^:typed.clojure typed.clj.checker.check.special.instance-huh
  (:require [clojure.core.typed.errors :as err]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/instance?
(defn check-special-instance?
  [{[cls-expr :as args] :args :as expr} expected {::check/keys [check-expr] :as opts}]
  {:pre [(every? (comp #{:unanalyzed} :op) args)]
   :post [((some-fn nil?
                    (comp r/TCResult? u/expr-type))
           %)]}
  (when-not (= 2 (count args))
    (err/int-error (str "Wrong number of arguments to clojure.core/instance?,"
                        " expected 2, given " (count (:args expr)))
                   opts))
  (when-let [cls (when (symbol? (:form cls-expr))
                   (let [cls (ana2/resolve-sym (:form cls-expr)
                                               (:env cls-expr)
                                               opts)]
                     (when (class? cls)
                       cls)))]
    (let [{[cls-expr cexpr] :args :as expr}
          (-> expr
              (update :args #(mapv (fn [e t] (check-expr e t opts))
                                   %
                                   [(r/ret (c/RClass-of #?(:cljr Type :default Class) opts))
                                    nil])))
          inst-of (c/RClass-of-with-unknown-params cls opts)
          expr-tr (u/expr-type cexpr)]
      (assoc expr
             u/expr-type (below/maybe-check-below
                           (r/ret (c/Un [r/-true r/-false] opts)
                                  (fo/-FS (fo/-proposition-at inst-of (r/ret-o expr-tr))
                                          (fo/-not-proposition-at inst-of (r/ret-o expr-tr))))
                           expected
                           opts)))))
