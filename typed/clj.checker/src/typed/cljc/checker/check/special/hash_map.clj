;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.core/hash-map
(ns ^:typed.clojure typed.cljc.checker.check.special.hash-map
  (:require [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;(apply clojure.core/hash-map hmap)
(defn check-invoke-apply-hash-map
  [{[fn-expr & args] :args :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(or (nil? %)
              (and (-> % u/expr-type r/TCResult?)
                   (vector? (:args %))))]}
  (let [cargs (mapv #(check-expr % nil opts) args)
        nargs (count cargs)]
    (cond
      (and (= 1 nargs)
           (r/KwArgsSeq? (u/expr-type (peek cargs))))
      (-> expr
          (update :fn check-expr nil opts)
          ;; FIXME add annotation for hash-map to check fn-expr
          (assoc :args (into [(ana2/run-passes fn-expr opts)] cargs)
                 u/expr-type (below/maybe-check-below
                               (r/ret (c/KwArgsSeq->HMap (-> cargs peek u/expr-type r/ret-t) opts))
                               expected
                               opts)))

      (and (pos? nargs)
           (let [hseq (r/ret-t (u/expr-type (peek cargs)))]
             (when (and (r/HSequential? hseq)
                        (not ((some-fn :rest :drest :repeat) hseq)))
               ;; every key must be a Value
               (let [kvs (into (mapv (comp r/ret-t u/expr-type) (pop cargs))
                               (mapcat vector)
                               (:types hseq))]
                 (and (even? (count kvs))
                      (every? (comp r/Value? first) (partition 2 kvs)))))))
      (-> expr
          (update :fn check-expr nil opts)
          ;; FIXME add annotation for hash-map to check fn-expr
          (assoc :args (into [(ana2/run-passes fn-expr opts)] cargs)
                 u/expr-type (below/maybe-check-below
                               (r/ret (c/-complete-hmap
                                        (apply hash-map (into (mapv (comp r/ret-t u/expr-type) (pop cargs))
                                                              (mapcat vector)
                                                              (:types (r/ret-t (u/expr-type (peek cargs))))))
                                        opts))
                               expected
                               opts))))))
