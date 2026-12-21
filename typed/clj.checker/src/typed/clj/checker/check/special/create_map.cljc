;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.special.create-map
  (:require [clojure.core.typed.errors :as err]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;FIXME should be the same as (apply hash-map ..) in invoke-apply
;;-host-call-special '[:static-call clojure.lang.PersistentHashMap/create]
(defn check-host-call-special-phm-create
  [expr expected {::check/keys [check-expr] :as opts}]
  {:pre [(= :host-call (:op expr))
         (every? (comp #{:unanalyzed} :op) (:args expr))]
   :post [(or (nil? %)
              (and (-> % u/expr-type r/TCResult?)
                   (-> % :target u/expr-type r/TCResult?)))]}
  (when (= 1 (count (:args expr)))
    (let [opts (assoc opts ::vs/current-expr expr)
          {[target] :args :as expr} (-> expr
                                        (update :args #(mapv (fn [t] (check-expr t nil opts)) %)))
          targett (-> target u/expr-type r/ret-t (c/fully-resolve-type opts))]
      (cond
        (and (sub/subtype? targett (c/Un [r/-nil r/-any-kw-args-seq] opts) opts)
             (not (sub/subtype? targett r/-nil opts)))
        (let [res (reduce (fn [t union-t]
                            (if-some [intersection-ts
                                      (seq (keep #(do (assert ((some-fn r/KwArgsSeq? r/Nil? r/CountRange?)
                                                               %)
                                                              (print-str "TODO" (class %)))
                                                      (when (r/KwArgsSeq? %)
                                                        (when (-> % :kw-args-regex :maybe-trailing-nilable-non-empty-map?)
                                                          (err/tc-delayed-error
                                                            (str "Cannot pass KwArgsSeq to clojure.lang.PersistentHashMap/create "
                                                                 "when :maybe-trailing-nilable-non-empty-map? is true.")
                                                            opts))
                                                        (c/KwArgsSeq->HMap % opts)))
                                                 (c/flatten-intersections [union-t])))]
                              (c/Un [t (c/In intersection-ts opts)] opts)
                              t))
                          (r/Bottom)
                          (c/flatten-unions [targett]))
              _ (assert (not (sub/subtype? res (r/Bottom) opts))
                        targett)]
          (-> expr
              (update :target check-expr nil opts)
              (assoc u/expr-type (below/maybe-check-below
                                   (r/ret res)
                                   expected
                                   opts))))
        (r/HeterogeneousSeq? targett)
        (let [res (reduce (fn [t [kt vt]]
                            {:pre [(r/HeterogeneousMap? t)]}
                            (if (r/Bottom? vt)
                              ;preserve bottom
                              (reduced vt)
                              (assoc-in t [:types kt] vt)))
                          (c/-complete-hmap {} opts)
                          (:types targett))]
          (-> expr
              (update :target check-expr nil opts)
              (assoc u/expr-type (below/maybe-check-below
                                   (r/ret res)
                                   expected
                                   opts))))))))

;; -host-call-special '[:static-call clojure.lang.PersistentArrayMap/createAsIfByAssoc]
(defn create-host-call-special-pam-createAsIfByAssoc
  [expr expected {::check/keys [check-expr] :as opts}]
  {:pre [(= :host-call (:op expr))
         (every? (comp #{:unanalyzed} :op) (:args expr))]
   :post [(or (nil? %)
              (and (-> % u/expr-type r/TCResult?)
                   (-> % :target u/expr-type r/TCResult?)))]}
  (when (= 1 (count (:args expr)))
    (let [opts (assoc opts ::vs/current-expr expr)
          {[target] :args :as expr} (-> expr
                                        (update :args #(mapv (fn [t] (check-expr t nil opts)) %)))
          targett (-> target u/expr-type r/ret-t (c/fully-resolve-type opts))]
      (cond
        ;; handle seq-to-map-for-destructuring expansion, which always passes
        ;; the result of to-array
        (r/KwArgsArray? targett)
        (-> expr
            (update :target check-expr nil opts)
            (assoc u/expr-type (below/maybe-check-below
                                 (r/ret (c/KwArgsArray->HMap targett opts)
                                        (fo/-true-proposition))
                                 expected
                                 opts)))))))
