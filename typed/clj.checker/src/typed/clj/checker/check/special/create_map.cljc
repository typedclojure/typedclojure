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
            [typed.cljc.analyzer :as ana2]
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

;; True if arg is an unanalyzed call (clojure.core/to-array x).
(defn- to-array-call? [{:keys [op form env]} opts]
  (and (= :unanalyzed op)
       (seq? form)
       (= 2 (count form))
       (symbol? (first form))
       (= 'clojure.core/to-array
          (-> (first form) (ana2/resolve-sym env opts) (ana2/var->sym opts)))))

(defn- hsequential-kw-args->HMap
  "If t is a fixed-length sequential type whose elements alternate keyword keys and values, as
  in (list :a 1 :b 2), returns the HMap of those keys and values. As in createAsIfByAssoc, a
  repeated key takes its last value. Returns nil for any other type, including odd lengths,
  which createAsIfByAssoc rejects at runtime."
  [t opts]
  (when (and (r/HSequential? t)
             (not (:rest t))
             (not (:drest t))
             (not (:repeat t)))
    (let [pairs (partition 2 (:types t))]
      (when (and (even? (count (:types t)))
                 (every? (fn [[k _]] (c/keyword-value? k)) pairs))
        (c/make-HMap opts {:mandatory (into {} (map vec) pairs)
                           :complete? true})))))

;; The type of (clojure.core/to-array x) when x has type t, as a KwArgsArray, if t is a seq of
;; keyword args (as destructuring produces). A union member that is a KwArgsSeq becomes a
;; KwArgsArray. Returns nil if t is not a seq of keyword args.
(defn- kw-args-seq->KwArgsArray-type
  [t opts]
  (when (sub/subtype? t r/-any-kw-args-seq opts)
    (let [res (reduce (fn [acc union-t]
                        (if-some [intersection-ts
                                  (seq (keep #(do (assert ((some-fn r/KwArgsSeq? r/CountRange?)
                                                           %)
                                                          (print-str "TODO" (class %)))
                                                  (when (r/KwArgsSeq? %)
                                                    (c/KwArgsSeq->KwArgsArray %)))
                                             (c/flatten-intersections [union-t])))]
                          (c/Un [acc (c/In intersection-ts opts)] opts)
                          acc))
                      (r/Bottom)
                      (c/flatten-unions [t]))]
      (when-not (sub/subtype? res (r/Bottom) opts)
        res))))

;; Hardcodes the composition (clojure.lang.PersistentArrayMap/createAsIfByAssoc
;; (clojure.core/to-array x)), which destructuring expands to as of Clojure 1.11 (CLJ-2603). The result is
;; inferred from x, the argument to to-array, rather than from the Object array it returns.
(defn- check-createAsIfByAssoc-of-to-array
  [expr expected {::check/keys [check-expr] :as opts}]
  (when (to-array-call? (first (:args expr)) opts)
    (let [opts (assoc opts ::vs/current-expr expr)
          to-array-node (first (:args expr))
          ;; Analyze the to-array call without checking it, so that its argument is checked in
          ;; its place. The call is kept in the AST, so that evaluating the AST still calls
          ;; to-array.
          {[arg] :args :as call} (ana2/analyze-form (:form to-array-node) (:env to-array-node) opts)
          carg (check-expr arg nil opts)
          inner-t (-> carg u/expr-type r/ret-t (c/fully-resolve-type opts))
          arr-t (kw-args-seq->KwArgsArray-type inner-t opts)
          kw-hmap (hsequential-kw-args->HMap inner-t opts)
          res-t (cond
                  (r/KwArgsArray? arr-t) (c/KwArgsArray->HMap arr-t opts)
                  (some? kw-hmap) kw-hmap
                  :else (c/Un [(c/RClass-of clojure.lang.PersistentArrayMap opts) r/-nil] opts))
          call (-> call
                   (assoc :args [carg])
                   (assoc u/expr-type (r/ret (or arr-t
                                                 (r/PrimitiveArray-maker Object
                                                                         (c/RClass-of Object opts)
                                                                         (c/RClass-of Object opts))))))]
      (-> expr
          (assoc :args [call])
          (update :target check-expr nil opts)
          (assoc u/expr-type (below/maybe-check-below
                               (r/ret res-t (fo/-true-proposition))
                               expected
                               opts))))))

;; -host-call-special '[:static-call clojure.lang.PersistentArrayMap/createAsIfByAssoc]
(defn create-host-call-special-pam-createAsIfByAssoc
  [expr expected {::check/keys [check-expr] :as opts}]
  {:pre [(= :host-call (:op expr))
         (every? (comp #{:unanalyzed} :op) (:args expr))]
   :post [(or (nil? %)
              (and (-> % u/expr-type r/TCResult?)
                   (-> % :target u/expr-type r/TCResult?)))]}
  (when (= 1 (count (:args expr)))
    (or
      (check-createAsIfByAssoc-of-to-array expr expected opts)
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
                                   opts))))))))
