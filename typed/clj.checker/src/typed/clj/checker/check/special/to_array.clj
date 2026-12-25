;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.special.to-array
  (:require [typed.clj.checker.subtype :as sub]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/to-array
(defn check-to-array 
  [{:keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(or (nil? %)
              (and (-> % u/expr-type r/TCResult?)
                   (vector? (:args %))))]}
  (when (= 1 (count args)) 
    (let [[ctarget :as cargs] (mapv #(check-expr % nil opts) args)
          targett (-> ctarget u/expr-type r/ret-t)]
      ;(prn "to-array" targett)
      (cond
        ;; handle seq-to-map-for-destructuring expansion introduced in Clojure 1.11
        (sub/subtype? targett r/-any-kw-args-seq opts)
        (let [res (reduce (fn [t union-t]
                            (if-some [intersection-ts
                                      (seq (keep #(do (assert ((some-fn r/KwArgsSeq? r/CountRange?)
                                                               %)
                                                              (print-str "TODO" (class %)))
                                                      (when (r/KwArgsSeq? %)
                                                        (c/KwArgsSeq->KwArgsArray %)))
                                                 (c/flatten-intersections [union-t])))]
                              (c/Un [t (c/In intersection-ts opts)]
                                    opts)
                              t))
                          (r/Bottom)
                          (c/flatten-unions [targett]))
              _ (assert (not (sub/subtype? res (r/Bottom) opts))
                        targett)]
          (assoc expr
                 :args cargs
                 u/expr-type (below/maybe-check-below
                               (r/ret res)
                               expected
                               opts)))
        ;; any other argument, such as a map destructured by a :keys binding whose type is
        ;; not a seq of keyword args. Without this case the call falls back to checking
        ;; clojure.core/to-array as an unannotated var, which is an error. The result is an
        ;; Object array, as in (Array Object), which is the domain of createAsIfByAssoc.
        :else
        (assoc expr
               :args cargs
               u/expr-type (below/maybe-check-below
                             (r/ret (r/PrimitiveArray-maker Object (c/RClass-of Object opts) (c/RClass-of Object opts)))
                             expected
                             opts))))))
