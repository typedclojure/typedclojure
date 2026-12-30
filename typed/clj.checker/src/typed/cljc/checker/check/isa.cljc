;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc typed.cljc.checker.check.isa
  (:require [clojure.core.typed.contract-utils :as con]
            [typed.clj.checker.tc-equiv :as equiv]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.path-rep :as path]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.proposition-rep :as fl]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u])
  (:import (typed.cljc.checker.type_rep TCResult)))

;(t/ann tc-isa? [TCResult TCResult Any -> TCResult])
#?(:scittle (defn- class? [_] (throw (ex-info "class? is not supported under Scittle" {}))))
(defn tc-isa?
  "Type check a call to isa?. Assumes global hierarchy.
  Also supports the case where both elements are vectors, but not recursively.
  Ensures result is below expected."
  [child-ret parent-ret expected opts]
  {:pre [(r/TCResult? child-ret)
         (r/TCResult? parent-ret)
         ((some-fn r/TCResult? nil?) parent-ret)]
   :post [(r/TCResult? %)]}
  (letfn [;fs :- [TCResult TCResult -> '{:then IProposition :else IProposition}]
             (fs [child1 parent1]
                 {:pre [(r/TCResult? child1)
                        (r/TCResult? parent1)]
                  :post [((con/hmap-c? :then fl/Proposition? :else fl/Proposition?) %)]}
                 (let [obj (r/ret-o child1)
                       ty (c/fully-resolve-type (r/ret-t parent1) opts)]
                   (cond
                     ;; - if child1's object is terminated with a ClassPE and we have a class singleton
                     ;;   on the right, then we strip off the last path element and claim that object is
                     ;;   and instance of that class.
                     ;;TODO `last` has complexity linear in length of path, use better data structure
                     (and (obj/Path? obj)
                          (path/ClassPE? (obj/last-path-elem obj))
                          (r/Value? ty)
                          (class? (:val ty)))
                     (let [obj (obj/without-final-elem obj)
                           ty (c/RClass-of (:val ty) opts)]
                       {:then (fo/-proposition-at ty obj)
                        :else (fo/-not-proposition-at ty obj)})

                     ;; - if we have a singleton type that is not a Class, then we're in equality mode
                     ;;   so the filters just claim the child1 is of type parent1.
                     (and (r/Value? ty)
                          (not (class? (:val ty)))
                          (equiv/equivable ty opts))
                     {:then (fo/-proposition-at (equiv/equivable ty opts) obj)
                      :else (fo/-not-proposition-at (equiv/equivable ty opts) obj)}

                     ;; - otherwise, give up
                     :else
                     {:then fl/-top
                      :else fl/-top})))]
    (let [child-t (r/ret-t child-ret)
          parent-t (r/ret-t parent-ret)
          fs (cond
               ; interesting case with (isa? [...] [...])
               ; use each pairing between child and parent
               (and (r/HeterogeneousVector? child-t)
                    (r/HeterogeneousVector? parent-t)
                    (== (count (:types child-t))
                        (count (:types parent-t))))
               (let [individual-fs (map fs (cu/hvec->rets child-t) (cu/hvec->rets parent-t))]
                 (fo/-FS (fo/-and (map :then individual-fs) opts)
                         (fo/-or (map :else individual-fs) opts)))
               ; simple (isa? child parent) 
               :else (let [{:keys [then else]} (fs child-ret parent-ret)]
                       (fo/-FS then else)))]
      (below/maybe-check-below
        (r/ret (c/Un [r/-true r/-false] opts) fs obj/-empty)
        expected
        opts))))

;; -invoke-special 'clojure.core/isa?
(defn check-isa?
  [{:keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  (when (= 2 (count args))
    (let [[cchild-expr cparent-expr :as cargs] (mapv #(check-expr % nil opts) args)]
      (-> expr
          (update :fn check-expr nil opts)
          (assoc :args cargs
                 u/expr-type (tc-isa? (u/expr-type cchild-expr)
                                      (u/expr-type cparent-expr)
                                      expected
                                      opts))))))
