;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.core/concat
(ns ^:typed.clojure typed.cljc.checker.check.special.concat
  (:require [clojure.core.typed.util-vars :as vs]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;(apply clojure.core/concat hmap)
(defn check-invoke-apply-concat
  [{[_concat-fn_ & args] :args :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(or (nil? %)
              (and (-> % u/expr-type r/TCResult?)
                   (vector? (:args %))))]}
  (let [cargs (mapv #(check-expr % nil opts) args) ;FIXME possible repeated check-expr
        tmap (when (= 1 (count cargs))
               (c/fully-resolve-type (r/ret-t (u/expr-type (last cargs))) opts))]
    (let [opts (assoc opts ::vs/current-expr expr)]
      (when (r/HeterogeneousMap? tmap)
        (let [r (c/HMap->KwArgsSeq tmap)]
          (-> expr
              (update :fn check-expr nil opts)
              (assoc u/expr-type (below/maybe-check-below
                                   (r/ret r (fo/-true-proposition))
                                   expected
                                   opts))))))))
