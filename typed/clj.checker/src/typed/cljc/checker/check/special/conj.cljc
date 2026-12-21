;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.cljc.checker.check.special.conj
  (:require [typed.clj.checker.assoc-utils :as assoc-u]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/conj
(defn check-special-conj
  [{fexpr :fn :keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  (let [;FIXME possible repeated type checking
        [ctarget & cconj-args :as cargs] (mapv #(check-expr % nil opts) args)
        ttarget (-> ctarget u/expr-type r/ret-t)
        targs (map u/expr-type cconj-args)]
    (when-let [conjed (apply assoc-u/conj-types opts ttarget targs)]
      (-> expr
          (update :fn check-expr nil opts)
          (assoc :args cargs
                 u/expr-type (below/maybe-check-below
                               (r/ret conjed
                                      (fo/-true-proposition) ; conj never returns nil
                                      obj/-empty)
                               expected
                               opts))))))
