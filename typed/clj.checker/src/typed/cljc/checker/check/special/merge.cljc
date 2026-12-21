;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.cljc.checker.check.special.merge
  (:require [typed.clj.checker.assoc-utils :as assoc-u]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/merge
(defn check-special-merge
  [{fexpr :fn :keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(or (nil? %)
              (-> % u/expr-type r/TCResult?))]}
  (let [;FIXME possible repeated type checking
        cargs (mapv #(check-expr % nil opts) args)
        targs (mapv u/expr-type cargs)]
    (when-some [merged (apply assoc-u/merge-types opts targs)]
      (-> expr
          (update :fn check-expr nil opts)
          (assoc :args cargs
                 u/expr-type (below/maybe-check-below
                               (r/ret merged)
                               expected
                               opts))))))
