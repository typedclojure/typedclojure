;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.special.cast
  (:require [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/cast
; only handle special case that the first argument is literal class
(defn check-special-cast
  [{:keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(or (nil? %)
              (and (r/TCResult? (u/expr-type %))
                   (vector? (:args %))))]}
  (when (= 2 (count args))
    (let [cargs (mapv #(check-expr % nil opts) args)
          ct (-> (first cargs) u/expr-type r/ret-t (c/fully-resolve-type opts))]
      (when (and (r/Value? ct) (class? (:val ct)))
        (let [v-t (-> (check-expr (second args) nil opts) u/expr-type r/ret-t)
              t (c/In [v-t (c/Un [r/-nil (c/RClass-of-with-unknown-params (:val ct) opts)]
                                 opts)]
                      opts)]
          (-> expr
              (update :fn check-expr nil opts)
              (assoc :args cargs
                     u/expr-type (below/maybe-check-below
                                   (r/ret t)
                                   expected
                                   opts))))))))
