;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.core/=
(ns ^:typed.clojure typed.clj.checker.check.special.equals
  (:require [typed.clj.checker.tc-equiv :as equiv]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/=
(defn check-special-=
  [{:keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(vector? (:args %))
          (-> % u/expr-type r/TCResult?)]}
  (let [cargs (mapv #(check-expr % nil opts) args)]
    (-> expr
        (update :fn check-expr nil opts)
        (assoc :args cargs
               u/expr-type (equiv/tc-equiv := (mapv u/expr-type cargs) expected opts)))))

;; -host-call-special '[:static-call clojure.lang.Util/equiv]
(defn check-host-call-special-equiv
  [expr expected {::check/keys [check-expr] :as opts}]
  {:pre [(= :host-call (:op expr))]
   :post [(vector? (:args %))
          (-> % u/expr-type r/TCResult?)]}
  (let [{:keys [args] :as expr} (-> expr
                                    (update :target check-expr nil opts)
                                    (update :args #(mapv (fn [e] (check-expr e nil opts)) %)))]
    (assoc expr
           u/expr-type (equiv/tc-equiv := (map u/expr-type args) expected opts))))
