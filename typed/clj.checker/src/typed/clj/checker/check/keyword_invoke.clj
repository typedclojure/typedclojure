;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.keyword-invoke
  (:require [clojure.core.typed.current-impl :as impl]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.invoke-kw :as invoke-kw]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;;TODO when cu/should-rewrite?, add type hints for ILookupThunk
;; -check ::ana2/keyword-invoke
(defn check-keyword-invoke 
  [{kw :keyword :keys [target] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:pre [(and (= :const (:op kw))
              (keyword? (:val kw)))]
   :post [(r/TCResult? (u/expr-type %))]}
  (impl/assert-clojure opts)
  (let [ckw (check-expr kw nil opts)
        ctarget (check-expr target nil opts)]
    (assoc expr
           :keyword ckw
           :target ctarget
           u/expr-type (invoke-kw/invoke-keyword
                         expr
                         (u/expr-type ckw)
                         (u/expr-type ctarget)
                         nil
                         expected
                         opts))))
