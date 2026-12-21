;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.prim-invoke
  (:require [typed.clj.analyzer :as jana2]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]))

;; -check ::jana2/prim-invoke
(defn check-prim-invoke
  [expr expected {::check/keys [check-expr] :as opts}]
  (-> expr
      (assoc :op :invoke
             ::ana2/op ::ana2/invoke)
      (check-expr expected opts)
      (assoc :op :prim-invoke
             ::ana2/op ::jana2/prim-invoke)))
