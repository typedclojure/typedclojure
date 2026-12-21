;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.special.seq
  (:require [typed.cljc.checker.check.invoke :as invoke]
            [typed.cljc.checker.check.nthnext :as nthnext]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; -invoke-special 'clojure.core/seq
(defn check-seq 
  [{fexpr :fn :keys [args] :as expr} expected opts]
  {:post [(-> % u/expr-type r/TCResult?)
          (vector? (:args %))]}
  (or (nthnext/check-seq expr expected opts)
      (invoke/normal-invoke expr fexpr args expected {} opts)))
