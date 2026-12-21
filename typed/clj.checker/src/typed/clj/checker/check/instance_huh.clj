;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.instance-huh
  (:require [clojure.core.typed.current-impl :as impl]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

(defn check-instance?
  [{cls :class the-expr :target :as expr} expected {::check/keys [check-expr] :as opts}]
  ;(assert nil ":instance? node not used")
  (impl/assert-clojure opts)
  (let [inst-of (c/RClass-of-with-unknown-params cls opts)
        cexpr (check-expr the-expr nil opts)
        expr-tr (u/expr-type cexpr)]
    (assoc expr
           :target cexpr
           u/expr-type (below/maybe-check-below
                         (r/ret (c/Un [r/-true r/-false] opts)
                                (fo/-FS (fo/-proposition-at inst-of (r/ret-o expr-tr))
                                        (fo/-not-proposition-at inst-of (r/ret-o expr-tr))))
                         expected
                         opts))))
