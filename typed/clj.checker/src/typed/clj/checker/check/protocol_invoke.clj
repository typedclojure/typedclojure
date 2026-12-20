;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.protocol-invoke
  (:require [clojure.core.typed.current-impl :as impl]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.funapp :as funapp]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

(defn check-protocol-invoke
  [{:keys [protocol-fn target args] :as expr} expected {::check/keys [check-expr] :as opts}]
  (impl/assert-clojure opts)
  (let [cprotocol-fn (check-expr protocol-fn nil opts)
        ctarget (check-expr target nil opts)
        cargs (mapv #(check-expr % nil opts) args)
        ftype (u/expr-type cprotocol-fn)
        argtys (map u/expr-type (cons ctarget cargs))
        actual (funapp/check-funapp cprotocol-fn (cons ctarget cargs) ftype argtys expected {} opts)]
    (assoc expr
           :target ctarget
           :protocol-fn cprotocol-fn
           :args cargs
           u/expr-type actual)))
