;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.cljc.checker.check.throw
  (:require [clojure.core.typed.current-impl :as impl]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.proposition-rep :as fl]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.utils :as u]))

(defn check-throw
  [{:keys [exception] :as expr} expected {::check/keys [check-expr] :as opts}]
  (let [exception-expected (impl/impl-case opts
                             :clojure (r/ret (c/RClass-of #?(:cljr Exception :default 'java.lang.Throwable) opts))
                             :cljs nil)
        cexception (check-expr exception exception-expected opts)
        ret (below/maybe-check-below
              (r/ret (r/Bottom)
                     ;never returns normally
                     (fo/-unreachable-proposition)
                     ;;FIXME need an unreachable object
                     obj/-empty)
              expected
              opts)]
    (assoc expr
           :exception cexception
           u/expr-type ret)))
