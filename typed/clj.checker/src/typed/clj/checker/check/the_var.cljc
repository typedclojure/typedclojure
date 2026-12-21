;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.the-var
  (:require [typed.clojure :as t]
            [clojure.core.typed.ast-utils :as ast-u]
            [clojure.core.typed.errors :as err]
            [clojure.core.typed.coerce-utils :as coerce]
            [clojure.core.typed.current-impl :as impl]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.check.var :as var]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.var-env :as var-env]
            [typed.cljc.runtime.env :as cenv]
            [typed.cljc.checker.utils :as u])
  (:import (clojure.lang Var)))

(defn check-the-var
  [{:keys [^Var var env] :as expr} expected opts]
  {:pre [(var? var)]}
  (impl/assert-clojure opts)
  (let [checker (cenv/checker opts)
        id (coerce/var->symbol var)
        macro? (.isMacro var)
        _ (when-not (or macro?
                        (var-env/used-var? checker id))
            (var-env/add-used-var checker id))
        t (var-env/lookup-Var-nofail id opts)
        t (cond
            t t
            macro? r/-any
            ;; :infer-vars are enabled for this namespace, this
            ;; var object is the dynamic type
            (var/should-infer-vars? expr opts) (r/-unchecked id)
            :else (err/tc-delayed-error (str "Unannotated var reference: " id)
                                        {:form (ast-u/emit-form-fn expr opts)
                                         :return (r/TCError-maker)}
                                        opts))]
    (assoc expr
           u/expr-type (below/maybe-check-below
                         (r/ret (c/-name `t/Var t)
                                (fo/-true-proposition))
                         expected
                         (assoc opts ::vs/current-expr expr)))))
