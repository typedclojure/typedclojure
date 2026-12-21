;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.def
  (:require [clojure.core.typed.coerce-utils :as coerce]
            [clojure.core.typed.current-impl :as impl]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.check.def :as def]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.var-env :as var-env]
            [typed.cljc.runtime.env :as cenv]))

(defn check-def
  [{:keys [var env] :as expr} expected opts]
  (impl/assert-clojure opts)
  (let [checker (cenv/checker opts)
        prs-ns (cu/expr-ns expr opts)
        mvar (meta var)
        qsym (coerce/var->symbol var)
        opts (-> opts
                 (assoc ::vs/current-env env)
                 (assoc ::prs/parse-type-in-ns prs-ns))]
    ; annotation side effect
    ;; TODO convert to type provider
    (when-let [[_ tsyn] (find mvar :ann)]
      (let [ann-type (prs/parse-type tsyn opts)]
        (var-env/add-var-type checker qsym ann-type opts)))
    (when (:no-check mvar)
      (var-env/add-nocheck-var checker qsym))
    (def/check-def expr expected opts)))
