;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.var
  (:require [clojure.core.typed.coerce-utils :as coerce]
            [clojure.core.typed.current-impl :as impl]
            [clojure.core.typed.errors :as err]
            [clojure.core.typed.util-vars :as vs]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.checker.var-env :as var-env]
            [typed.cljc.runtime.env :as cenv]))

(defn should-infer-vars? [expr opts]
  (-> (cu/expr-ns expr opts)
      find-ns
      meta
      :core.typed
      :experimental
      (contains? :infer-vars)))

;; -check ::ana2/var
(defn check-var 
  [{:keys [var] :as expr} expected {::vs/keys [check-config] :as opts}]
  {:pre [(var? var)]}
  (let [opts (assoc opts ::vs/current-expr expr)
        checker (cenv/checker opts)
        id (coerce/var->symbol var)
        _ (when-not (var-env/used-var? checker id)
            (var-env/add-used-var checker id))
        vsym id
        ut (var-env/get-untyped-var checker (cu/expr-ns expr opts) vsym opts)
        t (var-env/lookup-Var-nofail vsym opts)]
    ;(prn " annotation" t)
    ;(prn " untyped annotation" ut)
    (cond
      ;; we have an untyped annotation
      ut
      (if (cu/should-rewrite? opts)
        (assoc (cu/add-cast expr ut
                            {:positive (str "Annotation for " vsym)
                             :negative (str (cu/expr-ns expr opts))}
                            opts)
               u/expr-type (below/maybe-check-below
                             (r/ret ut)
                             expected
                             opts))
        (err/tc-delayed-error
          (str "Untyped var " id " found, but unable to rewrite to add contract")
          {:return (assoc expr
                          u/expr-type (cu/error-ret expected))}
          opts))

      ;; we have a typed annotation
      t
      (assoc expr
             u/expr-type (below/maybe-check-below
                           (r/ret t)
                           expected
                           opts))

      ;; :infer-vars are enabled for this namespace, this
      ;; var dereference is the dynamic type
      (or (should-infer-vars? expr opts)
          (impl/impl-case opts
            :clojure (= :unchecked (:unannotated-var check-config))
            :cljs nil))
      (do
        (println (str "Inferring " vsym " dereference as Unchecked"))
        (assoc expr
               u/expr-type (below/maybe-check-below
                             (r/ret (r/-unchecked vsym))
                             expected
                             opts)))
      (impl/impl-case opts
        :clojure (= :any (:unannotated-var check-config))
        :cljs nil)
      (do
        (println (str "Inferring " vsym " dereference as Any"))
        (assoc expr
               u/expr-type (below/maybe-check-below
                             (r/ret r/-any)
                             expected
                             opts)))


      :else
      (err/tc-delayed-error
        (str "Unannotated var " id)
        {:return (assoc expr
                        u/expr-type (cu/error-ret expected))}
        opts))))
