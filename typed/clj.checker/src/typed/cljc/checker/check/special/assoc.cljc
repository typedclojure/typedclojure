;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.cljc.checker.check.special.assoc
  (:require [clojure.core.typed.errors :as err]
            [clojure.string :as str]
            [typed.clj.checker.assoc-utils :as assoc-u]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;;-invoke-special 'clojure.core/assoc
(defn check-special-assoc
  [{:keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(-> % u/expr-type r/TCResult?)]}
  (let [[target & keyvals] args
        _ (when-not (<= 3 (count args))
            (err/int-error (str "assoc accepts at least 3 arguments, found "
                                (count args))
                           opts))
        _ (when-not (even? (count keyvals))
            (err/int-error "assoc accepts an even number of keyvals" opts))
        ctarget (check-expr target nil opts)
        targetun (-> ctarget u/expr-type r/ret-t)
        ckeyvals (mapv #(check-expr % nil opts) keyvals)
        keypair-types (partition 2 (mapv u/expr-type ckeyvals))
        cargs (into [ctarget] ckeyvals)]
    (if-let [new-hmaps (assoc-u/assoc-type-pairs targetun keypair-types opts)]
      (-> expr
          (update :fn check-expr nil opts)
          (assoc
            :args cargs
            u/expr-type (below/maybe-check-below
                          (r/ret new-hmaps
                                 (fo/-true-proposition)) ;assoc never returns nil
                          expected
                          opts)))

      ;; to do: improve this error message
      (err/tc-delayed-error (str "A call to assoc failed to type check with target expression of type:\n\t" (prs/unparse-type targetun opts)
                                 "\nand key/value pairs of types: \n\t"
                                 (str/join " " (mapv (comp pr-str #(prs/unparse-type % opts) :t u/expr-type) ckeyvals)))
                            ;; first argument is to blame, gather any blame information from there
                            {:expected (u/expr-type ctarget)
                             :return (-> expr
                                         (update :fn check-expr nil opts)
                                         (assoc
                                           :args cargs
                                           u/expr-type (cu/error-ret expected)))}
                            opts))))
