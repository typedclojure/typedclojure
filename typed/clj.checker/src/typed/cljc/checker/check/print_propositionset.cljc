;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; clojure.core.typed/print-propositionset
(ns ^:typed.clojure typed.cljc.checker.check.print-propositionset
  (:require [clojure.core.typed.errors :as err]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.proposition-rep :as fl]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; proposition printing
;; -invoke-special 'clojure.core.typed/print-propositionset
(defn check-print-propositionset 
  [expr expected {::check/keys [check-expr] :as opts}]
  {:post [(-> % u/expr-type r/TCResult?)]}
  (when-not (= 2 (count (:args expr)))
    (err/int-error (str "Wrong arguments to print-propositionset. Expected 2, found " (count (:args expr))) opts))
  (let [{[debug-string form :as args] :args :as expr} (-> expr
                                                          (update-in [:args 0] ana2/run-passes opts))
        _ (when-not (= :const (:op debug-string)) 
            (err/int-error "Must pass print-propositionset a string literal as the first argument." opts))
        cform (check-expr form expected opts)
        cargs (assoc args 1 cform)
        t (u/expr-type cform)]
    ;DO NOT REMOVE
    (println (:val debug-string))
    (flush)
    ;(prn (:fl t))
    (let [opts (prs/with-unparse-ns opts (cu/expr-ns expr opts))] 
      (if (fl/PropositionSet? (:fl t))
        (do ((requiring-resolve 'clojure.pprint/pprint) (prs/unparse-proposition-set (:fl t) opts))
            (flush))
        (prn (:fl t)))
      (prn (prs/unparse-object (:o t) opts)))
    ;DO NOT REMOVE
    (assoc expr
           :args cargs
           u/expr-type t)))
