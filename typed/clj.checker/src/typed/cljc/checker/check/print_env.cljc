;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.cljc.checker.check.print-env
  (:require [clojure.core.typed.errors :as err]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.lex-env :as lex]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.tvar-bnds :as tvar-bnds]
            [typed.cljc.checker.tvar-env :as tvar-env]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

(defn print-env*
  ([opts] (print-env* (lex/lexical-env opts) opts))
  ([e {tvar-scope ::tvar-env/current-tvars
       tvar-bounds ::tvar-bnds/current-tvar-bnds 
       :as opts}]
   {:pre [(lex/PropEnv? e)]}
   ;; DO NOT REMOVE
   (let [scoped-names (keys tvar-scope)
         actual-names (map :name (vals tvar-scope))
         _ (every? symbol? actual-names)
         actual-bnds (map #(get tvar-bounds %) actual-names)]
     (prn {:env (into {} (for [[k v] (:l e)]
                           [k (prs/unparse-type v opts)]))
           :props (map #(prs/unparse-proposition % opts) (:props e))
           :aliases (:aliases e)
           ;:frees (map (t/fn
           ;              [nme :- t/Sym, bnd :- (U nil Bounds)]
           ;              {:pre [(symbol? nme)
           ;                     ((some-fn nil? r/Bounds?) bnd)]}
           ;              (if bnd
           ;                (prs/unparse-poly-bounds-entry nme bnd)
           ;                [nme 'NO-BOUNDS]))
           ;            scoped-names
           ;            actual-bnds)
           ;:tvar-scope tvar-scope
           ;:tvar-bnds tvar-bounds
           }))))

;; -invoke-special 'clojure.core.typed/print-env
(defn check-print-env
  [expr expected opts]
  {:post [(-> % u/expr-type r/TCResult?)]}
  (when-not (= 1 (count (:args expr)))
    (err/int-error (str "Wrong arguments to print-env, Expected 1, found " (count (:args expr))) opts))
  (let [{[debug-string :as args] :args :as expr} (-> expr
                                                     (update-in [:args 0] ana2/run-passes opts))]
    (when-not (= :const (:op debug-string))
      (err/int-error "Must pass print-env a string literal" opts))
    ;DO NOT REMOVE
    (println (:val debug-string))
    (flush)
    (print-env* (prs/with-unparse-ns opts (cu/expr-ns expr opts)))
    ;DO NOT REMOVE
    (assoc expr
           u/expr-type (below/maybe-check-below
                         (r/ret r/-nil (fo/-false-proposition) obj/-empty)
                         expected
                         opts))))
