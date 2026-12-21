;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.cljc.checker.check.cli
  (:require [clojure.core.typed.ast-utils :as ast-u]
            [clojure.core.typed.util-vars :as vs]
            [clojure.string :as str]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.constant-type :as const]
            [typed.cljc.checker.cs-gen :as cgen]
            [typed.cljc.checker.free-ops :as free-ops]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.clojure :as t])
  (:import (clojure.lang IPersistentMap)))

(defn parse-fn-return-type [parse-fn-type opts]
  (let [subst-in (prs/parse-type '[String -> a]
                                 (-> opts
                                     (free-ops/with-free-symbols #{'a})))] 
    (-> (cgen/cs-gen #{} {'a r/no-bounds} {} parse-fn-type subst-in) 
        (cgen/subst-gen #{} subst-in {} opts)
        (get-in ['a :type]))))

(defn vector-args [expr opts]
  (case (:op expr)
    :constant (when (vector? (:val expr))
                (map (fn [f] [f nil]) (:val expr)))
    :vector (doall
              (map (fn [arg-expr]
                     [(ast-u/emit-form-fn arg-expr opts) arg-expr])
                   (:args expr)))
    nil))

; some code taken from tools.cli
; (All [x]
;   [CliSpec -> (U nil '[Value Type])])
(defn parse-cli-spec [spec-expr {::check/keys [check-expr] :as opts}]
  (letfn [(opt? [x]
            (str/starts-with? x "-"))
          (name-for [k]
            (str/replace k #"^--no-|^--\[no-\]|^--|^-" "")) 
          (flag? [x]
            (str/starts-with? x "--[no-]"))]

  (let [; (U nil (Seqable '[Form (U nil Expr)]))
        raw-spec (vector-args spec-expr opts)]
    (cond
      (not raw-spec) (do
                       ;(prn "cli: not vector " spec-expr)
                       nil)
      :else
      (let [; each seq and map entry is a pair of [form expr]
            [switches raw-spec] (split-with (fn [[frm _]] (and (string? frm) (opt? frm))) raw-spec)
            [docs raw-spec]     (split-with (fn [[frm _]] (string? frm)) raw-spec)
            ; keys are [kw expr]
            options             (apply hash-map raw-spec)
            ; keys are keywords
            ; (Map Keyword [Form Expr])
            options             (into {}
                                      (for [[[kfrm _] v] options]
                                        [kfrm v]))
            ; (Seqable Form)
            aliases             (map (fn [[frm _]] (name-for frm)) switches)
            ; assume we fail later if there is anything ambiguous
            flag                (or (if (seq switches)
                                      (flag? (first (last switches)))
                                      :unknown)
                                    (when (contains? options :flag)
                                      (let [flg-form (first (:flag options))]
                                        (if (boolean? flg-form)
                                          flg-form
                                          :unknown)))
                                    false)]
        (cond
          ;not accurate enough, return nil
          (not-every? keyword? (keys options)) (do
                                                 ;(prn "cli: not every option key was keyword" options)
                                                 nil)
          (#{:unknown} flag) (do 
                               ;(prn "cli: flag unknown")
                               nil)
          (not
            (and (#{0 1} (count docs))
                 ((some-fn nil? string?) (-> docs first first)))) (do
                                                                    ;(prn "cli: docs" docs) 
                                                                    nil)
          (empty? aliases) (do
                             ;(prn "cli: empty aliases")
                             nil)
          :else
          (let [name (r/-val (keyword (last aliases)))
                default-type (when-let [[frm default-expr] (:default options)]
                               (if default-expr
                                 (-> (check-expr default-expr nil opts)
                                     u/expr-type
                                     r/ret-t)
                                 (const/constant-type frm false opts)))
                parse-fn-type (when-let [[pfrm parse-fn-expr] (:parse-fn options)]
                                (if parse-fn-expr
                                  (-> (check-expr parse-fn-expr (r/ret (prs/parse-type
                                                                         '[String -> Any]
                                                                         opts))
                                                  opts)
                                      u/expr-type
                                      r/ret-t)
                                  (const/constant-type pfrm false opts)))
                parse-fn-ret (when parse-fn-type
                               (parse-fn-return-type parse-fn-type opts))
                type (cond
                       (and parse-fn-type
                            (not parse-fn-ret)) (do
                                                  ;(prn "cli: parse-fn")
                                                  nil)
                       flag (c/RClass-of Boolean opts)
                       :else
                       (c/Un (concat (when default-type
                                       [default-type])
                                     (if parse-fn-type
                                       [parse-fn-ret]
                                       [(c/RClass-of String opts)]))
                             opts))]
            (when type
              [name type]))))))))

;TODO add cargs to result
;; -invoke-special 'clojure.tools.cli/cli
(defn check-special-cli
  [{[args-expr & specs-exprs] :args :keys [env] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(-> % u/expr-type r/TCResult?)
          (vector? (:args %))]}
  (let [opts (assoc opts ::vs/current-env env)
        args-expected-ty (prs/parse-type `(t/Seqable t/Str) opts)
        cargs-expr (check-expr args-expr nil (assoc opts ::vs/current-env (:env args-expr)))
        _ (when-not (sub/subtype? 
                      (-> cargs-expr u/expr-type r/ret-t)
                      args-expected-ty
                      opts)
            (cu/expected-error (-> cargs-expr u/expr-type r/ret-t)
                               (r/ret args-expected-ty)
                               (assoc opts ::vs/current-env (:env args-expr))))
        spec-map-ty (reduce (fn [t spec-expr]
                              (if-let [[keyt valt] (parse-cli-spec spec-expr opts)]
                                (-> t
                                  (assoc-in [:types keyt] valt))
                                ; resort to a general type
                                (do
                                  ;(prn "cli: giving up because of" (ast-u/emit-form-fn spec-expr opts)
                                       ;"\n" spec-expr)
                                  (reduced 
                                    (c/RClass-of IPersistentMap [(c/RClass-of clojure.lang.Keyword opts) r/-any] opts)))))
                            (c/-complete-hmap {} opts)
                            specs-exprs)

        actual (r/-hvec [spec-map-ty 
                         (prs/parse-type `(t/Seqable t/Str) opts)
                         (prs/parse-type `t/Str opts)]
                        {}
                        opts)
        _ (when expected
            (when-not (sub/subtype? actual (r/ret-t expected) opts)
              (cu/expected-error 
                actual expected opts)))
        cargs (into [cargs-expr] specs-exprs)]
    (-> expr
        (update :fn check-expr nil opts)
        (assoc :args cargs
               u/expr-type (below/maybe-check-below
                             (r/ret actual)
                             expected
                             opts)))))
