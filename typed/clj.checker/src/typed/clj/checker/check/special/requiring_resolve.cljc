;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.special.requiring-resolve
  (:require [typed.clojure :as t]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.checker.var-env :as var-env]))

(defn check-requiring-resolve
  [{fexpr :fn :keys [args] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [(or (nil? %)
              (and (-> % u/expr-type r/TCResult?)
                   (vector? (:args %))))]}
  ;; TODO guide the user with better error messages if any of these conditions fail.
  ;; currently complains that requiring-resolve is not annotated.
  (when (= 1 (count args))
    (let [cargs (mapv #(check-expr % nil opts) args)
          t (-> cargs first u/expr-type :t)]
      (when-some [sym (when (r/Value? t)
                        (let [v (:val t)]
                          (when (qualified-symbol? v)
                            v)))]
          ;; assumes there are never namespace aliases that shadow namespaces
          (when (var? (try (requiring-resolve sym)
                           (catch #?(:cljr System.IO.FileNotFoundException :default java.io.FileNotFoundException) _)))
            (if (var-env/lookup-Var-nofail sym opts)
              (-> expr
                  (update :fn check-expr nil opts)
                  (assoc 
                    :args cargs
                    u/expr-type (below/maybe-check-below
                                  (r/ret (c/-name `t/Var (r/-type-of sym)))
                                  expected
                                  opts)))
              (do (println (str "WARNING: cannot check requiring-resolve call because "
                                sym " is unannotated"))
                  nil)))))))
