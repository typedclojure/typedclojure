;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.check.case
  (:require [clojure.core.typed.contract-utils :as con]
            [clojure.core.typed.util-vars :as vs]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.check.case :as case]
            [typed.cljc.checker.lex-env :as lex]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.proposition-rep :as fl]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.update :as update]
            [typed.cljc.checker.utils :as u]
            [typed.cljc.checker.var-env :as var-env]))

(defn check-case-test
  [{:keys [test] :as expr} expected {::check/keys [check-expr] :as opts}]
  (let [ctest (check-expr test expected opts)]
    (assoc expr
           :test ctest
           u/expr-type (u/expr-type ctest))))

(defn check-case
  [{target :test :keys [tests thens default] :as expr} expected {::check/keys [check-expr] :as opts}]
  {:post [((every-pred vector?
                       (con/every-c? (every-pred
                                       (comp #{:case-test} :op)
                                       :test)))
           (:tests %))
          ((every-pred vector?
                       (con/every-c? (every-pred
                                       (comp #{:case-then} :op)
                                       :then)))
           (:thens %))
          (-> % u/expr-type r/TCResult?)]}
  ; tests have no duplicates
  (let [opts (-> opts
                 (assoc ::vs/current-env (:env expr))
                 (assoc ::vs/current-expr expr))
        ctarget (check-expr target nil opts)
        target-ret (u/expr-type ctarget)
        _ (assert (r/TCResult? target-ret))
        ctests (mapv #(check-expr % nil opts) tests)
        tests-rets (map u/expr-type ctests)
        ; Can we derive extra information from 'failed'
        ; tests? Delegate to check-case-thens for future enhancements.
        cthens (case/check-case-thens target-ret tests-rets thens expected opts)
        cdefault (let [flag+ (volatile! true)
                       neg-tst-fl (let [val-ts (map (comp #(c/fully-resolve-type % opts) r/ret-t) tests-rets)]
                                    (if (every? r/Value? val-ts)
                                      (fo/-not-proposition-at (c/Un val-ts opts)
                                                         (r/ret-o target-ret))
                                      fl/-top))
                       env-default (update/env+ (lex/lexical-env opts) [neg-tst-fl] flag+ opts)
                       _ (when-not @flag+
                           ;; FIXME should we ignore this branch?
                           (u/tc-warning "Local became bottom when checking case default" opts))]
                   ;(prn "neg-tst-fl" neg-tst-fl)
                   ;(prn "env-default" env-default)
                   (check-expr default expected (var-env/with-lexical-env opts env-default)))
        ;; FIXME this is a duplicated expected test, already done able
        case-result (let [type (c/Un (map (comp :t u/expr-type) (cons cdefault cthens)) opts)
                          ; TODO
                          filter (fo/-FS fl/-top fl/-top)
                          ; TODO
                          object obj/-empty]
                      (below/maybe-check-below
                        (r/ret type filter object)
                        expected
                        opts))]
    (assoc expr
           :test ctarget
           :tests ctests
           :thens cthens
           :default cdefault
           u/expr-type case-result)))
