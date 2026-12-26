;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc typed.clj.ext.clojure.test__deftest
  "Typing rules for clojure.test/deftest"
  (:require [typed.clj.analyzer.passes.emit-form :as emit-form]
            [typed.cljc.checker.check :as check]
            [typed.cljc.analyzer :as ana2]
            [typed.cljc.checker.check-below :as below]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;;======================
;; clojure.test/deftest

(defn -unanalyzed-special__deftest
  "Type checks the body of a test, like the body of a fn with no arguments. The var the test
  defines is not annotated, so its type is not checked where it is used. The result of
  deftest is typed as Any."
  [{:keys [form env] :as expr} expected {::check/keys [check-expr] :as opts}]
  (let [[test-name & body] (rest form)
        ;; type check the test body
        cbody (-> `(do ~@body)
                  (ana2/unanalyzed env opts)
                  (check-expr nil opts))]
    (-> expr
        ;; put the expanded body back into the deftest call
        (update :form #(-> (list (first %) test-name (emit-form/emit-form cbody opts))
                           (with-meta (meta %))))
        ;; evaluate partially expanded deftest call if top-level
        (ana2/eval-top-level opts)
        (assoc
          u/expr-type (below/maybe-check-below
                        (r/ret r/-any)
                        expected
                        opts)))))
