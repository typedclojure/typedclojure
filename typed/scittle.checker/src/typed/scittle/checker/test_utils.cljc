;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker.test-utils
  "Helpers for tests of typed.scittle.checker, shared by the test namespaces. tc-e and
  is-tc-e reuse the shared typed.cljc.checker.test-utils/tc-e, which takes a function from
  a form and options to the code that checks it; tc-common* below is that function."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            #?(:scittle [scittle.testing :as st] :default [clojure.test :as st])
            [typed.cljc.checker.test-utils :as common-test]
            [typed.scittle.checker :as c]))

(defn bare
  "`x` with the namespaces of its symbols removed. The namespace of a type name
  depends on the platform's unparser, so the tests compare bare names."
  [x]
  (walk/postwalk #(if (and (symbol? %) (namespace %)) (symbol (name %)) %) x))

(defn ty
  "The type of `form` checked with `opts`, unparsed with bare names, or the error. The
  annotations that follow a heterogeneous vector's element types are not part of its type."
  [opts form]
  (let [r (c/check-form form nil opts)]
    (if (:error r)
      r
      (let [t (bare (c/unparse (:type r) opts))]
        (if (and (seq? t) (= 'HVec (first t)))
          (take-while (complement keyword?) t)
          t)))))

(defn- tc-common*
  "Code that checks `frm` against the expected type syntax in opt, as the shared tc-e
  expects: it evaluates to {:ret :ex :type-errors}. A checker error becomes :ex, which the
  shared tc-e throws. Scittle's checker takes forms and type syntax as data, so both are quoted.
  The type syntax is parsed in the namespace being compiled (*ns*), so its aliases resolve
  as they do under typed.clojure's tc-e."
  [frm {{:keys [syn]} :expected-syntax}]
  (let [parse-ns (ns-name *ns*)]
    `(let [r# (c/check-form '~frm '~syn
                            (assoc (c/default-opts)
                                   :typed.clj.checker.parse-unparse/parse-type-in-ns '~parse-ns))]
       {:ret (:type r#)
        :ex (when-some [msg# (:error r#)] (ex-info msg# {}))
        :type-errors nil})))

(defmacro tc-e
  "Type checks an expression, and returns its inferred type. Throws if it does not check.
  Takes the same options as the shared typed.cljc.checker.test-utils/tc-e, and the
  expected type syntax is not evaluated."
  [frm & opts]
  (apply common-test/tc-e tc-common* frm opts))

(defmacro is-tc-e
  "Asserts that `form` type checks, with the same options as tc-e."
  [& body]
  `(st/is (do (tc-e ~@body)
              true)))

(defmacro tc-t
  "Type checks an expression, and returns its inferred type. Throws if it does not check."
  [form]
  `(let [{ex# :ex ret# :ret} ~(tc-common* form {})]
     (if ex#
       (throw ex#)
       ret#)))

(defmacro tc-err
  "Like tc-e, except returns a truthy map of :ex when the form fails to type check, and
  nil when it checks."
  [frm & opts]
  (apply common-test/tc-err tc-common* frm opts))

(defmacro is-tc-err
  "Asserts that `form` fails to type check, with the same options as tc-err. Returns the
  result of the tc-err call."
  [& body]
  (let [frm `(tc-err ~@body)]
    `(let [res# ~frm]
       (st/is res# (str '~frm))
       res#)))

(defn extract-error-messages
  "The result of a tc-err call, with line numbers and generated namespaces removed from
  its error messages, so the messages can be compared."
  [tc-err-res]
  (let [ungensym-ns (fn [msg] (str/replace msg #"clojure\.core\.typed\.test\.temp\d+/" "clojure.core.typed.temp/"))
        mask-message (fn [m] (cond-> m (:message m) (update :message ungensym-ns)))]
    (-> tc-err-res
        (update :type-errors #(mapv mask-message %))
        (cond->
          (:ex tc-err-res) (update :ex (fn [ex] (mask-message (assoc (ex-data ex) :message (ex-message ex)))))))))

(defmacro is-tc-err-messages
  "Performs an is-tc-err and returns the error messages, with extract-error-messages."
  [& body]
  `(extract-error-messages
     (is-tc-err ~@body)))
