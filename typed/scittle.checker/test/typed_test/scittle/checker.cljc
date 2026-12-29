;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.checker
  (:require [clojure.walk :as walk]
            [scittle.testing :refer [deftest is testing]]
            [typed.scittle :as t]
            [typed.scittle.checker :as c]))

;; Annotations are registered when this namespace loads.
(t/ann typed-test.scittle.checker/an-int Long)
(t/ann typed-test.scittle.checker/an-vec (t/Vec Long))
(t/ann typed-test.scittle.checker/an-maybe (U Long Nil))

(def ^:private opts (c/default-opts))

(defn- bare
  "`x` with the namespaces of its symbols removed. The namespace of a type name
  depends on the platform's unparser, so the tests compare bare names."
  [x]
  (walk/postwalk #(if (and (symbol? %) (namespace %)) (symbol (name %)) %) x))

(defn- ty
  "The type of `form`, unparsed with bare names, or the error. The annotations
  that follow a heterogeneous vector's element types are not part of its type."
  [form]
  (let [r (c/check-form form nil opts)]
    (if (:error r)
      r
      (let [t (bare (c/unparse (:type r) opts))]
        (if (and (seq? t) (= 'HVec (first t)))
          (take-while (complement keyword?) t)
          t)))))

(deftest check-constant-test
  (testing "the type of a constant is its value type"
    (is (= '(Val 1) (ty 1)))
    (is (= '(Val :k) (ty :k)))
    (is (= 'JSnull (ty nil)))))

(deftest check-vector-test
  (testing "a vector is a heterogeneous vector of its elements' types"
    (is (= '(HVec [(Val 1) (Val "a")]) (ty [1 "a"])))
    (is (= '(HVec []) (ty [])))))

(deftest check-let-test
  (testing "a let binding's local has the type of its init"
    (is (= '(Val 1) (ty '(let [x 1] x))))
    (is (= '(HVec [(Val 1)]) (ty '(let [x [1]] x))))))

(deftest check-do-test
  (testing "a do has the type of its last form"
    (is (= '(Val 2) (ty '(do 1 2))))))

(deftest check-if-test
  (testing "an if with a truthy test has the type of its then branch"
    (is (= '(Val 1) (ty '(if true 1 2)))))
  (testing "an if with a falsy test has the type of its else branch"
    (is (= '(Val 2) (ty '(if nil 1 2)))))
  (testing "an if with an unknown test is the union of its branches"
    (is (= '(U (Val 1) (Val 2)) (ty '(if typed-test.scittle.checker/an-maybe 1 2))))))

(deftest check-expected-test
  (testing "a constant is a subtype of its base type"
    (is (nil? (:error (c/check-form 1 'Long opts))))
    (is (nil? (:error (c/check-form 1 'Any opts)))))
  (testing "a constant that is not of the expected type is an error"
    (let [r (c/check-form 1 'String opts)]
      (is (some? (:type r)))
      (is (string? (:error r)))))
  (testing "a union accepts each member"
    (is (nil? (:error (c/check-form 1 '(U Long String) opts))))
    (is (some? (:error (c/check-form 1.5 '(U Long String) opts))))))

(deftest check-annotated-var-test
  (testing "an annotated var has its annotated type"
    (is (= 'CLJSInteger (ty 'typed-test.scittle.checker/an-int)))
    (is (nil? (:error (c/check-form 'typed-test.scittle.checker/an-int 'Long opts)))))
  (testing "an annotated vector var checks against its annotation"
    (is (nil? (:error (c/check-form 'typed-test.scittle.checker/an-vec 'Any opts))))
    (is (some? (:error (c/check-form 'typed-test.scittle.checker/an-vec 'String opts)))))
  (testing "an unannotated var is an error"
    (is (re-find #"No annotation" (:error (c/check-form 'typed-test.scittle.checker/nope nil opts))))))

(deftest check-unsupported-test
  (testing "an unsupported form is an error, not a crash"
    (is (re-find #"No type checking" (:error (c/check-form '(inc 1) nil opts))))))

(deftest check-nil-test
  (testing "a nil test is falsy, so an if has the type of its else branch"
    (is (= '(Val 3) (ty '(if nil 1 3)))))
  (testing "a let binding of nil does not make its body unreachable"
    (is (= '(Val 3) (ty '(let [x nil] 3))))
    (is (nil? (:error (c/check-form '(let [x nil] x) 'Nil opts)))))
  (testing "or returns its first truthy argument, or its last argument"
    (is (= '(Val 1) (ty '(or 1 3))))
    (is (= '(Val 3) (ty '(or nil 3))))
    (is (= 'JSnull (ty '(or false nil))))))

(deftest check-local-test
  (testing "a local of a local has the type of the first local"
    (is (= '(Val 1) (ty '(let [x 1] (let [y x] y)))))
    (is (= '(Val 2) (ty '(let [x 1 y 2] y)))))
  (testing "a local is the type of its init in an if"
    (is (= '(Val 1) (ty '(let [x 1] (if x x 2)))))))

(deftest check-unsupported-fn-test
  (testing "a fn is not supported yet, and is an error, not a crash"
    (is (string? (:error (c/check-form '(fn [x] x) nil opts))))))
