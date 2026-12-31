;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.checker
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.scittle :as t]
            [typed.scittle.checker :as c]
            [typed.scittle.checker.test-utils :as tu]))

;; Annotations are registered when this namespace loads.
(t/ann typed-test.scittle.checker/an-int t/CLJSInteger)
(t/ann typed-test.scittle.checker/an-vec (t/Vec t/CLJSInteger))
(t/ann typed-test.scittle.checker/an-maybe (U t/CLJSInteger Nil))

(def ^:private opts (c/default-opts))

(defn- ty [form] (tu/ty opts form))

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
    (is (nil? (:error (c/check-form 1 'CLJSInteger opts))))
    (is (nil? (:error (c/check-form 1 'Any opts)))))
  (testing "a constant that is not of the expected type is an error"
    (let [r (c/check-form 1 'String opts)]
      (is (some? (:type r)))
      (is (string? (:error r)))))
  (testing "a union accepts each member"
    (is (nil? (:error (c/check-form 1 '(U CLJSInteger String) opts))))
    (is (some? (:error (c/check-form 1.5 '(U CLJSInteger String) opts))))))

(deftest check-annotated-var-test
  (testing "an annotated var has its annotated type"
    (is (= 'CLJSInteger (ty 'typed-test.scittle.checker/an-int)))
    (is (nil? (:error (c/check-form 'typed-test.scittle.checker/an-int 'CLJSInteger opts)))))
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

(deftest is-tc-e-test
  (testing "is-tc-e passes when the form type checks, against the expected type if given"
    (tu/is-tc-e (let [x 1] x))
    (tu/is-tc-e 1 t/CLJSInteger)
    (tu/is-tc-e typed-test.scittle.checker/an-int t/CLJSInteger)))

(defn- mismatch
  "The message of a type mismatch between the expected and actual types."
  [expected actual]
  (str "Type mismatch:\n\nExpected: \t" expected "\n\nActual: \t" actual))

(deftest is-tc-err-test
  (testing "is-tc-err-messages returns the type mismatch for a constant checked against Str"
    (is (= (mismatch "typed.clojure/Str" "(typed.clojure/Val 1)")
           (:message (:ex (tu/is-tc-err-messages 1 t/Str))))))
  (testing "is-tc-err-messages returns the type mismatch for a refined if checked against Str"
    (is (= (mismatch "typed.clojure/Str" "(typed.clojure/Val 1)")
           (:message (:ex (tu/is-tc-err-messages (let [x 1] (if x x 2)) t/Str)))))))

(deftest tc-t-test
  (testing "tc-t returns the inferred type of the form"
    (is (= '(Val 1) (tu/bare (c/unparse (tu/tc-t 1) opts))))))

;; One group of tests per kind of expression the checker supports.

(deftest check-nil-const-test
  (testing "nil is JSnull, and checks against Nil-like and Any types"
    (is (= 'JSnull (ty nil)))
    (tu/is-tc-e nil t/Any)
    (is (= (mismatch "typed.clojure/Str" "typed.clojure/JSnull")
           (:message (:ex (tu/is-tc-err-messages nil t/Str)))))))

(deftest check-boolean-const-test
  (testing "true and false are Boolean constants"
    (tu/is-tc-e true t/Any)
    (tu/is-tc-e false t/Any)
    (is (= (mismatch "typed.clojure/Str" "true")
           (:message (:ex (tu/is-tc-err-messages true t/Str)))))))

(deftest check-keyword-const-test
  (testing "a keyword constant is its value type"
    (is (= '(Val :k) (ty :k)))
    (tu/is-tc-e :k t/Any)
    (is (= (mismatch "typed.clojure/Str" "(typed.clojure/Val :k)")
           (:message (:ex (tu/is-tc-err-messages :k t/Str)))))))

(deftest check-string-const-test
  (testing "a string constant is its value type"
    (is (= '(Val "a") (ty "a")))
    (tu/is-tc-e "a" t/Str)))

(deftest check-map-test
  (testing "a map literal is a heterogeneous map of its entries"
    (tu/is-tc-e {:a 1} t/Any)
    (tu/is-tc-err-messages {:a 1} t/Str)))

(deftest check-set-test
  (testing "a set literal is a heterogeneous set"
    (tu/is-tc-e #{1} t/Any)
    (tu/is-tc-err-messages #{1} t/Str)))

(deftest check-quote-test
  (testing "a quoted symbol is its value type"
    (is (= '(Val x) (ty '(quote x)))))
  (testing "a quoted list is a heterogeneous list of its elements"
    (tu/is-tc-e '(1 2) t/Any)))

(deftest check-loop-test
  (testing "a loop has the type of its body"
    (is (= '(Val 1) (ty '(loop [x 1] x))))
    (tu/is-tc-e (loop [x 1] x) t/CLJSInteger)))

(deftest check-or-and-when-cond-test
  (testing "macros that expand to if and let check"
    (is (= '(Val 3) (ty '(or nil 3))))
    (is (= '(Val 2) (ty '(and 1 2))))
    (is (= '(Val 1) (ty '(when true 1))))
    (is (= '(Val 1) (ty '(cond true 1 :else 2))))))

(deftest check-if-local-test
  (testing "a local in an if test is refined in its branches"
    (is (= '(Val 1) (ty '(let [x 1] (if x x 2)))))
    (is (= '(Val 1) (ty '(let [a 1] (do a)))))))

(deftest check-empty-let-test
  (testing "a let with no bindings has the type of its body"
    (is (= '(Val 1) (ty '(let [] 1))))))

(deftest check-recur-test
  (testing "recur outside tail position is an error"
    (is (re-find #"tail position" (:error (c/check-form '(recur 1) nil opts))))))

(deftest check-unsupported-forms-test
  (testing "forms the checker does not support are errors, not crashes"
    (is (string? (:error (c/check-form '(try 1 (catch :default e 2)) nil opts))))
    (is (string? (:error (c/check-form '(set! x 1) nil opts))))
    (is (string? (:error (c/check-form '(def x 1) nil opts))))
    (is (string? (:error (c/check-form '(new Object) nil opts))))
    (is (string? (:error (c/check-form '(var inc) nil opts))))
    (is (string? (:error (c/check-form '(inc 1) nil opts))))))
