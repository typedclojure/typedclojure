;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.checker
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [scittle.testing :refer [deftest is testing]])
            [typed.scittle.checker :as c]
            [typed.scittle.runtime :as rt]))

;; Annotations are registered when this namespace loads.
(rt/ann 'typed-test.scittle.checker/an-int 'Long)
(rt/ann 'typed-test.scittle.checker/an-vec '(Vector Long))

(deftest check-constant-test
  (testing "the type of a constant is its value"
    (is (= {:type '(Value 1)} (c/check-form 1)))
    (is (= {:type '(Value :k)} (c/check-form :k)))
    (is (= {:type '(Value nil)} (c/check-form nil)))))

(deftest check-vector-test
  (testing "an empty vector has elements of type Nothing"
    (is (= {:type '(Vector Nothing)} (c/check-form []))))
  (testing "the elements' types are joined in a union"
    (is (= {:type '(Vector (U (Value 1) (Value "a")))} (c/check-form [1 "a"])))))

(deftest check-expected-test
  (testing "a constant is a subtype of its base type"
    (is (= {:type '(Value 1)} (c/check-form 1 'Long)))
    (is (= {:type '(Value 1)} (c/check-form 1 'Any))))
  (testing "a constant that is not of the expected type is an error"
    (let [r (c/check-form 1 'String)]
      (is (= '(Value 1) (:type r)))
      (is (re-find #"Type mismatch" (:error r)))))
  (testing "an empty vector is a vector of any type"
    (is (nil? (:error (c/check-form [] '(Vector Long)))))
    (is (nil? (:error (c/check-form [] '(Vector String))))))
  (testing "a union accepts each member"
    (is (nil? (:error (c/check-form 1 '(U Long String)))))
    (is (some? (:error (c/check-form 1.5 '(U Long String)))))))

(deftest check-annotated-var-test
  (testing "an annotated var has its annotated type"
    (is (= {:type 'Long} (c/check-form 'typed-test.scittle.checker/an-int)))
    (is (nil? (:error (c/check-form 'typed-test.scittle.checker/an-int 'Long)))))
  (testing "an annotated vector var checks against its annotation"
    (is (nil? (:error (c/check-form 'typed-test.scittle.checker/an-vec '(Vector Any)))))
    (is (some? (:error (c/check-form 'typed-test.scittle.checker/an-vec 'String)))))
  (testing "an unannotated var is an error"
    (is (re-find #"No annotation" (:error (c/check-form 'typed-test.scittle.checker/nope))))))

(deftest check-unsupported-test
  (testing "an unsupported form is an error, not a crash"
    (is (contains? (c/check-form '(inc 1)) :error))))

(deftest subtype-test
  (is (c/subtype? '(Value 1) 'Long))
  (is (not (c/subtype? 'Long '(Value 1))))
  (is (c/subtype? 'Nothing 'String))
  (is (c/subtype? '(Vector Nothing) '(Vector Long)))
  (is (not (c/subtype? '(Vector Long) '(Vector String)))))
