;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed-test.clj.checker.unchecked-value-test
  (:require [clojure.test :refer [deftest testing]]
            [clojure.walk :as walk]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

(def foreign "Not annotated, so its type is Unchecked under :unannotated-var :unchecked." identity)

;; the form is the body of a function, so it is checked but not run. `foreign` is
;; qualified because forms are checked in a namespace of their own.
(defn- in-fn [form]
  `(t/fn [~'c :- t/Bool]
     ~(walk/postwalk-replace {'foreign `foreign} form)))

(defmacro accepted [form]
  `(is-tc-e ~(in-fn form) :check-config {:unannotated-var :unchecked}))

(defmacro rejected [form]
  `(is-tc-err ~(in-fn form) :check-config {:unannotated-var :unchecked}))

;; https://github.com/typedclojure/typedclojure/issues/187
(deftest predicate-of-unchecked-test
  (testing "both branches are checked"
    (accepted (if (string? foreign) 1 2))
    (rejected (if (string? foreign) (inc "a") 2))
    (rejected (if (string? foreign) 1 (inc "a")))
    (rejected (let [x (foreign 42)]
                (cond
                  (string? x) "it's a string"
                  :else (inc "a")))))
  (testing "each branch of a truthiness test is checked"
    (rejected (let [x foreign] (if x (inc "a") 1)))
    (rejected (let [x foreign] (if x 1 (inc "a")))))
  (testing "a second test of the same value"
    (rejected (let [x foreign]
                (cond
                  (nil? x) 1
                  (string? x) 2
                  :else (inc "a")))))
  (testing "the value can still be used as any type"
    (accepted (let [x foreign]
                (if (string? x) (subs x 1) (inc x))))))

(deftest union-with-unchecked-test
  (testing "an unknown value beside nil is not nil"
    (accepted (let [x (if c foreign nil)] (if (nil? x) 1 (inc x))))
    (rejected (let [x (if c foreign nil)] (if (nil? x) 1 (inc "a"))))
    (rejected (let [x (if c nil foreign)] (if x (inc "a") 1))))
  (testing "nor in an inferred return type"
    (accepted (let [f (t/fn [c :- t/Bool] (if c foreign nil))
                    x (f c)]
                (if (nil? x) 1 (inc x))))
    (rejected (let [f (t/fn [c :- t/Bool] (if c foreign nil))
                    x (f c)]
                (if (nil? x) 1 (inc "a")))))
  (testing "the known member is still checked"
    (accepted (inc (if c foreign 1)))
    (rejected (inc (if c foreign "a")))
    (rejected (inc (if c foreign nil))))
  (testing "a test removes the known member"
    (accepted (let [x (if c foreign "a")] (if (string? x) 1 (inc x))))))

(deftest infer-type-variable-from-unchecked-test
  ;; code after a call that returns Nothing is unreachable
  (testing "the argument itself"
    (rejected (let [x (identity foreign)] (if (nil? x) 1 (inc "a")))))
  (testing "an element of the argument"
    (accepted (inc (first foreign)))
    (rejected (let [x (first foreign)] (if (nil? x) 1 (inc "a"))))
    (accepted (t/ann-form (map inc foreign) (t/Seqable t/Int)))
    (rejected (t/ann-form (map inc foreign) (t/Seqable t/Str)))))
