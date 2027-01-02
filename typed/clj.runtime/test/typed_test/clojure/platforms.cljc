;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; Tests for the macros of typed.clojure, on every platform it supports: the JVM
;; (clojure.test) and Scittle (scittle.testing, see script/test-scittle).
;; Most tests are the same on both. The few that differ are gated by reader
;; conditionals: the expansions and the ops that do not run on Scittle. cf is not
;; here: it needs the checker, which this module does not load.
(ns typed-test.clojure.platforms
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [scittle.testing :refer [deftest is testing]])
            [typed.clojure :as t]))

;; ann, def and defn annotate vars. The vars are defined here so that the tests can
;; call them.

(t/ann tann-v Long)
(def tann-v 1)

(t/def tdef-v :- Long 3)

(t/defn tdefn-inc [x :- Long] :- Long
  (inc x))

(t/defalias TTestNum Long)

(t/defprotocol TTestProto
  (tm [this x :- Long] :- Long))

(deftest ann-test
  (testing "ann annotates a var, and the var keeps its value"
    (is (= 1 tann-v))))

(deftest def-test
  (testing "def with a type annotation defines the var"
    (is (= 3 tdef-v))))

(deftest defn-test
  (testing "defn with annotations defines a function"
    (is (= 3 (tdefn-inc 2)))))

(deftest fn-test
  (testing "fn with annotations is a function"
    (is (= 2 ((t/fn [x :- Long] :- Long (inc x)) 1)))))

(deftest defalias-test
  (testing "defalias defines a type alias at load time, and uses it in a type"
    (is (= 1 (t/ann-form 1 TTestNum)))))

(deftest defprotocol-test
  (testing "defprotocol with annotated methods defines a protocol"
    (is (= 2 (tm (reify TTestProto (tm [_ x] (inc x))) 1)))))

(deftest atom-test
  (testing "atom with and without a type"
    (is (= 1 @(t/atom 1)))
    (is (= 2 @(t/atom :- Long 2)))))

#?(:clj
   (deftest ref-test
     (testing "ref with and without a type"
       (is (= 1 @(t/ref 1)))
       (is (= 2 @(t/ref :- Long 2))))))

(deftest loop-test
  (testing "loop with annotated bindings"
    (is (= 3 (t/loop [a :- Long 0, acc 0]
               (if (< a 3)
                 (recur (inc a) (inc acc))
                 acc))))))

(deftest ann-form-test
  (testing "ann-form is its form"
    (is (= 1 (t/ann-form 1 Long)))))

(deftest tc-ignore-test
  (testing "tc-ignore evaluates its body"
    (is (= 4 (t/tc-ignore 4)))))

(t/ann-many Long tmany-a tmany-b)
(def tmany-a 1)
(def tmany-b 2)

(deftest ann-many-test
  (testing "ann-many annotates each var, which keeps its value"
    (is (= 3 (+ tmany-a tmany-b)))))

(deftest inst-test
  (testing "inst returns the instantiated value"
    (is (= 1 ((t/inst identity Long) 1)))))

(deftest inst-ctor-test
  (testing "inst-ctor returns the instantiated constructor call"
    (is (= [1 2] (t/inst-ctor (vector 1 2) Long)))))

(deftest declare-names-test
  (testing "declare-names does not throw"
    (t/declare-names TTestForward)
    (is true)))

(deftest expansion-test
  (testing "ann expands into the platform's annotation op"
    (is (= #?(:clj 'clojure.core.typed/ann :scittle 'typed.scittle/ann)
           (first (macroexpand-1 '(typed.clojure/ann foo Long)))))))

#?(:scittle
   (do
     (t/ann-record TTestRec [a :- Long])
     (deftest ann-record-test
       (testing "ann-record annotates the record's maker"
         (is (some? (typed.scittle.runtime/annotation 'typed-test.clojure.platforms/TTestRec-maker)))))))

#?(:scittle
   (deftest anns-test
     (testing "anns annotates each var in its pairs"
       (t/anns typed-test.clojure.platforms/tanns-v Long)
       (is true))))

#?(:scittle
   (deftest unsupported-ops-test
     (testing "ops that need the JVM checker or files throw under Scittle"
       (is (thrown? js/Error (eval '(t/cns))))
       (is (thrown? js/Error (eval '(t/check-ns-clj))))
       (is (thrown? js/Error (eval '(t/check-dir-clj []))))
       (is (thrown? js/Error (eval '(t/doc-clj Long))))
       (is (thrown? js/Error (eval '(t/ref 1))))
       (is (thrown? js/Error (eval '(t/declare-alias-kind TKind Long)))))))
