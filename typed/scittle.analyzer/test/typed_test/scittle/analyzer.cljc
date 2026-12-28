;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.analyzer
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [scittle.testing :refer [deftest is testing]])
            [typed.scittle.analyzer :as an]))

(deftest analyze-const-test
  (testing "numbers, booleans, nil, strings and keywords are constants"
    (doseq [form [1 1.5 true false nil "s" :k]]
      (let [ast (an/analyze form)]
        (is (= :const (:op ast)))
        (is (= :typed.cljc.analyzer/const (:typed.cljc.analyzer/op ast)))
        (is (= form (:val ast)))
        (is (= form (:form ast)))
        (is (true? (:literal? ast)))
        (is (nil? (:meta ast)))
        (is (= [] (:children ast))))))
  (testing "the type of a constant is its class"
    (is (= 'Long (:type (an/analyze 1))))
    (is (= 'Double (:type (an/analyze 1.5))))
    (is (= 'Boolean (:type (an/analyze true))))
    (is (nil? (:type (an/analyze nil))))))

(deftest analyze-vector-test
  (testing "an empty vector"
    (let [ast (an/analyze [])]
      (is (= :vector (:op ast)))
      (is (= :typed.cljc.analyzer/vector (:typed.cljc.analyzer/op ast)))
      (is (= [] (:items ast)))
      (is (= [] (:form ast)))))
  (testing "items are analyzed, and listed as children"
    (let [ast (an/analyze [1 :a])]
      (is (= [:items] (:children ast)))
      (is (= [:const :const] (map :op (:items ast))))
      (is (= [1 :a] (map :val (:items ast)))))))

(deftest analyze-var-test
  (testing "a symbol is a var, qualified in the current namespace"
    (let [ast (an/analyze 'x)]
      (is (= :var (:op ast)))
      (is (= :typed.scittle.analyzer/var (:typed.cljc.analyzer/op ast)))
      (is (= (symbol (str (ns-name *ns*)) "x") (:var ast)))
      (is (= 'x (:form ast)))
      (is (false? (:assignable? ast)))))
  (testing "a qualified symbol is kept"
    (is (= 'other/y (:var (an/analyze 'other/y))))))

(deftest analyze-env-test
  (testing "every node carries the env of the namespace it was analyzed in"
    (let [ns (ns-name *ns*)]
      (is (= {:ns ns} (:env (an/analyze 1))))
      (is (= {:ns ns} (:env (first (:items (an/analyze [1])))))))))

(deftest analyze-unsupported-test
  (testing "an unsupported form is rejected"
    (is (thrown? #?(:clj Exception :cljs js/Error) (an/analyze '(inc 1))))))
