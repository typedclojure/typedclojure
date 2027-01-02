(ns ^:typed.clojure typed-test.cljc.checker.check.invoke
  (:require [clojure.test :refer :all]
            [typed.clj.checker.test-utils :refer :all]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.invoke :as invoke]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

(deftest invoke-special-extension-point-test
  (let [sentinel (r/ret r/-any)
        ;; (:a m): a keyword invoke, so the default path calls check-expr on the operands
        expr {:op :invoke :fn {:op :unanalyzed :form :a} :args [{:op :unanalyzed :form 'm}]}
        ;; a stand-in for check-expr: the keyword :a is typed as itself, and the target m as {:a 1}
        fake-check-expr (fn [expr _expected opts]
                          (assoc expr u/expr-type
                                 (r/ret (if (keyword? (:form expr))
                                          (r/-val (:form expr))
                                          (c/-complete-hmap {(r/-val :a) (r/-val 1)} opts)))))
        opts-base (assoc (clj-opts) ::check/check-expr fake-check-expr)
        dummy (fn [expr _expected _opts] (assoc expr u/expr-type sentinel))]
    (testing "the -invoke-special passed in opts is used"
      (is (= sentinel (u/expr-type (invoke/check-invoke expr nil (assoc opts-base ::invoke/-invoke-special dummy))))))
    (testing "a -invoke-special returning nil falls through to the default checking"
      (is (not= sentinel (u/expr-type (invoke/check-invoke expr nil (assoc opts-base ::invoke/-invoke-special (constantly nil)))))))
    (testing "without -invoke-special in opts, checking falls through to the default checking"
      (is (not= sentinel (u/expr-type (invoke/check-invoke expr nil opts-base))))
      (is (r/TCResult? (u/expr-type (invoke/check-invoke expr nil opts-base)))))))

(deftest normal-invoke-apply
  (is-tc-e (apply (inst hash-map Number String) 1 ["a"]) :expected (t/Map Number String))
  (is-tc-e (apply (inst hash-map Number String) 1 "a" [2 "b"]) :expected (t/Map Number String))
  (is-tc-e (apply (inst hash-map Number String) 1 "a" [2 "b" 3 "c"]) :expected (t/Map Number String))
  (is-tc-e (apply (inst hash-map Number String) 1 "a" [2 "b" 3 "c" 4 "c"]) :expected (t/Map Number String))
  (is-tc-e (apply (inst hash-map Number String) 1 "a" []) :expected (t/Map Number String))
  (is-tc-e (apply (inst hash-map Number String) 1 "a" nil) :expected (t/Map Number String))
  (is-tc-err (apply (inst hash-map Number String) 1 "a" [2 \c]) :expected (t/Map Number String))
  (is-tc-err (apply (inst hash-map Number String) 1 "a" [2 "b" 3 \c]) :expected (t/Map Number String))
  (is-tc-err (apply (inst hash-map Number String) 1 \a [2 "c"]) :expected (t/Map Number String))
  (is-tc-err (apply (inst hash-map Number String) 1 "a" [2 \c]) :expected (t/Map Number String))
  (is-tc-err (apply (inst hash-map Number String) 1 \a [2 \c]) :expected (t/Map Number String)))

(deftest function-to-args-type-propagation-test
  (is-tc-e (cc/fn [p] (p #(inc %)))
           [[[t/Int :-> t/Int] :-> t/Int] :-> t/Int])
  (is-tc-err (cc/fn [p] (p #(inc %)))
             [[[t/Bool :-> t/Int] :-> t/Int] :-> t/Int])
  ;; resolve types
  (is-tc-e (do (defalias Foo [t/Int :-> t/Int])
               (ann-form (cc/fn [p] (p #(inc %)))
                         [[Foo :-> t/Int] :-> t/Int])))
  (is-tc-err (do (defalias Foo [t/Bool :-> t/Int])
                 (ann-form (cc/fn [p] (p #(inc %)))
                           [[Foo :-> t/Int] :-> t/Int]))))
