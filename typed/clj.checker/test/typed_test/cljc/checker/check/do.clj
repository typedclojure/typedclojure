(ns ^:typed.clojure typed-test.cljc.checker.check.do
  (:require [clojure.test :refer :all]
            [clojure.core.typed.special-form :as spec]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.test-utils :refer :all]
            [typed.cljc.checker.check :as check]
            [typed.cljc.checker.check.do :as chk-do]
            [typed.cljc.checker.lex-env :as lex]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

;; A stand-in for check-expr that records every expression it checks and gives it type Any.
(defn- recording-check-expr [calls]
  (fn [expr _expected _opts]
    (swap! calls conj expr)
    (assoc expr u/expr-type (r/ret r/-any))))

(defn- opts-with
  "clj-opts with a recording check-expr. ::chk-do/-do-special is always present:
  it defaults to a hook that does not apply (returns nil)."
  [calls hook]
  (-> (clj-opts)
      (assoc ::check/check-expr (recording-check-expr calls))
      (assoc ::vs/lexical-env (lex/init-lexical-env))
      (assoc ::chk-do/-do-special hook)))

(def ^:private not-applicable (constantly nil))

(def ^:private plain-do
  "(do x): not an internal form."
  {:op :do :statements [] :ret {:op :unanalyzed :form 'x}})

(def ^:private internal-do
  "(do ::spec/special-form x): an internal form, with the special-form marker as first statement."
  {:op :do
   :statements [{:op :unanalyzed :form spec/special-form}]
   :ret {:op :unanalyzed :form 'x}})

(deftest check-do-do-special-test
  (testing "the hook is always invoked, with the expression, expected type and opts"
    (let [seen (atom nil)
          hook (fn [expr expected opts]
                 (reset! seen [expr expected (::check/check-expr opts)])
                 nil)
          calls (atom [])]
      (chk-do/check-do plain-do nil (opts-with calls hook))
      (is (= plain-do (first @seen)))
      (is (nil? (second @seen)))
      (is (fn? (nth @seen 2)))))

  (testing "plain do, hook not applicable (nil): default do checking"
    (let [calls (atom [])
          res (chk-do/check-do plain-do nil (opts-with calls not-applicable))]
      (is (r/TCResult? (u/expr-type res)))
      (is (= [{:op :unanalyzed :form 'x}] @calls))))

  (testing "plain do, hook applies: its result is returned and default checking is skipped"
    (let [calls (atom [])
          sentinel (r/ret r/-nothing)
          res (chk-do/check-do plain-do nil
                               (opts-with calls (fn [expr _ _] (assoc expr u/expr-type sentinel))))]
      (is (= sentinel (u/expr-type res)))
      (is (empty? @calls))))

  (testing "internal do, hook not applicable (nil): falls through to default do checking"
    (let [calls (atom [])
          res (chk-do/check-do internal-do nil (opts-with calls not-applicable))]
      (is (r/TCResult? (u/expr-type res)))
      (is (= [{:op :unanalyzed :form spec/special-form} {:op :unanalyzed :form 'x}] @calls))))

  (testing "internal do, hook applies: its result is returned and default checking is skipped"
    (let [calls (atom [])
          sentinel (r/ret r/-nothing)
          res (chk-do/check-do internal-do nil
                               (opts-with calls (fn [expr _ _] (assoc expr u/expr-type sentinel))))]
      (is (= sentinel (u/expr-type res)))
      (is (empty? @calls))))

  (testing "the expected type is passed through to the hook"
    (let [expected-seen (atom ::unset)
          hook (fn [expr expected _opts]
                 (reset! expected-seen expected)
                 (assoc expr u/expr-type (r/ret r/-any)))]
      (chk-do/check-do internal-do (r/ret r/-any) (opts-with (atom []) hook))
      (is (r/TCResult? @expected-seen)))))
