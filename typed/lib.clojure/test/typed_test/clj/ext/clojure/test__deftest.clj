(ns ^:typed.clojure ^:no-doc typed-test.clj.ext.clojure.test__deftest
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clj.checker.test-utils :refer :all]))

(deftest deftest-body-test
  (testing "a well typed test body has no type errors"
    (is-tc-e (deftest well-typed-test
               (is (= 1 (clojure.core/inc 1))))
             :requires [[clojure.test :refer [deftest is]]]))
  (testing "a type error in the test body is reported"
    (let [res (is-tc-err-messages (deftest ill-typed-test
                                    (is (= 1 (clojure.core/inc :a))))
                                  :requires [[clojure.test :refer [deftest is]]])]
      (is (seq (:type-errors res)))
      (is (re-find #"could not be applied" (-> res :type-errors first :message)))))
  (testing "deftest has type Any and defines no annotation for its var"
    (is-tc-e (deftest unannotated-test
               (is true))
             t/Any
             :requires [[clojure.test :refer [deftest is]]])
    (is-tc-err (deftest unannotated-test-2
                 (is true))
               t/Str
               :requires [[clojure.test :refer [deftest is]]])))
