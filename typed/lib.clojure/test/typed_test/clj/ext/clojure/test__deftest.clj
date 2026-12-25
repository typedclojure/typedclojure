(ns ^:typed.clojure ^:no-doc typed-test.clj.ext.clojure.test__deftest
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.core.typed :as t]
            [typed.clj.checker.test-utils :refer :all]))

(deftest deftest-body-test
  (testing "a well typed test body has no type errors"
    (let [res (t/check-form-info `(clojure.test/deftest ~'well-typed-test
                                    (clojure.test/is (= 1 (clojure.core/inc 1))))
                                 )]
      (is (-> res :type-errors empty?))
      (is (not (:ex res)))))
  (testing "a type error in the test body is reported"
    (let [res (t/check-form-info `(clojure.test/deftest ~'ill-typed-test
                                    (clojure.test/is (= 1 (clojure.core/inc :a))))
                                 )]
      (is (not (:ex res)))
      (is (seq (:type-errors res)))))
  (testing "deftest has type Any and defines no annotation for its var"
    (let [res (t/check-form-info `(clojure.test/deftest ~'unannotated-test
                                    (clojure.test/is true))
                                 :expected `t/Any
                                 :type-provided? true)]
      (is (not (:ex res)))
      (is (-> res :type-errors empty?)))
    (let [res (t/check-form-info `(clojure.test/deftest ~'unannotated-test-2
                                    (clojure.test/is true))
                                 :expected `t/Str
                                 :type-provided? true)]
      (is (seq (:type-errors res))))))
