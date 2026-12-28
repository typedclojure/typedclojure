(ns ^:typed.clojure typed-test.cljc.checker.check.extend-method-expected
  (:require [typed.clj.checker.test-utils :refer :all]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]))

(deftest extend-method-expected-polymorphic-test
  (testing "extending a polymorphic expected method type with a (Coll x) domain does not fail with No bounds"
    (let [opts (clj-opts)
          expected (prs/parse-type `(t/All [x#] [(t/Coll x#) :-> t/Bool]) opts)
          target (prs/parse-type `t/Any opts)
          res (cu/extend-method-expected target expected opts)]
      (is (r/Poly? res))
      (is (r/FnIntersection? (c/Poly-body* (c/Poly-fresh-symbols* res) res opts))))))
