(ns ^:typed.clojure typed-test.cljc.checker.check.app-error
  (:require [typed.clj.checker.test-utils :refer :all]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]))

(deftest polyapp-error-bounded-tvar-test
  (testing "applying a polymorphic function whose tvar is bounded to an argument it cannot take reports an app-type-error"
    (let [res (tc-err (do (t/ann g5 (t/All [[x :< t/Num]] [(t/Coll x) :-> x]))
                          (defn g5 [a] (first a))
                          (g5 1)))]
      (is (= :typed.clojure/app-type-error
             (:type-error (first (:type-errors res))))))))
