(ns ^:typed.clojure typed-test.cljc.checker.remove
  (:require [typed.clj.checker.test-utils :refer :all]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.remove :as rm]
            [typed.cljc.checker.type-rep :as r]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]))

(deftest remove-poly-bounded-tvar-test
  (testing "remove* on a Poly whose body uses a bounded tvar does not fail with No bounds"
    (let [opts (clj-opts)
          ty (prs/parse-type `(t/All [[x# :< t/Num]] (t/U x# t/Str)) opts)
          rem (prs/parse-type `t/Int opts)
          res (rm/remove* ty rem opts)]
      (is (r/Poly? res)))))
