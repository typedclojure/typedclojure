(ns ^:typed.clojure typed-test.cljc.checker.check.utils
  (:require [typed.clj.checker.test-utils :refer :all]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.checker.check.utils :as cu]
            [typed.cljc.checker.type-rep :as r]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]))

(deftest unwrap-poly-scopes-user-names-test
  (testing "unwrap-poly returns opts that scope the type variables by their user-facing names, with their bounds"
    (let [opts0 (clj-opts)
          t (prs/parse-type `(t/All [[x# :< t/Num]] [x# :-> x#]) opts0)
          {:keys [frees bnds opts]} (cu/unwrap-poly t opts0)
          [f] frees
          user-name (r/F-original-name f)]
      (is (= 1 (count frees)))
      (is (= user-name (r/F-original-name f)))
      (is (r/F? (prs/parse-type user-name opts)))
      (is (sub/subtype? (prs/parse-type user-name opts) (prs/parse-type `t/Num opts) opts)))))
