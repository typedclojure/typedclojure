(ns ^:typed.clojure typed-test.cljc.checker.promote-demote
  (:require [typed.clj.checker.test-utils :refer :all]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.free-ops :as free-ops]
            [typed.cljc.checker.promote-demote :as prmt]
            [typed.cljc.checker.type-rep :as r]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]))

(deftest promote-demote-bounded-tvar-test
  (testing "promoting and demoting a Poly or PolyDots whose body mixes a bounded tvar with an outer variable does not fail with No bounds"
    (let [o0 (clj-opts)
          y (r/make-F 'y)
          o (free-ops/with-bounded-frees o0 {y (r/-bounds r/-nothing (prs/parse-type `t/Num o0))})]
      (doseq [form [`(t/All [[x# :< t/Num]] (t/U x# ~'y))
                    `(t/All [[x# :< t/Num] b# :..] [x# b# :.. b# :-> (t/U x# ~'y t/Str)])]
              :let [T (prs/parse-type form o)]]
        (testing (pr-str form)
          (is (prmt/demote-var T #{'y} o))
          (is (prmt/promote-var T #{'y} o)))))))
