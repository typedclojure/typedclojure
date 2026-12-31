;; tests live in clj.checker for is-tc-e etc
(ns ^:typed.clojure typed-test.cljc.runtime.env-utils
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]
            [typed.cljc.checker.var-env :as var-env]
            [typed.cljc.checker.type-ctors]
            [typed.clj.checker.parse-unparse]
            [typed.clj.checker.test-utils :refer [is-clj is-tc-e is-tc-err clj-opts]]))

(deftest forget-types-after-ns-remove-test
  (some-> (find-ns 'forget-types-after-ns-remove-test) ns-name remove-ns)
  (is-clj (nil? (var-env/lookup-Var-nofail 'forget-types-after-ns-remove-test/foo (clj-opts))))
  (is-tc-e (do (ns forget-types-after-ns-remove-test)
               (typed.clojure/ann forget-types-after-ns-remove-test/foo ':foo)))
  (is-clj (some? (var-env/lookup-Var-nofail 'forget-types-after-ns-remove-test/foo (clj-opts))))
  (is (some-> (find-ns 'forget-types-after-ns-remove-test) ns-name remove-ns))
  (is-clj (nil? (var-env/lookup-Var-nofail 'forget-types-after-ns-remove-test/foo (clj-opts)))))

(deftest forget-types-in-defining-ns-after-ns-remove-test
  (some-> (find-ns 'forget-types-after-ns-remove-test) ns-name remove-ns)
  (is-clj (nil? (var-env/lookup-Var-nofail 'forget-types-after-ns-remove-test/foo (clj-opts))))
  (is-tc-e (do (ns forget-types-after-ns-remove-test)
               (typed.clojure/tc-ignore
                 (defn register-ann! []
                   (typed.clojure/ann forget-types-after-ns-remove-test/foo ':foo)))
               (ns registering-ns)
               (typed.clojure/tc-ignore
                 ;; at runtime, *ns* will be 'registering-ns.
                 (forget-types-after-ns-remove-test/register-ann!))))
  (is-clj (some? (var-env/lookup-Var-nofail 'forget-types-after-ns-remove-test/foo (clj-opts))))
  (is (some-> (find-ns 'forget-types-after-ns-remove-test) ns-name remove-ns))
  (is-clj (nil? (var-env/lookup-Var-nofail 'forget-types-after-ns-remove-test/foo (clj-opts)))))

;; Two generic aliases that refer to each other through a type application. Resolving an
;; application of one forces the other's delayed type, which forces the first again. The
;; delay in typed.cljc.runtime.env-utils/delay-type* detects that re-entry ("Recursive
;; delay detected"). Scittle's delay does not, so the same cycle overflows the stack there.
(t/declare-names MutualAliasA MutualAliasB)
(t/defalias MutualAliasA (t/TFn [[x :variance :covariant]] (t/U nil (MutualAliasB x))))
(t/defalias MutualAliasB (t/TFn [[x :variance :covariant]] (t/I (MutualAliasA x) clojure.lang.Sequential)))

(deftest mutually-recursive-alias-resolve-test
  (testing "an application of a generic alias that refers back to itself through another alias resolves"
    (is (some? (typed.cljc.checker.type-ctors/fully-resolve-type
                 (typed.clj.checker.parse-unparse/parse-type
                   '(typed-test.cljc.runtime.env-utils/MutualAliasB Long)
                   (clj-opts))
                 (clj-opts))))))
