;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.contract-utils-platform-specific
  "Platform-independent tests for clojure.core.typed.contract-utils-platform-specific.
  The same assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [clojure.core.typed.contract-utils-platform-specific :as plat]))

(deftest array-map-c-test
  (testing "array maps match and hash maps do not, on both platforms"
    (is ((plat/array-map-c? keyword? number?) {:a 1}))
    (is (not ((plat/array-map-c? keyword? number?) (hash-map :a 1))))
    (is (not ((plat/array-map-c? keyword? number?) (into {} (map (fn [i] [i i]) (range 20))))))
    (is (not ((plat/array-map-c? keyword? number?) [:a 1])))))

(deftest namespace-test
  (testing "namespace? accepts namespaces only"
    (is (plat/namespace? *ns*))
    (is (not (plat/namespace? 'clojure.core)))
    (is (not (plat/namespace? nil)))))

(deftest atom-test
  (testing "atom? accepts atoms only"
    (is (plat/atom? (atom 1)))
    (is (not (plat/atom? (volatile! 1))))
    (is (not (plat/atom? 1)))))
