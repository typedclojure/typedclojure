;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.fold-rep-derived
  "Platform-independent tests for derived folds in typed.cljc.checker.fold-rep. The
  same assertions run on the JVM and under Scittle. The JVM-only tests, which parse
  types, are in typed-test.cljc.checker.fold-rep."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.fold-rep :as f]
            [typed.cljc.checker.type-rep :as r])
  #?(:clj (:import (typed.cljc.checker.type_rep F))))

;; a walking algorithm that counts free type variables F
(f/def-derived-fold ICountFD count-FD* [count-atom])

(f/add-fold-case
  ICountFD count-FD*
  #?(:scittle r/F :default F)
  (fn [t count-atom]
    (swap! count-atom inc)
    t))

(defn count-FD [t opts]
  (let [count-atom (atom 0)
        t' (call-count-FD* t opts {:count-atom count-atom})]
    {:t' t' :F-count @count-atom}))

(deftest derived-fold-count-test
  (testing "a single free variable is counted once and returned unchanged"
    (let [t (r/make-F 'x)
          {:keys [t' F-count]} (count-FD t {})]
      (is (= 1 F-count))
      (is (identical? t t')))))

