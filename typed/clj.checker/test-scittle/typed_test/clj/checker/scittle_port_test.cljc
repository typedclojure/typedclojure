;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.clj.checker.scittle-port-test
  "Checks the Scittle behaviour that the typed.clj.checker port relies on.
  Run with script/test-scittle in typed/clj.checker."
  (:require [scittle.testing :refer [deftest is testing]]))

;; typed.cljc.checker.type-rep builds its types with `u/def-type`, which emits
;; deftype and defprotocol, and its predicates test membership in a protocol.
;; The JVM version tests `instance?` against a generated interface, which
;; Scittle does not have. These checks cover the replacement.

(defprotocol ScittlePortTCType
  (-port-marker [this]))

(deftype ScittlePortType [x]
  ScittlePortTCType
  (-port-marker [_] x))

(defrecord ScittlePortRecord [y])

(deftest protocol-satisfies-test
  (testing "a deftype that implements a protocol satisfies it"
    (is (satisfies? ScittlePortTCType (ScittlePortType. 1))))
  (testing "a plain value does not satisfy it"
    (is (not (satisfies? ScittlePortTCType 1)))))

(deftest protocol-dispatch-test
  (is (= 1 (-port-marker (ScittlePortType. 1)))))

(deftest record-test
  (testing "defrecord values are records and instances of their own type"
    (is (record? (ScittlePortRecord. 2)))
    (is (instance? ScittlePortRecord (ScittlePortRecord. 2)))))
