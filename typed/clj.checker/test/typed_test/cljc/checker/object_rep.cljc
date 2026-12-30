;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.object-rep
  "Platform-independent tests for typed.cljc.checker.object-rep. The same
  assertions run on the JVM and under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.object-rep :as or]))

(deftest robject-predicate-test
  (testing "the object constructors produce RObjects"
    (is (or/RObject? or/-empty))
    (is (or/RObject? (or/-path nil 'x)))
    (is (or/RObject? (or/make-Lexical 0 1)))
    (is (or/RObject? (or/-id-path (quote x)))))
  (testing "values that are not RObjects are not"
    (is (not (or/RObject? 1)))
    (is (not (or/RObject? nil)))))

(deftest infer-obj-test
  (testing "only the metadata-tagged empty object is an inference object"
    (is (or/infer-obj? or/-infer-obj))
    (is (not (or/infer-obj? or/-empty)))))

(deftest lexical-test
  (testing "make-Lexical builds a Lexical from a depth and an index"
    (is (or/Lexical? (or/make-Lexical 0 1)))
    (is (not (or/Lexical? (or/-path nil 'x))))))

(deftest path-test
  (testing "last-path-elem returns the final element of a path"
    (is (nil? (or/last-path-elem (or/-path nil 'x)))))
  (testing "without-final-elem removes the final element"
    (is (or/Path? (or/without-final-elem (or/-path nil 'x))))))
