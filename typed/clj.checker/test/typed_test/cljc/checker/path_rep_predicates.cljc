;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; TODO merge with typed-test.cljc.checker.path-rep after it supports :scittle
(ns typed-test.cljc.checker.path-rep-predicates
  "Platform-independent tests for typed.cljc.checker.path-rep: the path element
  types, their constructors and the PathElem? predicate. The same assertions run
  on the JVM and under Scittle. The JVM-only tests of path expressions are in
  typed-test.cljc.checker.path-rep."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.path-rep :as pr]))

(deftest path-elem-predicate-test
  (testing "constructed path elements satisfy PathElem?"
    (is (pr/PathElem? (pr/NthPE-maker 0)))
    (is (pr/PathElem? (pr/NextPE-maker)))
    (is (pr/PathElem? (pr/ClassPE-maker)))
    (is (pr/PathElem? (pr/CountPE-maker)))
    (is (pr/PathElem? (pr/KeysPE-maker)))
    (is (pr/PathElem? (pr/ValsPE-maker)))
    (is (pr/PathElem? (pr/KeywordPE-maker)))
    (is (pr/PathElem? (pr/SeqPE-maker)))
    (is (pr/PathElem? (pr/-kpe :a))))
  (testing "values that are not path elements do not satisfy PathElem?"
    (is (not (pr/PathElem? 1)))
    (is (not (pr/PathElem? nil)))
    (is (not (pr/PathElem? :a)))))

(deftest path-elems-test
  (testing "nil and sequences of path elements are path elems"
    (is (pr/path-elems? nil))
    (is (pr/path-elems? [(pr/NextPE-maker) (pr/-kpe :a)])))
  (testing "a sequence with a non path element is not"
    (is (not (pr/path-elems? [(pr/NextPE-maker) 1])))))
