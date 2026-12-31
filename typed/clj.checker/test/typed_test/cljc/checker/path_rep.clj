;; TODO port to scittle and merge with typed-test.cljc.checker.path-rep-predicates
(ns ^:typed.clojure typed-test.cljc.checker.path-rep
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clj.checker.test-utils :refer [is-tc-e]]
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


(deftest SeqPE-test
  (is-tc-e (let [a nil]
             (if (seq a)
               (inc :unreachable)
               (inc 1))))
  (is-tc-e nil (t/SeqOn nil))
  (is-tc-e (seq nil) (t/SeqOn nil))
  (is-tc-e (fn [seq :- (t/All [[x :< (t/Seqable t/Any)]]
                              [x :-> (t/SeqOn x) :object {:id 0 :path [Seq]}])]
             (let [a nil
                   test (seq a)]
               (clojure.core.typed/print-env "test")
               (if test
                 (inc :unreachable)
                 (inc 1)))))
  (is-tc-e (fn [seq :- (t/All [[x :< (t/Seqable t/Any)]]
                              [x :-> (t/SeqOn x) :object {:id 0 :path [Seq]}])]
             (let [a [1 2 3]
                   test (seq a)]
               (clojure.core.typed/print-env "test")
               (if test
                 (inc 1)
                 (inc :unreachable))))))
