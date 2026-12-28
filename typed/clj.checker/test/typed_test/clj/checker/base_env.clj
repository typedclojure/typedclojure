(ns ^:typed.clojure typed-test.clj.checker.base-env
  (:require [clojure.test :refer [deftest is]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

(deftest persistent-queue-empty-test
  ;; runtime: EMPTY is empty by every measure
  (let [e clojure.lang.PersistentQueue/EMPTY]
    (is (= 0 (count e)))
    (is (empty? e))
    (is (nil? (seq e)))
    (is (nil? (peek e)))
    (is (= [] (vec e)))
    (is (= 0 (.size e)))
    (is (.isEmpty e))
    (is (not (.hasNext (.iterator e))))
    (is (= 0 (alength (.toArray e))))
    (is (= e (clojure.lang.PersistentQueue/EMPTY)))
    (is (= e (pop e)))
    (is (= e (empty e)))
    (is (= (hash e) (hash (clojure.lang.PersistentQueue/EMPTY))))
    (is (= e '()))
    (is (= '() e))
    (is (= e [])))
  ;; EMPTY is typed with no elements, so it can be used at any element type
  (is-tc-e clojure.lang.PersistentQueue/EMPTY (t/Queue t/Nothing))
  (is-tc-e (fn [] (let [q :- (t/Queue Long) clojure.lang.PersistentQueue/EMPTY] q))
           [-> (t/Queue Long)])
  ;; pop of an empty queue is an empty queue (unlike vectors, it does not throw)
  (is-tc-e (fn [] (let [q :- (t/Queue Long) (pop clojure.lang.PersistentQueue/EMPTY)] q))
           [-> (t/Queue Long)])
  (is-tc-e (pop clojure.lang.PersistentQueue/EMPTY) (t/Queue t/Nothing))
  ;; upcast to supertypes
  (is-tc-e (fn [] (let [s :- (t/Stack Long) clojure.lang.PersistentQueue/EMPTY] s))
           [-> (t/Stack Long)])
  ;; an atom annotated with an element type accepts EMPTY
  (is-tc-e (fn [] (let [a :- (t/Atom1 (t/Queue Long)) (atom clojure.lang.PersistentQueue/EMPTY)] a))
           [-> (t/Atom1 (t/Queue Long))])
  ;; element types are tracked: a Queue of Long is not a Queue of Str
  (is-tc-err (fn [q :- (t/Queue Long)] (let [s :- (t/Queue Str) q] s))))
