(ns ^:typed.clojure typed-test.ann.clojure.base
  (:require [clojure.test :refer [deftest is]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

;; Tests for the annotations in typed.ann.clojure.base: subtyping and
;; variance of annotated types.

(deftest persistent-queue-hierarchy-test
  ;; upcast to supertypes
  (is-tc-e (fn [] (let [s :- (t/Stack Long) clojure.lang.PersistentQueue/EMPTY] s))
           [-> (t/Stack Long)])
  (is-tc-err (fn [q :- (t/Queue t/Num)] (ann-form q (t/Stack t/Int))))
  ;; element types are tracked: a Queue of Long is not a Queue of Str
  (is-tc-err (fn [q :- (t/Queue Long)] (let [s :- (t/Queue Str) q] s))))
