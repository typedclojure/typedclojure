(ns ^:typed.clojure typed-test.ann.clojure.base
  (:require [clojure.test :refer [deftest is]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

;; Tests for the annotations in typed.ann.clojure.base: subtyping and
;; variance of annotated types.

(deftest persistent-queue-hierarchy-test
  (is-tc-e (fn [s :- (t/Queue t/Nothing)] (ann-form s (t/Stack t/Int))))
  (is-tc-err (fn [q :- (t/Queue t/Int)] (ann-form q (t/Stack t/Nothing)))))
