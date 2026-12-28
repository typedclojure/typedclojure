(ns ^:typed.clojure typed-test.ann.clojure.base
  (:require [clojure.test :refer [deftest is]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

(deftest persistent-queue-hierarchy-test
  (is-tc-e   (fn [q :- (t/Queue t/Nothing)] (ann-form q (t/Queue t/Int))))
  (is-tc-err (fn [q :- (t/Queue t/Int)]     (ann-form q (t/Queue t/Nothing))))
  (is-tc-e   (fn [q :- (t/Queue t/Nothing)] (ann-form q (t/Stack t/Int))))
  (is-tc-err (fn [q :- (t/Queue t/Int)]     (ann-form q (t/Stack t/Nothing))))
  (is-tc-e   (fn [q :- (t/Queue t/Nothing)] (ann-form q (t/Seqable t/Int))))
  (is-tc-err (fn [q :- (t/Queue t/Int)]     (ann-form q (t/Seqable t/Nothing)))))
