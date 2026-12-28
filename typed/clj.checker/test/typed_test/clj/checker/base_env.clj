(ns ^:typed.clojure typed-test.clj.checker.base-env
  (:require [clojure.test :refer [deftest is]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

(deftest persistent-queue-empty-test
  (is (instance?  clojure.lang.PersistentQueue clojure.lang.PersistentQueue/EMPTY))
  (is (empty? clojure.lang.PersistentQueue/EMPTY))
  (is-tc-e clojure.lang.PersistentQueue/EMPTY (t/Queue t/Nothing)))
