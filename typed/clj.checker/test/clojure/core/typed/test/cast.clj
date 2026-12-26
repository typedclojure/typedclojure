(ns ^:typed.clojure clojure.core.typed.test.cast
  (:refer-clojure :exclude [cast])
  (:require 
    [typed.clj.checker.test-utils :refer :all]
    [clojure.test :refer :all]
    [clojure.core.typed :as t])
  (:import [clojure.lang ExceptionInfo]))

(deftest typed-cast-test
  (is-tc-e (cast t/Int 1) t/Int)
  (is-tc-err #(cast t/Int (inc 'a)))
  (is-tc-e (cast [t/Int -> t/Int] identity) [t/Int -> t/Int])
  (is-tc-e (cast '{:a t/Int} {:a 1}) '{:a t/Int})
  (is-tc-e #(cast t/Int nil) [:-> t/Int])
  ;; runtime errors
  (is (:blame (ex-data (try (eval `(t/cast t/Int nil))
                            nil
                            (catch ExceptionInfo e e)))))
  (is (:blame (ex-data (try (eval `(t/cast '{:a t/Int} {:a nil}))
                            nil
                            (catch ExceptionInfo e e)))))
  (is (:blame (ex-data (try (eval `((:a (t/cast '{:a [t/Int :-> t/Int]} {:a str})) 1))
                            nil
                            (catch ExceptionInfo e e))))))
