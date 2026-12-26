(ns ^:typed.clojure typed-example.bad-call
  (:require [typed.clojure :as t]))

(t/ann add1 [t/Int :-> t/Int])
(defn add1 [x] (inc x))

;; Type error: add1 expects an Int.
(defn bad [] (add1 :not-an-int))
