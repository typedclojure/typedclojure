(ns ^:typed.clojure typed-test.clojure.lsp.bad-call (:require [typed.clojure :as t]))
(t/ann add1 [t/Int :-> t/Int])
(defn add1 [x] (inc x))
(defn bad [] (add1 :not-an-int))
