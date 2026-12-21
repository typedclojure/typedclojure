(ns ^:typed.clojure internal-error.main
  (:require [typed.clojure :as t]))

(t/ann f [t/Any t/Any :-> t/Any])
(defn f [start end]
  (compare start end))
