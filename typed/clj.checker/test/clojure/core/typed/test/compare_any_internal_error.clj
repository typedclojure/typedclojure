(ns ^:typed.clojure clojure.core.typed.test.compare-any-internal-error
  (:require [typed.clojure :as t]))

(t/ann f [t/Any t/Any :-> t/Any])
(defn f [start end]
  (compare start end))
