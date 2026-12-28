(ns ^:typed.clojure clojure.core.typed.test.polydots-any-error
  (:require [typed.clojure :as t]))

(t/ann f (t/All [x b :..]
           (t/IFn [[x :-> t/Any] (t/Coll x) :-> t/Bool]
                  [[x :-> t/Any] (t/Seqable x) :-> t/Bool]
                  [[b :.. b :-> t/Any] t/Any t/Any b :.. b :-> t/Bool])))
(defn f [& args] (boolean (seq args)))

(t/ann call-f [t/Any -> t/Bool])
(defn call-f [dom]
  (f (fn [x] x) dom))
