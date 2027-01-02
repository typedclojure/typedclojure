(ns typed.clj.runtime.yield.scoped
  "A label scope built on java.lang.ScopedValue (final in JDK 25).

  Only loaded on JDK 25+; `typed.clj.runtime.yield` requires it lazily and
  otherwise uses a stub. A scope is immutable and bound only while `run-with-label`
  is running, so it is not visible to threads it starts (a pool thread or a raw
  virtual thread sees nothing), unlike a dynamic var or a ThreadLocal left set.")

(set! *warn-on-reflection* true)

(defn make-label-scope
  "Returns {:run-with-label (fn [label f]), :current-label (fn [])} over a fresh
  ScopedValue, so two instances never see each other's labels."
  []
  (let [^java.lang.ScopedValue k (java.lang.ScopedValue/newInstance)]
    {:run-with-label
     (fn [label f]
       (let [out (volatile! nil)]
         (.run ^java.lang.ScopedValue$Carrier (java.lang.ScopedValue/where k label)
               (reify Runnable
                 (run [_] (vreset! out (f)))))
         @out))
     :current-label
     (fn []
       (when (.isBound k)
         (.get k)))}))
