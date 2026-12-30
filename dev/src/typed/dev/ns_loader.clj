(ns typed.dev.ns-loader
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File PushbackReader]
           [java.util.concurrent CompletableFuture ConcurrentHashMap ExecutionException Semaphore]))

(defn ns-form
  "The `ns` form at the start of file `f`, read without evaluation, or nil.
  Reader conditionals are resolved for :clj. Returns nil if the file cannot be read."
  [^File f]
  (try
    (with-open [rdr (PushbackReader. (io/reader f))]
      (binding [*read-eval* false]
        (let [form (read {:eof nil :read-cond :allow :features #{:clj}} rdr)]
          (when (and (seq? form) (= 'ns (first form)))
            form))))
    (catch Exception _ nil)))
