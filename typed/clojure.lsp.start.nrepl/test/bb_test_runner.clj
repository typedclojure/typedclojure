(ns ^:typed.clojure bb-test-runner
  (:require
   [clojure.test :as t]
   [typed-test.clojure.lsp.start.nrepl]))

(defn run-tests [& _args]
  (let [{:keys [fail error]}
        (t/run-tests
         'typed-test.clojure.lsp.start.nrepl)]
    (when (or (pos? fail)
              (pos? error))
      (System/exit 1))))
