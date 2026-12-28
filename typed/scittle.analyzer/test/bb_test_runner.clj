(ns ^:typed.clojure bb-test-runner
  (:require
   [clojure.test :as t]
   [typed-test.scittle.analyzer]))

(defn run-tests [& _args]
  (let [{:keys [fail error]}
        (t/run-tests
         'typed-test.scittle.analyzer)]
    (when (or (pos? fail)
              (pos? error))
      (System/exit 1))))
