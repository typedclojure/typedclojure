(ns typed-test.clojure.lsp
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure.lsp :as lsp]
            [typed.clojure.lsp.protocol :as protocol])
  (:import [java.io StringReader StringWriter]))

(defn- frame [msg]
  (let [w (StringWriter.)]
    (protocol/write-message w msg)
    (str w)))

(defn- read-all [s]
  (loop [acc [] in (StringReader. s)]
    (if-let [m (protocol/read-message in)]
      (recur (conj acc m) in)
      acc)))

(deftest start!-serves-initialize-then-exits
  (testing "start! with explicit streams answers requests until exit, then returns nil"
    (let [in  (StringReader. (str (frame {:jsonrpc "2.0" :id 1 :method "initialize" :params {}})
                                  (frame {:jsonrpc "2.0" :method "exit"})))
          out (StringWriter.)]
      (is (nil? (lsp/start! in out)))
      (let [msgs (read-all (str out))
            resp (first (filter #(= 1 (:id %)) msgs))]
        (is (some? resp) (str "no initialize response in " (pr-str msgs)))
        (is (contains? resp :result))
        (is (nil? (:error resp)))))))

(deftest start!-returns-nil-on-immediate-exit
  (testing "start! returns nil and writes nothing when the client sends exit straight away"
    (let [out (StringWriter.)]
      (is (nil? (lsp/start! (StringReader. (frame {:jsonrpc "2.0" :method "exit"})) out)))
      (is (= "" (str out))))))
