(ns ^:typed.clojure typed-test.clojure.lsp.protocol-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure.lsp.protocol :as protocol])
  (:import [java.io StringReader StringWriter]))

(defn- frame [msg]
  (let [w (StringWriter.)]
    (protocol/write-message w msg)
    (str w)))

(deftest write-message-counts-utf8-bytes
  (testing "Content-Length is the UTF-8 byte count, not the char count"
    (let [s (frame {:jsonrpc "2.0" :method "x" :params {:text "é😀"}})
          [header body] (str/split s #"\r\n\r\n" 2)
          n (Long/parseLong (subs header (count "Content-Length: ")))]
      (is (= n (count (.getBytes ^String body "UTF-8"))))
      (is (not= n (count body))))))

(deftest round-trip
  (let [msgs [{:jsonrpc "2.0" :id 1 :method "initialize" :params {:rootUri "file:///a"}}
              {:jsonrpc "2.0" :method "textDocument/didOpen"
               :params {:textDocument {:uri "file:///a/b.clj" :text "héllo 😀\nworld"}}}]
        in   (StringReader. (apply str (map frame msgs)))]
    (is (= msgs [(protocol/read-message in) (protocol/read-message in)]))
    (is (nil? (protocol/read-message in)) "nil at EOF")))

(deftest read-ignores-unknown-headers
  (let [in (StringReader. "Content-Type: x\r\nContent-Length: 2\r\n\r\n{}")]
    (is (= {} (protocol/read-message in)))))
