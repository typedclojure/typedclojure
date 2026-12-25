;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed-test.clojure.lsp.start.nrepl
  (:require [clojure.test :refer [deftest is testing]]
            [babashka.fs :as fs]
            [cheshire.core :as json]
            [nrepl.server :as server]
            [typed.clojure.lsp.start.nrepl :as nrepl]))

(defn- bytes-in [^String s]
  (java.io.ByteArrayInputStream. (.getBytes s "UTF-8")))

(defn- framed [msg-map]
  (let [body (json/generate-string msg-map)]
    (str "Content-Length: " (count (.getBytes body "UTF-8")) "\r\n\r\n" body)))

(deftest read-line*-test
  (testing "reads an LF terminated line"
    (is (= "abc" (nrepl/read-line* (bytes-in "abc\ndef\n")))))
  (testing "removes a CR before the LF"
    (is (= "Content-Length: 5" (nrepl/read-line* (bytes-in "Content-Length: 5\r\n")))))
  (testing "returns the trailing text when the stream ends without LF"
    (is (= "tail" (nrepl/read-line* (bytes-in "tail")))))
  (testing "returns nil at end of stream"
    (is (nil? (nrepl/read-line* (bytes-in ""))))))

(deftest read-message-test
  (testing "parses one framed JSON message"
    (is (= {:jsonrpc "2.0" :id 1 :method "initialize" :params {}}
           (nrepl/read-message (bytes-in (framed {:jsonrpc "2.0" :id 1 :method "initialize" :params {}}))))))
  (testing "reads consecutive messages from one stream"
    (let [in (bytes-in (str (framed {:id 1 :method "a"}) (framed {:id 2 :method "b"})))]
      (is (= 1 (:id (nrepl/read-message in))))
      (is (= 2 (:id (nrepl/read-message in))))
      (is (nil? (nrepl/read-message in)))))
  (testing "round-trips multi-byte UTF-8 bodies"
    (let [msg {:id 3 :method "textDocument/didOpen" :params {:text "λ→✓"}}]
      (is (= msg (nrepl/read-message (bytes-in (framed msg)))))))
  (testing "returns nil at end of stream"
    (is (nil? (nrepl/read-message (bytes-in ""))))))

(deftest send-message!-test
  (testing "writes a framed message that read-message parses back"
    (let [out (java.io.ByteArrayOutputStream.)
          msg {:jsonrpc "2.0" :id 7 :result {:capabilities {}}}]
      (nrepl/send-message! out msg)
      (is (= msg (nrepl/read-message (bytes-in (.toString out "UTF-8"))))))))

(deftest find-nrepl-port-test
  (let [root (fs/create-temp-dir {:prefix "nrepl-port-test"})
        project (fs/create-dirs (fs/path root "project" "src" "deep"))]
    (try
      (testing "returns nil when no .nrepl-port exists above the directory"
        (is (nil? (nrepl/find-nrepl-port (str project)))))
      (testing "finds .nrepl-port in a parent directory"
        (spit (str (fs/path root "project" ".nrepl-port")) "12345")
        (is (= (str (fs/path root "project" ".nrepl-port"))
               (nrepl/find-nrepl-port (str project)))))
      (testing "prefers the nearest .nrepl-port"
        (spit (str (fs/path root "project" "src" ".nrepl-port")) "54321")
        (is (= (str (fs/path root "project" "src" ".nrepl-port"))
               (nrepl/find-nrepl-port (str project)))))
      (testing "skips an empty .nrepl-port"
        (spit (str (fs/path root "project" "src" ".nrepl-port")) "")
        (is (= (str (fs/path root "project" ".nrepl-port"))
               (nrepl/find-nrepl-port (str project)))))
      (finally
        (fs/delete-tree root)))))

(deftest eval-form!-test
  (let [srv (server/start-server :port 0 :bind "127.0.0.1")
        port (:port srv)]
    (try
      (testing "returns nil and streams output when evaluation succeeds"
        (let [out (atom [])]
          (is (nil? (nrepl/eval-form! port "(println \"hello\") (+ 1 2)" #(swap! out conj %))))
          (is (= "hello\n" (apply str @out)))))
      (testing "returns the exception message when evaluation fails"
        (is (string? (nrepl/eval-form! port "(throw (ex-info \"boom\" {}))" (fn [_])))))
      (finally
        (server/stop-server srv)))))

(deftest relay-via-nrepl!-test
  (let [srv (server/start-server :port 0 :bind "127.0.0.1")]
    (try
      (testing "echoes stdin through the loopback socket back to stdout"
        (let [in  (java.io.ByteArrayInputStream. (.getBytes "hello lsp\n" "UTF-8"))
              out (java.io.ByteArrayOutputStream.)
              ex  (nrepl/relay-via-nrepl!
                   (:port srv)
                   (fn [lsp-port]
                     (format "(with-open [s (java.net.Socket. \"127.0.0.1\" %d)] (let [i (.getInputStream s) o (.getOutputStream s)] (clojure.java.io/copy i o) (.flush o)))"
                             lsp-port))
                   in out)]
          (is (nil? ex))
          (is (= "hello lsp\n" (.toString out "UTF-8")))))
      (finally
        (server/stop-server srv)))))

