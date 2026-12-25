;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.clojure.lsp.connect.nrepl
  (:require [clojure.test :refer [deftest is testing]]
            [babashka.fs :as fs]
            [cheshire.core :as json]
            [typed.clojure.lsp.connect.nrepl :as nrepl]))

;; Private helpers are exercised through their vars.
(def ^:private read-line* @#'nrepl/read-line*)
(def ^:private read-message @#'nrepl/read-message)
(def ^:private send-message! @#'nrepl/send-message!)
(def ^:private find-nrepl-port @#'nrepl/find-nrepl-port)

(defn- bytes-in [^String s]
  (java.io.ByteArrayInputStream. (.getBytes s "UTF-8")))

(defn- framed [msg-map]
  (let [body (json/generate-string msg-map)]
    (str "Content-Length: " (count (.getBytes body "UTF-8")) "\r\n\r\n" body)))

(deftest read-line*-test
  (testing "reads an LF terminated line"
    (is (= "abc" (read-line* (bytes-in "abc\ndef\n")))))
  (testing "removes a CR before the LF"
    (is (= "Content-Length: 5" (read-line* (bytes-in "Content-Length: 5\r\n")))))
  (testing "returns the trailing text when the stream ends without LF"
    (is (= "tail" (read-line* (bytes-in "tail")))))
  (testing "returns nil at end of stream"
    (is (nil? (read-line* (bytes-in ""))))))

(deftest read-message-test
  (testing "parses one framed JSON message"
    (is (= {:jsonrpc "2.0" :id 1 :method "initialize" :params {}}
           (read-message (bytes-in (framed {:jsonrpc "2.0" :id 1 :method "initialize" :params {}}))))))
  (testing "reads consecutive messages from one stream"
    (let [in (bytes-in (str (framed {:id 1 :method "a"}) (framed {:id 2 :method "b"})))]
      (is (= 1 (:id (read-message in))))
      (is (= 2 (:id (read-message in))))
      (is (nil? (read-message in)))))
  (testing "round-trips multi-byte UTF-8 bodies"
    (let [msg {:id 3 :method "textDocument/didOpen" :params {:text "λ→✓"}}]
      (is (= msg (read-message (bytes-in (framed msg)))))))
  (testing "returns nil at end of stream"
    (is (nil? (read-message (bytes-in ""))))))

(deftest send-message!-test
  (testing "writes a framed message that read-message parses back"
    (let [out (java.io.ByteArrayOutputStream.)
          msg {:jsonrpc "2.0" :id 7 :result {:capabilities {}}}]
      (send-message! out msg)
      (is (= msg (read-message (bytes-in (.toString out "UTF-8"))))))))

(deftest find-nrepl-port-test
  (let [root (fs/create-temp-dir {:prefix "nrepl-port-test"})
        project (fs/create-dirs (fs/path root "project" "src" "deep"))]
    (try
      (testing "returns nil when no .nrepl-port exists above the directory"
        (is (nil? (find-nrepl-port (str project)))))
      (testing "finds .nrepl-port in a parent directory"
        (spit (str (fs/path root "project" ".nrepl-port")) "12345")
        (is (= (str (fs/path root "project" ".nrepl-port"))
               (find-nrepl-port (str project)))))
      (testing "prefers the nearest .nrepl-port"
        (spit (str (fs/path root "project" "src" ".nrepl-port")) "54321")
        (is (= (str (fs/path root "project" "src" ".nrepl-port"))
               (find-nrepl-port (str project)))))
      (testing "skips an empty .nrepl-port"
        (spit (str (fs/path root "project" "src" ".nrepl-port")) "")
        (is (= (str (fs/path root "project" ".nrepl-port"))
               (find-nrepl-port (str project)))))
      (finally
        (fs/delete-tree root)))))
