;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clojure.lsp.protocol
  "LSP wire framing over a java.io.Reader and java.io.Writer.

  Ported from lsp-playground's lsp.clj, but over characters rather than bytes:
  the REPL's stdin and stdout are a Reader and a Writer. Content-Length counts
  UTF-8 bytes, so the reader counts the UTF-8 size of each character it takes.

  Every message is a JSON object preceded by a header:
      Content-Length: 42\\r\\n
      \\r\\n
      {\"jsonrpc\":\"2.0\", ...}"
  (:require [cheshire.core :as json]
            [typed.clojure :as t])
  (:import [java.io EOFException Reader Writer]))

(t/ann cheshire.core/generate-string [t/Any :-> t/Str])
(t/ann cheshire.core/parse-string [t/Str t/Any :-> t/Any])

(set! *warn-on-reflection* true)

(t/ann read-header-line [java.io.Reader :-> (t/Nilable t/Str)])
(defn- read-header-line
  "Reads up to a newline. Returns the line without CR/LF, or nil at EOF."
  ^String [^Reader in]
  (let [sb (StringBuilder.)]
    (loop []
      (let [c (.read in)]
        (cond (= c -1) nil
              (= c 10) (str sb) ;; FIXME: is it safe to assume \r is always before?
              (= c 13) (recur)
              :else    (do (.append sb (char c)) (recur)))))))

(t/ann utf8-width [java.lang.Character :-> t/Int])
(defn- utf8-width
  "Number of bytes a char takes in UTF-8. A surrogate pair counts 2 + 2 = 4."
  [^Character ch]
  (let [n (int ch)]
    (cond (< n 0x80)                       1
          (< n 0x800)                      2
          (or (Character/isSurrogate ch))  2
          :else                            3)))

(t/ann read-body [java.io.Reader t/Int :-> t/Str])
(defn- read-body
  "Reads characters until they add up to len UTF-8 bytes."
  [^Reader in len]
  (let [sb (StringBuilder.)]
    (loop [n 0]
      (if (>= n len)
        (str sb)
        (let [c (.read in)]
          (when (= c -1)
            (throw (EOFException. "stream ended inside a message body")))
          (let [ch (char c)]
            (.append sb ch)
            (recur (+ n (int (utf8-width ch))))))))))

(t/ann read-message [java.io.Reader :-> (t/Nilable (t/Map t/Keyword t/Any))])
(defn read-message
  "Blocks until one framed message arrives. Returns it as a map with keyword keys,
  or nil at EOF."
  [^Reader in]
  (loop [len nil]
    (let [line (read-header-line in)]
      (cond
        (nil? line) nil
        (= line "") (if len
                      (json/parse-string (read-body in len) true)
                      (recur nil))
        (.startsWith line "Content-Length:")
        (recur (Long/parseLong (.trim (subs line (count "Content-Length:")))))
        :else (recur len)))))

(t/ann write-message [java.io.Writer (t/Map t/Keyword t/Any) :-> nil])
(defn write-message
  "Frames and writes one message, then flushes. Callers sharing a writer must lock around it."
  [^Writer out msg]
  (let [body (json/generate-string msg)
        n    (alength (.getBytes ^String body "UTF-8"))]
    (.write out (str "Content-Length: " n "\r\n\r\n"))
    (.write out ^String body)
    (.flush out)))
