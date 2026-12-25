;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; Editor entry point for typed.clojure.lsp, run by bin/typedclojure-lsp and the :typedclojure-lsp task via babashka.
;; The editor speaks LSP on this process's stdin and stdout, so nothing here may print
;; to stdout except framed LSP messages. Logs and `bb repl` output go to stderr.
;;
;; 1. Search for .nrepl-port in the working directory and its parents (as Conjure does).
;; 2. Found: ask that nREPL to run typed.clojure.lsp/start! with two named pipes, and
;;    relay this process's stdin into the input pipe and the output pipe to stdout.
;; 3. Not found: answer the editor's first request with an error that names the directory
;;    where .nrepl-port was expected.
;;
;; Why pipes: `bb repl --connect` buffers responses until its stdin closes, so the editor
;; never got an `initialize` reply. Named pipes let the JVM read and write as data arrives.
(ns typed.clojure.lsp.start.nrepl
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn find-nrepl-port
  "Path of the nearest .nrepl-port in dir or one of its parents, or nil."
  [dir]
  (loop [d (fs/absolutize dir)]
    (let [f (fs/path d ".nrepl-port")]
      (cond (and (fs/exists? f) (pos? (fs/size f))) (str f)
            (nil? (fs/parent d)) nil
            :else (recur (fs/parent d))))))

(defn read-line*
  "Reads one line terminated by LF (CR removed) from in. nil at EOF."
  [^java.io.InputStream in]
  (let [sb (StringBuilder.)]
    (loop []
      (let [c (.read in)]
        (cond (= c -1) (when (pos? (.length sb)) (str sb))
              (= c (int \newline)) (str/replace (str sb) #"\r$" "")
              :else (do (.append sb (char c)) (recur)))))))

(defn read-message
  "Reads one Content-Length framed JSON message. nil at EOF."
  [^java.io.InputStream in]
  (loop [len nil]
    (let [line (read-line* in)]
      (cond (nil? line) nil
            (str/starts-with? line "Content-Length:")
            (recur (parse-long (str/trim (subs line (count "Content-Length:")))))

            (and (= line "") len)
            (json/parse-string (String. (.readNBytes in (int len)) "UTF-8") true)

            :else (recur len)))))

(defn send-message!
  "Writes one framed message to out and flushes."
  [^java.io.OutputStream out msg]
  (let [body ^bytes (.getBytes (json/generate-string msg) "UTF-8")]
    (.write out (.getBytes (str "Content-Length: " (alength body) "\r\n\r\n") "UTF-8"))
    (.write out body)
    (.flush out)))

(defn fail-without-port!
  "Tells the editor why the server cannot start, then exits with status 1."
  []
  (let [expected (str (fs/path (System/getProperty "user.dir") ".nrepl-port"))
        text (str "typed.clojure.lsp: no .nrepl-port found. Expected it at " expected
                  " (searched that directory and its parents). Start a REPL in your project"
                  " (for example: clojure -M:nREPL) and restart the language server.")]
    (binding [*out* *err*] (println text))
    ;; Read the client's first request so we can answer it. An error response to
    ;; initialize is what makes editors report that the server failed to start.
    (when-let [req (read-message System/in)]
      (send-message! System/out {:jsonrpc "2.0" :method "window/showMessage"
                                 :params {:type 1 :message text}})
      (when (some? (:id req))
        (send-message! System/out {:jsonrpc "2.0" :id (:id req)
                                   :error {:code -32603 :message text}})))
    (System/exit 1)))

(defn serve-via-nrepl!
  "Runs typed.clojure.lsp/start! in the nREPL at port-file, with the LSP transport on
  two named pipes, and relays this process's stdio to them until the server exits."
  [port-file]
  (let [dir      (fs/create-temp-dir {:prefix "typedclojure-lsp"})
        in-path  (str (fs/path dir "in"))
        out-path (str (fs/path dir "out"))
        port     (str/trim (slurp port-file))
        form     (format "((requiring-resolve 'typed.clojure.lsp/start!) (clojure.java.io/reader %s) (clojure.java.io/writer %s))"
                         (pr-str in-path) (pr-str out-path))]
    (p/shell "mkfifo" in-path out-path)
    ;; `bb repl` evaluates the form and waits. Its output goes to stderr, never to stdout.
    (let [proc (.start (doto (ProcessBuilder. ^java.util.List ["bb" "repl" "--connect" port "-e" form])
                         (.redirectErrorStream true)))]
      (future (io/copy (.getInputStream proc) System/err))
      (.close (.getOutputStream proc))
      ;; Editor stdin -> server input. Closing it ends the server's input.
      (future (with-open [o (java.io.FileOutputStream. in-path)]
                (let [buf (byte-array 8192)]
                  (loop []
                    (let [n (.read System/in buf)]
                      (when (pos? n)
                        (.write o buf 0 n)
                        (.flush o)
                        (recur)))))))
      ;; Server output -> editor stdout. Returns when the server closes its output.
      ;; Flush after every chunk: io/copy flushes only at the end, so the editor would
      ;; wait for the server to finish before seeing any reply.
      (with-open [o (java.io.FileInputStream. out-path)]
        (let [buf (byte-array 8192)]
          (loop []
            (let [n (.read o buf)]
              (when (pos? n)
                (.write System/out buf 0 n)
                (.flush System/out)
                (recur))))))
      (.destroy proc)
      (fs/delete-tree dir)
      (System/exit 0))))

(defn -main [& _]
  (if-let [port-file (find-nrepl-port (System/getProperty "user.dir"))]
    (serve-via-nrepl! port-file)
    (fail-without-port!)))
