;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

;; Editor entry point for typed.clojure.lsp, run by the .typedclojure-lsp/start script via the :typedclojure-lsp babashka task.
;; The editor speaks LSP on this process's stdin and stdout, so nothing here may print
;; to stdout except framed LSP messages. Logs and evaluation output go to stderr.
;;
;; 1. Search for .nrepl-port in the working directory and its parents (as Conjure does).
;; 2. Found: evaluate typed.clojure.lsp/start! in that nREPL. The evaluated code connects back
;;    to a loopback socket that we open, and relays stdin into it and its output to stdout.
;; 3. Not found: answer the editor's first request with an error that names the directory
;;    where .nrepl-port was expected.
(ns ^:typed.clojure typed.clojure.lsp.start.nrepl
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [nrepl.core :as nrepl])
  (:import [java.io Closeable InputStream OutputStream]
           [java.net InetAddress ServerSocket Socket SocketTimeoutException]))

(set! *warn-on-reflection* true)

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
  [^InputStream in]
  (let [sb (StringBuilder.)]
    (loop []
      (let [c (.read in)]
        (cond (= c -1) (when (pos? (.length sb)) (str sb))
              (= c (int \newline)) (str/replace (str sb) #"\r$" "")
              :else (do (.append sb (char c)) (recur)))))))

(defn read-message
  "Reads one Content-Length framed JSON message. nil at EOF."
  [^InputStream in]
  (loop [len nil]
    (when-some [line (read-line* in)]
      (cond
        (str/starts-with? line "Content-Length:")
        (recur (parse-long (str/trim (subs line (count "Content-Length:")))))

        (and (= line "") len)
        (json/parse-string (String. (.readNBytes in (int len)) "UTF-8") true)

        :else (recur len)))))

(defn send-message!
  "Writes one framed message to out and flushes."
  [^OutputStream out msg]
  (let [body (.getBytes (json/generate-string msg) "UTF-8")]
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
    (binding [*out* *err*]
      (println text))
    ;; Read the client's first request so we can answer it. An error response to
    ;; initialize is what makes editors report that the server failed to start.
    (when-let [req (read-message System/in)]
      (send-message! System/out {:jsonrpc "2.0" :method "window/showMessage"
                                 :params {:type 1 :message text}})
      (when (some? (:id req))
        (send-message! System/out {:jsonrpc "2.0" :id (:id req)
                                   :error {:code -32603 :message text}})))
    1))

(defn eval-form!
  "Evaluates the Clojure source text code in a new session of the nREPL listening on port.
  Calls (on-output text) for each chunk of :out and :err text. Returns the exception message
  if evaluation failed, or nil."
  [port ^String code on-output]
  (let [transport (nrepl/connect :port port)]
    (try
      (let [client    (nrepl/client transport Long/MAX_VALUE)
            session   (nrepl/new-session client)
            ;; Ends at the "done" status, so this returns once the evaluation finishes.
            responses (nrepl/message client {:op "eval" :code code :session session})]
        (reduce (fn [ex-msg resp]
                  (when-let [text (or (:out resp) (:err resp))]
                    (on-output text))
                  (or (:ex resp) ex-msg))
                nil
                responses))
      (finally
        (.close ^Closeable transport)))))

(defn relay-via-nrepl!
  "Evaluates (make-code lsp-port) in the nREPL at nrepl-port. The evaluated code must connect
  to 127.0.0.1:lsp-port, which this function accepts on a loopback socket. make-code returns
  the source text. Copies in to the connection, closing it when in ends, and copies the
  connection's output to out until the server closes it. Evaluation output goes to stderr.
  Returns the evaluation's exception message, or nil."
  [nrepl-port make-code ^InputStream in ^OutputStream out]
  (with-open [^ServerSocket server (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
    (.setSoTimeout server 30000)
    (let [evaluation (future (eval-form! nrepl-port (make-code (.getLocalPort server))
                                         (fn [text] (binding [*out* *err*] (print text) (flush)))))
          ^Socket conn (try (.accept server)
                          (catch SocketTimeoutException _ nil))]
      (if-not conn
        (or @evaluation "typed.clojure.lsp: the server did not connect back in time")
        (with-open [^Socket conn conn]
          ;; Editor stdin -> server input. Shutting down our output ends the server's input.
          (future (let [buf (byte-array 8192)]
                    (loop []
                      (let [n (.read in buf)]
                        (if (pos? n)
                          (do (.write (.getOutputStream conn) buf 0 n)
                              (.flush (.getOutputStream conn))
                              (recur))
                          (.shutdownOutput conn))))))
          ;; Server output -> editor stdout. Flush after every chunk so replies are not held back.
          (let [src (.getInputStream conn)
                buf (byte-array 8192)]
            (loop []
              (let [n (.read src buf)]
                (when (pos? n)
                  (.write out buf 0 n)
                  (.flush out)
                  (recur)))))
          @evaluation)))))

(defn serve-via-nrepl!
  "Runs typed.clojure.lsp/start! in the nREPL at port-file, with the LSP transport on a
  loopback socket, and relays this process's stdio to it until the server exits."
  [port-file]
  (let [port   (parse-long (str/trim (slurp port-file)))
        ex-msg (relay-via-nrepl!
                 port
                 (fn [lsp-port]
                   ;; runs on JVM running typed.clojure.lsp
                   (pr-str
                    `(clojure.core/with-open [s# (java.net.Socket. "127.0.0.1" ~lsp-port)]
                       ((clojure.core/requiring-resolve 'typed.clojure.lsp/start!)
                        ((clojure.core/requiring-resolve 'clojure.java.io/reader) (.getInputStream s#))
                        ((clojure.core/requiring-resolve 'clojure.java.io/writer) (.getOutputStream s#))))))
                 System/in
                 System/out)]
    (when ex-msg
      (binding [*out* *err*]
        (println "typed.clojure.lsp: evaluation failed:" ex-msg)))
    (if ex-msg 1 0)))

(defn start! []
  (if-let [port-file (find-nrepl-port (System/getProperty "user.dir"))]
    (serve-via-nrepl! port-file)
    (fail-without-port!)))

(defn -main [& _] (System/exit (start!)))
