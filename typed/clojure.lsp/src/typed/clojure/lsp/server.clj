;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clojure.lsp.server
  "The Typed Clojure language server. Speaks LSP over a Reader and Writer.

  Supported, ported from typedclojure-lsp:
    initialize                 records the project root
    textDocument/didOpen       type checks the opened file
    textDocument/didSave       type checks the saved file
    shutdown, exit

  Each check type checks only the namespace in that file. It publishes the file's
  diagnostics (an empty list clears them), plus any other file the check reported errors in.

  Logs go to *err*. Only framed LSP messages may go to the writer."
  (:require [clojure.string :as str]
            [typed.clojure :as t]
            [typed.clojure.lsp.protocol :as protocol]
            [typed.clojure.lsp.runner :as runner])
  (:import [java.io BufferedReader BufferedWriter File Reader Writer]
           [java.net URI]))

(t/ann log! [t/Any * :-> t/Any])
(defn- log! [& parts]
  (binding [*out* *err*]
    (t/tc-ignore (apply println "typed.clojure.lsp:" parts))))

(t/ann uri->path [t/Str :-> t/Any])
(defn- uri->path [^String uri]
  (t/tc-ignore (.getPath (URI. uri))))

(t/ann path->uri [t/Str :-> t/Any])
(defn- path->uri
  "file:///abs/path, with the path percent-encoded."
  [^String p]
  (t/tc-ignore (str "file://" (.getRawPath (.toURI (File. p))))))

(t/ann file->uri [t/Str :-> t/Any])
(defn- file->uri
  "typed.clojure reports files as paths or as file: URIs. Returns a file:/// URI."
  [^String f]
  (t/tc-ignore (path->uri (if (str/starts-with? f "file:") (uri->path f) f))))

(t/ann root-path [t/Any :-> t/Any])
(defn- root-path [params]
  (t/tc-ignore
    (let [{:keys [rootUri rootPath]} params]
      (if rootUri (uri->path rootUri) rootPath))))

(t/ann new-context [[t/Any :-> t/Any] :-> (t/Map t/Keyword t/Any)])
(defn new-context
  "The state one client session shares. send! writes one LSP message."
  [send!]
  {:send!                 send!
   :files-with-diagnostics (atom #{})
   :root                  (atom nil)
   :check-file            runner/check-file})

(t/ann publish! [[t/Any :-> t/Any] t/Str t/Any :-> t/Any])
(defn- publish!
  [send! uri diagnostics]
  (send! {:jsonrpc "2.0"
          :method  "textDocument/publishDiagnostics"
          :params  {:uri uri :diagnostics diagnostics}}))

(t/ann diagnostic [t/Any :-> t/Any])
(defn- diagnostic
  "typedclojure reports 1-indexed line and column. LSP is 0-indexed."
  [error]
  (t/tc-ignore
    (let [{:keys [message form env]} error
          line   (dec (:line env))
          column (dec (:column env))]
      {:source   "typedclojure"
       :severity 1
       :message  message
       :range    {:start {:line line :character column}
                  :end   {:line line :character (+ column (count (pr-str form)))}}})))

(t/ann type-check-and-notify! [(t/Map t/Keyword t/Any) t/Str :-> t/Any])
(defn type-check-and-notify!
  "Type checks the namespace in the file at uri and publishes diagnostics for the
  checked file and for any other file the check reported errors in. Files reported
  earlier and not touched by this check keep their diagnostics. Returns the runner's result map."
  [ctx uri]
  (t/tc-ignore
    (let [{:keys [send! files-with-diagnostics check-file]} ctx
          checked-uri (file->uri (uri->path uri))
          {:keys [result type-errors exception] :as res} (check-file (uri->path uri))]
      (when (= result :exception)
        (log! "type checker threw:" (pr-str exception)))
      (let [by-uri  (when (= result :type-errors)
                      (group-by (comp file->uri :file :env) type-errors))
            touched (conj (set (keys by-uri)) checked-uri)]
        (doseq [u touched
                :let [errors (get by-uri u [])]]
          (publish! send! u (map diagnostic errors))
          (if (seq errors)
            (swap! files-with-diagnostics conj u)
            (swap! files-with-diagnostics disj u))))
      res)))

(t/ann initialize! [(t/Map t/Keyword t/Any) t/Any :-> t/Any])
(defn- initialize! [ctx params]
  (t/tc-ignore
    (reset! (:root ctx) (root-path params))
    {:capabilities {:textDocumentSync {:openClose true
                                       :save      {:includeText false}}}
     :serverInfo   {:name "typedclojure"}}))

(t/ann handle-request [(t/Map t/Keyword t/Any) t/Str (t/Map t/Keyword t/Any) :-> t/Any])
(defn- handle-request
  "Returns the result for a request, or ::unknown."
  [ctx method params]
  (t/tc-ignore
    (case method
      "initialize" (initialize! ctx params)
      "shutdown"   nil
      ::unknown)))

(t/ann handle-notification [(t/Map t/Keyword t/Any) t/Str (t/Map t/Keyword t/Any) :-> t/Any])
(defn- handle-notification [ctx method params]
  (t/tc-ignore
    (case method
      ("textDocument/didOpen"
       "textDocument/didSave") (type-check-and-notify! ctx (get-in params [:textDocument :uri]))
      nil)))

(t/ann serve! [java.io.Reader java.io.Writer (t/Map t/Keyword t/Any) :-> t/Any])
(defn serve!
  "Serves one client until it sends exit or closes its input. opts is merged
  into the context, which lets tests replace :check-file."
  [^Reader in ^Writer out opts]
  (t/tc-ignore
   (let [lock (Object.)
        send! (fn [msg] (locking lock (protocol/write-message out msg)))
        ctx   (merge (new-context send!) opts)]
    (loop []
      (when-let [{:keys [id method params]} (protocol/read-message in)]
        (cond
          (= method "exit") nil

          id
          (let [result (try
                         (handle-request ctx method params)
                         (catch Throwable e
                           (log! "request failed:" method (.getMessage e))
                           ::failed))]
            (send! (cond
                     (= result ::unknown)
                     {:jsonrpc "2.0" :id id
                      :error {:code -32601 :message (str "method not found: " method)}}

                     (= result ::failed)
                     {:jsonrpc "2.0" :id id
                      :error {:code -32603 :message (str method " failed")}}

                     :else
                     {:jsonrpc "2.0" :id id :result result}))
            (recur))

          :else
          (do
            (try
              (handle-notification ctx method params)
              (catch Throwable e
                (log! "notification failed:" method (.getMessage e))))
            (recur))))))))
