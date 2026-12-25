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
    initialized                type checks
    textDocument/didOpen       type checks
    textDocument/didSave       type checks
    shutdown, exit

  Every type check publishes diagnostics for all files it found errors in,
  and clears files that had diagnostics before but none now.

  Logs go to *err*. Only framed LSP messages may go to the writer."
  (:require [clojure.string :as str]
            [typed.clojure.lsp.path :as path]
            [typed.clojure.lsp.protocol :as protocol]
            [typed.clojure.lsp.runner :as runner])
  (:import [java.io BufferedReader BufferedWriter File Reader Writer]
           [java.net URI]))

(defn- log! [& parts]
  (binding [*out* *err*]
    (apply println "typed.clojure.lsp:" parts)))

(defn- uri->path [^String uri]
  (.getPath (URI. uri)))

(defn- path->uri
  "file:///abs/path, with the path percent-encoded."
  [^String p]
  (str "file://" (.getRawPath (.toURI (File. p)))))

(defn- file->uri
  "typed.clojure reports files as paths or as file: URIs. Returns a file:/// URI."
  [^String f]
  (path->uri (if (str/starts-with? f "file:") (uri->path f) f)))

(defn- root-path [{:keys [rootUri rootPath]}]
  (if rootUri (uri->path rootUri) rootPath))

(defn new-context
  "The state one client session shares. send! writes one LSP message."
  [send!]
  {:send!                 send!
   :files-with-diagnostics (atom #{})
   :root                  (atom nil)
   :check-dirs            runner/check-dirs})

(defn- publish!
  [send! uri diagnostics]
  (send! {:jsonrpc "2.0"
          :method  "textDocument/publishDiagnostics"
          :params  {:uri uri :diagnostics diagnostics}}))

(defn- diagnostic
  "typedclojure reports 1-indexed line and column. LSP is 0-indexed."
  [{:keys [message form env]}]
  (let [line   (dec (:line env))
        column (dec (:column env))]
    {:source   "typedclojure"
     :severity 1
     :message  message
     :range    {:start {:line line :character column}
                :end   {:line line :character (+ column (count (pr-str form)))}}}))

(defn type-check-and-notify!
  "Type checks the classpath directories under the project root and publishes
  diagnostics. Returns the runner's result map."
  [{:keys [send! files-with-diagnostics root check-dirs]}]
  (let [root-dir (some-> @root)
        dirs     (if root-dir
                   (filter #(str/starts-with? % root-dir) (path/classpath-dirs))
                   [])
        {:keys [result type-errors exception] :as res} (check-dirs dirs)]
    (when (= result :exception)
      (log! "type checker threw:" (pr-str exception)))
    (doseq [uri @files-with-diagnostics]
      (publish! send! uri []))
    (reset! files-with-diagnostics #{})
    (when (= result :type-errors)
      (doseq [[file errors] (group-by (comp :file :env) type-errors)
              :let [uri (file->uri file)]]
        (swap! files-with-diagnostics conj uri)
        (publish! send! uri (map diagnostic errors))))
    res))

(defn- initialize! [{:keys [root]} params]
  (reset! root (root-path params))
  {:capabilities {:textDocumentSync {:openClose true
                                     :save      {:includeText false}}}
   :serverInfo   {:name "typedclojure"}})

(defn- handle-request
  "Returns the result for a request, or ::unknown."
  [ctx method params]
  (case method
    "initialize" (initialize! ctx params)
    "shutdown"   nil
    ::unknown))

(defn- handle-notification [ctx method _params]
  (case method
    ("initialized"
     "textDocument/didOpen"
     "textDocument/didSave") (type-check-and-notify! ctx)
    nil))

(defn serve!
  "Serves one client until it sends exit or closes its input. opts is merged
  into the context, which lets tests replace :check-dirs."
  [^Reader in ^Writer out opts]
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
            (recur)))))))
