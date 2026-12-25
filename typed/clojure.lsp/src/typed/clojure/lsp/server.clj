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
    textDocument/didOpen       keeps the document's text and type checks the opened file
    textDocument/didChange     keeps the document's text up to date, and type checks the
                               top-level form each edit touched
    textDocument/didSave       type checks the saved file
    textDocument/didClose      forgets the document and cancels its form checks
    shutdown, exit

  Each file check type checks only the namespace in that file. It publishes the file's
  diagnostics (an empty list clears them), plus any other file the check reported errors in.

  Each edit check type checks one top-level form, with check-form-info. A new check of a form
  cancels the check of that form that is still running. A check runs on virtual threads, and
  cancelling it shuts down its thread pool, which interrupts the check. A check's result is
  published only if it is still the current check of its form.

  Logs go to *err*. Only framed LSP messages may go to the writer."
  (:require [clojure.string :as str]
            [typed.clojure :as t]
            [typed.clojure.lsp.forms :as forms]
            [typed.clojure.lsp.protocol :as protocol]
            [typed.clojure.lsp.runner :as runner])
  (:import [java.io BufferedReader BufferedWriter File Reader Writer]
           [java.net URI]
           [java.util.concurrent Callable ExecutorService Executors Future]))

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

(t/ann canonical-uri [t/Str :-> t/Any])
(defn- canonical-uri
  "The file:/// URI that keys a document's state, whatever form the client sent."
  [uri]
  (t/tc-ignore (file->uri (uri->path uri))))

(t/ann root-path [t/Any :-> t/Any])
(defn- root-path [params]
  (t/tc-ignore
    (let [{:keys [rootUri rootPath]} params]
      (if rootUri (uri->path rootUri) rootPath))))

(t/ann new-context [[t/Any :-> t/Any] :-> (t/Map t/Keyword t/Any)])
(defn new-context
  "The state one client session shares. send! writes one LSP message.

  :lock guards :pending, :form-diagnostics and the publishing of diagnostics, so that a check
  that finishes cannot publish over a newer check or a whole-file check.
  :documents         canonical uri -> the document's text
  :form-diagnostics  canonical uri -> {form-key {:range [start end] :diagnostics [...]}}
  :pending           [canonical uri, form-key] -> {:token :pool :future}, for each running form check
  :file-checks       canonical uri -> {:token :future}, for each running whole-file check
  :file-executor     runs the whole-file checks, one at a time, so they do not block the reader"
  [send!]
  {:send!                  send!
   :lock                   (Object.)
   :files-with-diagnostics (atom #{})
   :root                   (atom nil)
   :documents              (atom {})
   :form-diagnostics       (atom {})
   :pending                (atom {})
   :file-checks            (atom {})
   :file-executor          (Executors/newSingleThreadExecutor)
   :check-file             runner/check-file
   :check-form             runner/check-form})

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
          line   (dec (or (:line env) 1))
          column (dec (or (:column env) 1))]
      {:source   "typedclojure"
       :severity 1
       :message  message
       :range    {:start {:line line :character column}
                  :end   {:line line :character (+ column (count (pr-str form)))}}})))

(t/ann exception-error [t/Any :-> t/Any])
(defn- exception-error
  "An exception that stopped a check, as an error map for diagnostic, so it is reported in
  the editor. The message is that of the innermost cause, which names the problem: a
  compile error wraps it. The position is the first :line and :column (or the compiler's
  :clojure.error/line and :clojure.error/column) found in the cause chain. Without a
  position, the diagnostic is at line 1."
  [e]
  (t/tc-ignore
    (let [chain    (take-while some? (iterate #(.getCause ^Throwable %) e))
          position (some (fn [^Throwable t]
                           (let [d (ex-data t)]
                             (when (or (:line d) (:clojure.error/line d)) d)))
                         chain)]
      {:message (or (ex-message (last chain)) (str e))
       :form    nil
       :env     {:line   (or (:line position) (:clojure.error/line position))
                 :column (or (:column position) (:clojure.error/column position))}})))

(t/ann cancel-pending! [(t/Map t/Keyword t/Any) [t/Any :-> t/Any] :-> t/Any])
(defn- cancel-pending!
  "Cancels each running form check whose [uri form-key] satisfies pred. Shutting down a check's
  pool interrupts the check and any subtasks it started. The check's result is then discarded.
  Caller holds the lock."
  [ctx pred]
  (t/tc-ignore
    (let [pending (:pending ctx)]
      (doseq [[k {:keys [^ExecutorService pool]}] @pending
              :when (pred k)]
        (.shutdownNow pool)
        (swap! pending dissoc k)))))

(t/ann cancel-form-checks! [(t/Map t/Keyword t/Any) t/Str :-> t/Any])
(defn- cancel-form-checks!
  "Cancels every running form check of the document at uri. Caller holds the lock."
  [ctx uri]
  (t/tc-ignore
    (cancel-pending! ctx (fn [[u _]] (= u uri)))))

(t/ann store-form-diagnostics [t/Any t/Any t/Any t/Any :-> t/Any])
(defn- store-form-diagnostics
  "Returns cache with the entries that overlap the lines rng ([start end]) removed, and the
  diagnostics of form key k stored for those lines. Entries from before an edit that moved or
  renamed a form are dropped, since the check of the new form covers those lines."
  [cache rng k diagnostics]
  (t/tc-ignore
    (let [[start end] rng]
      (-> (into {} (remove (fn [[_ {[s e] :range}]] (and (<= s end) (<= start e)))) cache)
          (assoc k {:range [start end] :diagnostics diagnostics})))))

(t/ann finish-form-check! [(t/Map t/Keyword t/Any) t/Str t/Any t/Any t/Any t/Any :-> t/Any])
(defn- finish-form-check!
  "Publishes the result of a form check, unless the check was cancelled or replaced.
  rng is the [start end] lines the form spans."
  [ctx uri k token rng res]
  (t/tc-ignore
    (let [{:keys [lock pending form-diagnostics send! files-with-diagnostics]} ctx]
      (locking lock
        (when (identical? token (:token (get @pending k)))
          (swap! pending dissoc k)
          (when (= :exception (:result res))
            (log! "type checker threw:" (pr-str (:exception res))))
          (let [diags (case (:result res)
                        :type-errors (mapv diagnostic (:type-errors res))
                        :exception   [(diagnostic (exception-error (:exception res)))]
                        [])
                cache (store-form-diagnostics (get @form-diagnostics uri {}) rng k diags)
                all   (vec (mapcat (comp :diagnostics val) cache))]
            (swap! form-diagnostics assoc uri cache)
            (if (seq all)
              (swap! files-with-diagnostics conj uri)
              (swap! files-with-diagnostics disj uri))
            (publish! send! uri all)))))))

(t/ann schedule-form-check! [(t/Map t/Keyword t/Any) t/Str t/Any :-> t/Any])
(defn- schedule-form-check!
  "Starts a check of one top-level form entry (from forms/read-top-level-forms) of the document
  at uri. The check of the same form, if it is still running, is cancelled first."
  [ctx uri {:keys [ns form start-line end-line] :as entry}]
  (t/tc-ignore
    (let [{:keys [lock pending check-form]} ctx
          k     [uri (forms/form-key entry)]
          token (Object.)
          pool  (Executors/newVirtualThreadPerTaskExecutor)
          task  (fn []
                  (let [res (try
                              (check-form {:ns ns :form form :check-threadpool pool})
                              (catch Throwable e
                                {:result :exception :exception e}))]
                    (try
                      (finish-form-check! ctx uri k token [start-line end-line] res)
                      (finally
                        (.shutdown pool)))))]
      (locking lock
        (cancel-pending! ctx (fn [key] (= key k)))
        (swap! pending assoc k {:token token :pool pool}))
      (let [fut (.submit pool ^Callable task)]
        (locking lock
          (when (identical? token (:token (get @pending k)))
            (swap! pending assoc-in [k :future] fut)))))))

(t/ann finish-file-check! [(t/Map t/Keyword t/Any) t/Str t/Any t/Any :-> t/Any])
(defn- finish-file-check!
  "Publishes the result of a whole-file check, unless a newer check of that file has started.
  Publishes diagnostics for the checked file and for any other file the check reported errors
  in. Files reported earlier and not touched by this check keep their diagnostics."
  [ctx checked-uri token {:keys [result type-errors exception]}]
  (t/tc-ignore
    (let [{:keys [send! files-with-diagnostics lock form-diagnostics file-checks]} ctx]
      (when (= result :exception)
        (log! "type checker threw:" (pr-str exception)))
      (let [by-uri  (cond-> (when (= result :type-errors)
                              (group-by (comp file->uri :file :env) type-errors))
                      (= result :exception)
                      (assoc checked-uri [(exception-error exception)]))
            touched (conj (set (keys by-uri)) checked-uri)]
        (locking lock
          (when (identical? token (:token (get @file-checks checked-uri)))
            (swap! file-checks dissoc checked-uri)
            (cancel-form-checks! ctx checked-uri)
            (doseq [u touched
                    :let [errors (get by-uri u [])]]
              (cancel-form-checks! ctx u)
              (swap! form-diagnostics dissoc u)
              (publish! send! u (map diagnostic errors))
              (if (seq errors)
                (swap! files-with-diagnostics conj u)
                (swap! files-with-diagnostics disj u)))))))))

(t/ann type-check-and-notify! [(t/Map t/Keyword t/Any) t/Str :-> t/Any])
(defn type-check-and-notify!
  "Starts a whole-file type check of the namespace in the file at uri, and returns at once.
  The check runs on the file executor, so the reader keeps serving messages while it runs.
  Its diagnostics are published when it finishes, unless a newer check of the file has
  started. Starting the check cancels the form checks of the file, and of the other files the
  check will report errors in."
  [ctx uri]
  (t/tc-ignore
    (let [{:keys [file-checks file-executor check-file lock]} ctx
          checked-uri (file->uri (uri->path uri))
          token       (Object.)]
      (locking lock
        (cancel-form-checks! ctx checked-uri)
        (swap! file-checks assoc checked-uri {:token token}))
      (let [fut (.submit ^ExecutorService file-executor
                         ^Callable
                         (fn []
                           (let [res (try (check-file (uri->path uri))
                                          (catch Throwable e
                                            {:result :exception :exception e}))]
                             (finish-file-check! ctx checked-uri token res))))]
        (locking lock
          (when (identical? token (:token (get @file-checks checked-uri)))
            (swap! file-checks assoc-in [checked-uri :future] fut)))))))

(t/ann did-open! [(t/Map t/Keyword t/Any) t/Any :-> t/Any])
(defn- did-open! [ctx params]
  (t/tc-ignore
    (let [{:keys [textDocument]} params]
      (swap! (:documents ctx) assoc (canonical-uri (:uri textDocument)) (:text textDocument))
      (type-check-and-notify! ctx (:uri textDocument)))))

(t/ann did-change! [(t/Map t/Keyword t/Any) t/Any :-> t/Any])
(defn- did-change!
  "Applies the edits to the document's text, then starts a check of each top-level form the
  edits touched. An edit without a range replaces the whole text, and touches no form."
  [ctx params]
  (t/tc-ignore
    (let [uri      (canonical-uri (get-in params [:textDocument :uri]))
          changes  (:contentChanges params)
          documents (:documents ctx)]
      (when-let [old (get @documents uri)]
        (let [new-text (reduce forms/apply-change old changes)
              _        (swap! documents assoc uri new-text)
              ;; the 1-based lines each ranged edit covers, in the text after the edit
              spans    (for [{:keys [range text]} changes
                             :when range
                             :let [first-line (inc (get-in range [:start :line]))]]
                         [first-line
                          (+ first-line (count (filter #(= \newline %) text)))])
              {read-forms :forms} (forms/read-top-level-forms new-text)
              touched  (distinct
                         (mapcat (fn [[l1 l2]] (forms/forms-touching read-forms l1 l2)) spans))]
          (doseq [entry touched
                  :when (:ns entry)]
            (schedule-form-check! ctx uri entry)))))))

(t/ann did-close! [(t/Map t/Keyword t/Any) t/Any :-> t/Any])
(defn- did-close! [ctx params]
  (t/tc-ignore
    (let [uri (canonical-uri (get-in params [:textDocument :uri]))]
      (locking (:lock ctx)
        (cancel-pending! ctx (fn [[u _]] (= u uri)))
        (swap! (:documents ctx) dissoc uri)))))

(t/ann initialize! [(t/Map t/Keyword t/Any) t/Any :-> t/Any])
(defn- initialize! [ctx params]
  (t/tc-ignore
    (reset! (:root ctx) (root-path params))
    {:capabilities {:textDocumentSync {:openClose true
                                       :change    2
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
      "textDocument/didOpen"   (did-open! ctx params)
      "textDocument/didChange" (did-change! ctx params)
      "textDocument/didSave"   (type-check-and-notify! ctx (get-in params [:textDocument :uri]))
      "textDocument/didClose"  (did-close! ctx params)
      nil)))

(t/ann await-form-checks! [(t/Map t/Keyword t/Any) :-> t/Any])
(defn- await-form-checks!
  "Waits for the form and whole-file checks that are still running. Each one publishes its
  result, or is discarded, when it finishes. The snapshot is taken under the lock, because a
  check removes itself from its table and then publishes, while holding the lock."
  [ctx]
  (t/tc-ignore
    (loop []
      (when-let [futs (seq (locking (:lock ctx)
                             (concat (keep :future (vals @(:pending ctx)))
                                     (keep :future (vals @(:file-checks ctx))))))]
        (doseq [^Future f futs]
          (try (.get f) (catch Throwable _ nil)))
        (recur)))))

(t/ann serve! [java.io.Reader java.io.Writer (t/Map t/Keyword t/Any) :-> t/Any])
(defn serve!
  "Serves one client until it sends exit or closes its input. opts is merged
  into the context, which lets tests replace :check-file and :check-form.
  Form checks still running when the client exits are waited for, so their diagnostics are sent."
  [^Reader in ^Writer out opts]
  (t/tc-ignore
   (let [lock (Object.)
        send! (fn [msg] (locking lock (protocol/write-message out msg)))
        ctx   (merge (new-context send!) opts)]
    (do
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
              (recur)))))
      (await-form-checks! ctx)
      (.shutdown ^ExecutorService (:file-executor ctx))))))
