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

  Logs go to *err*. Only framed LSP messages may go to the writer.

  Values decoded from JSON, and results from the runner, are untyped. Each is narrowed with
  assert or a test before the server uses it, and the server builds its own typed values from
  the parts it checked."
  (:require [clojure.string :as str]
            [typed.clojure :as t]
            [typed.clojure.lsp.forms :as forms]
            [typed.clojure.lsp.protocol :as protocol]
            [typed.clojure.lsp.runner :as runner])
  (:import [java.io File Reader Writer]
           [java.net URI]
           [java.util.concurrent Callable ExecutorService Executors Future]))

;; LSP positions and ranges. Lines and characters are 0-based.
(t/defalias Position (t/HMap :mandatory {:line t/Int :character t/Int}))
(t/defalias Range (t/HMap :mandatory {:start Position :end Position}))

;; The 1-based first and last line of a form, or of an edit.
(t/defalias Lines (t/HVec [t/Int t/Int]))

(t/defalias TextDocumentId (t/HMap :mandatory {:uri t/Str}))

;; A typed.clojure error, as the server reports it. :form is nil for an exception, and
;; :file is the file typed reports the error in, if it reports one.
(t/defalias ErrorMap
  (t/HMap :mandatory {:message t/Str
                      :form    t/Any
                      :env     (t/HMap :mandatory {:line   (t/Nilable t/Int)
                                                   :column (t/Nilable t/Int)
                                                   :file   (t/Nilable t/Str)})}))

(t/defalias Diagnostic
  (t/HMap :mandatory {:source   t/Str
                      :severity t/Int
                      :message  t/Str
                      :range    Range}))

;; A message the server writes. Its other keys depend on the kind of message.
(t/defalias Message (t/Map t/Keyword t/Any))

;; The options for a check of one form: the form, in the namespace ns.
(t/defalias CheckOpts
  (t/HMap :mandatory {:ns               t/Symbol
                      :form             t/Any
                      :check-threadpool ExecutorService}))

;; A running form check: its token, the pool that runs it, and its future once submitted.
(t/defalias PendingCheck
  (t/HMap :mandatory {:token t/Any
                      :pool  ExecutorService}
          :optional  {:future (t/Nilable Future)}))

;; A running whole-file check: its token, the generation of each file when it started, and its
;; future once submitted.
(t/defalias FileCheck
  (t/HMap :mandatory {:token       t/Any
                      :generations (t/Map t/Str t/Int)}
          :optional  {:future (t/Nilable Future)}))

;; The diagnostics stored for one form: the lines it spans, and the diagnostics it reported.
(t/defalias FormDiagnostics
  (t/HMap :mandatory {:range       Lines
                      :diagnostics (t/Vec Diagnostic)}))

;; Overrides for the checks, which a test may replace. A check's result is the runner's:
;; {:result :ok}, {:result :type-errors :type-errors [...]} or {:result :exception :exception e}.
(t/defalias Overrides
  (t/HMap :optional {:check-file [t/Str :-> t/Any]
                     :check-form [(t/Map t/Keyword t/Any) :-> t/Any]}))

;; The state one client session shares. See new-context.
(t/defalias Context
  (t/HMap :mandatory {:send!                  [Message :-> t/Any]
                      :lock                   Object
                      :files-with-diagnostics (t/Atom1 (t/Set t/Str))
                      :root                   (t/Atom1 (t/Nilable t/Str))
                      :documents              (t/Atom1 (t/Map t/Str t/Str))
                      :form-diagnostics       (t/Atom1 (t/Map t/Str (t/Map t/Any FormDiagnostics)))
                      :pending                (t/Atom1 (t/Map (t/Vec t/Any) PendingCheck))
                      :file-checks            (t/Atom1 (t/Map t/Str FileCheck))
                      :generations            (t/Atom1 (t/Map t/Str t/Int))
                      :file-executor          ExecutorService
                      :check-file             [t/Str :-> t/Any]
                      :check-form             [(t/Map t/Keyword t/Any) :-> t/Any]}))

(t/ann log! [t/Str :-> t/Any])
(defn- log!
  "Writes one line to *err*. The line starts with the server's name."
  [line]
  (binding [*out* *err*]
    (println "typed.clojure.lsp:" line)))

(t/ann uri->path [t/Str :-> t/Str])
(defn- uri->path [^String uri]
  (let [p (.getPath (URI. uri))]
    (assert (string? p) "a URI with no path")
    p))

(t/ann path->uri [t/Str :-> t/Str])
(defn- path->uri
  "file:///abs/path, with the path percent-encoded."
  [^String p]
  (let [raw (.getRawPath (.toURI (File. p)))]
    (assert (string? raw) "a file with no path")
    (str "file://" raw)))

(t/ann file->uri [t/Str :-> t/Str])
(defn- file->uri
  "typed.clojure reports files as paths or as file: URIs. Returns a file:/// URI."
  [^String f]
  (path->uri (if (str/starts-with? f "file:") (uri->path f) f)))

(t/ann canonical-uri [t/Str :-> t/Str])
(defn- canonical-uri
  "The file:/// URI that keys a document's state, whatever form the client sent."
  [uri]
  (file->uri (uri->path uri)))

(t/ann string-or-nil [t/Any :-> (t/Nilable t/Str)])
(defn- string-or-nil [x]
  (if (string? x) x nil))

(t/ann str-arg [t/Any :-> t/Str])
(defn- str-arg
  "x, which must be a string: a field of a message the client sent."
  [x]
  (assert (string? x) "a message field that is not a string")
  x)

(t/ann root-path [t/Any :-> (t/Nilable t/Str)])
(defn- root-path
  "The root directory the client opened, from initialize params."
  [params]
  (let [root-uri (string-or-nil (:rootUri params))]
    (if root-uri
      (uri->path root-uri)
      (string-or-nil (:rootPath params)))))

(t/ann ->str [t/Any :-> t/Str])
(defn- ->str [x]
  (if (string? x) x (str x)))

(t/ann int-or-nil [t/Any :-> (t/Nilable t/Int)])
(defn- int-or-nil [x]
  (if (int? x) x nil))

(t/ann error-of [t/Any :-> ErrorMap])
(defn- error-of
  "One error from the runner, as an ErrorMap. The runner reports each error as a map of its own."
  [e]
  (let [env (:env e)]
    {:message (->str (:message e))
     :form    (:form e)
     :env     {:line   (int-or-nil (:line env))
               :column (int-or-nil (:column env))
               :file   (string-or-nil (:file env))}}))

(t/ann error-list [t/Any :-> (t/Vec ErrorMap)])
(defn- error-list
  "The errors a check reported, as ErrorMaps. Empty when x is not a list of them."
  [x]
  (if (instance? java.util.List x)
    (vec (map error-of x))
    []))

(t/ann type-errors-of [t/Any :-> (t/Vec ErrorMap)])
(defn- type-errors-of
  "The errors of a check that returned :type-errors."
  [res]
  (error-list (:type-errors res)))

(t/ann as-throwable [t/Any :-> Throwable])
(defn- as-throwable [x]
  (if (instance? Throwable x)
    x
    (RuntimeException. "the type checker failed")))

(t/ann exception-of [t/Any :-> Throwable])
(defn- exception-of
  "The exception of a check that returned :exception."
  [res]
  (as-throwable (:exception res)))

(t/ann new-context [[Message :-> t/Any] Overrides :-> Context])
(defn new-context
  "The state one client session shares. send! writes one LSP message. opts replaces the
  checks, so that a test can.

  :lock guards :pending, :form-diagnostics and the publishing of diagnostics, so that a check
  that finishes cannot publish over a newer check or a whole-file check.
  :documents         canonical uri -> the document's text
  :form-diagnostics  canonical uri -> {form-key {:range [start end] :diagnostics [...]}}
  :pending           [canonical uri, form-key] -> {:token :pool :future}, for each running form check
  :file-checks       canonical uri -> {:token :future}, for each running whole-file check
  :generations       canonical uri -> a number that grows with each edit or check of the file,
                     so that a whole-file check can tell whether it has been overtaken
  :file-executor     runs the whole-file checks, one at a time, so they do not block the reader"
  [send! opts]
  {:send!                  send!
   :lock                   (Object.)
   :files-with-diagnostics (atom #{})
   :root                   (atom nil)
   :documents              (atom {})
   :form-diagnostics       (atom {})
   :pending                (atom {})
   :file-checks            (atom {})
   :generations            (atom {})
   :file-executor          (Executors/newSingleThreadExecutor)
   :check-file            (or (:check-file opts) runner/check-file)
   :check-form            (or (:check-form opts) runner/check-form)})

(t/ann bump-generation! [Context t/Str :-> t/Any])
(defn- bump-generation!
  "Records that the file at uri has changed or been checked. Caller holds the lock."
  [ctx uri]
  (swap! (:generations ctx) update uri (fnil inc 0)))

(t/ann publish! [[Message :-> t/Any] t/Str (t/Vec Diagnostic) :-> t/Any])
(defn- publish!
  [send! uri diagnostics]
  (send! {:jsonrpc "2.0"
          :method  "textDocument/publishDiagnostics"
          :params  {:uri uri :diagnostics diagnostics}}))

(t/ann diagnostic [ErrorMap :-> Diagnostic])
(defn- diagnostic
  "typedclojure reports 1-indexed line and column. LSP is 0-indexed."
  [error]
  (let [env    (:env error)
        line   (dec (or (:line env) 1))
        column (dec (or (:column env) 1))
        form   (:form error)]
    {:source   "typedclojure"
     :severity 1
     :message  (:message error)
     :range    {:start {:line line :character column}
                :end   {:line line :character (+ column (count (pr-str form)))}}}))

(t/ann cause-chain [Throwable :-> (t/Vec Throwable)])
(defn- cause-chain
  "The exception e, then each exception it was caused by."
  [^Throwable e]
  (if-let [c (.getCause e)]
    (into [e] (cause-chain c))
    [e]))

(t/ann position-data [t/Any :-> t/Any])
(defn- position-data
  "The position of t, as ex-data with :line, if it has one, otherwise nil. The position is
  either in the ex-data itself or in its :env, as for an internal error of the checker."
  [^Throwable t]
  (let [d (ex-data t)
        p (if (:line (:env d)) (:env d) d)]
    (when (or (:line p) (:clojure.error/line p)) p)))

(t/ann exception-error [Throwable :-> ErrorMap])
(defn- exception-error
  "An exception that stopped a check, as an error map for diagnostic, so it is reported in
  the editor. The message is that of the innermost cause, which names the problem: a
  compile error wraps it. An internal error of the checker is wrapped by one that names the
  top-level form it was checking, so its message is used. The position is the first :line
  and :column (or the compiler's :clojure.error/line and :clojure.error/column) found in the
  cause chain. Without a position, the diagnostic is at line 1."
  [e]
  (let [chain    (cause-chain e)
        position (some position-data chain)
        message  (if (:type-error (ex-data e))
                   (ex-message e)
                   (ex-message (peek chain)))]
    {:message (->str (or message e))
     :form    nil
     :env     {:line   (int-or-nil (or (:line position) (:clojure.error/line position)))
               :column (int-or-nil (or (:column position) (:clojure.error/column position)))
               :file   nil}}))

(t/ann same-uri? [t/Str (t/Vec t/Any) :-> t/Bool])
(defn- same-uri?
  "Whether the [uri form-key] key k is for the document at uri."
  [uri k]
  (= (nth k 0) uri))

(t/ann cancel-pending! [Context [(t/Vec t/Any) :-> t/Any] :-> t/Any])
(defn- cancel-pending!
  "Cancels each running form check whose [uri form-key] satisfies pred. Shutting down a check's
  pool interrupts the check and any subtasks it started. The check's result is then discarded.
  Caller holds the lock."
  [ctx pred]
  (let [pending (:pending ctx)]
    (doseq [[k v] @pending
            :when (pred k)]
      (.shutdownNow ^ExecutorService (:pool v))
      (swap! pending dissoc k))))

(t/ann cancel-form-checks! [Context t/Str :-> t/Any])
(defn- cancel-form-checks!
  "Cancels every running form check of the document at uri. Caller holds the lock."
  [ctx uri]
  (cancel-pending! ctx (fn [k] (same-uri? uri k))))

(t/ann overlaps? [Lines Lines :-> t/Bool])
(defn- overlaps?
  "Whether the lines [s e] and [start end] share a line."
  [[s e] [start end]]
  (and (<= s end) (<= start e)))

(t/ann store-form-diagnostics [(t/Map t/Any FormDiagnostics) Lines t/Any
                               (t/Vec Diagnostic)
                               :-> (t/Map t/Any FormDiagnostics)])
(defn- store-form-diagnostics
  "Returns cache with the entries that overlap the lines rng ([start end]) removed, and the
  diagnostics of form key k stored for those lines. Entries from before an edit that moved or
  renamed a form are dropped, since the check of the new form covers those lines."
  [cache rng k diagnostics]
  (-> (into {} (remove (fn [e] (overlaps? (:range (val e)) rng))) cache)
      (assoc k {:range rng :diagnostics diagnostics})))

(t/ann all-diagnostics [(t/Map t/Any FormDiagnostics) :-> (t/Vec Diagnostic)])
(defn- all-diagnostics
  "Every diagnostic stored for a file's forms."
  [cache]
  (vec (mapcat (fn [e] (:diagnostics (val e))) cache)))

(t/ann finish-form-check! [Context t/Str t/Any t/Any Lines t/Any :-> t/Any])
(defn- finish-form-check!
  "Publishes the result of a form check, unless the check was cancelled or replaced.
  rng is the [start end] lines the form spans."
  [ctx uri k token rng res]
  (let [lock                   (:lock ctx)
        pending                (:pending ctx)
        form-diagnostics       (:form-diagnostics ctx)
        send!                  (:send! ctx)
        files-with-diagnostics (:files-with-diagnostics ctx)]
    (locking lock
      (when (identical? token (:token (get @pending k)))
        (swap! pending dissoc k)
        (when (= :exception (:result res))
          (log! (str "type checker threw: " (pr-str (exception-of res)))))
        (let [diags (case (:result res)
                      :type-errors (mapv diagnostic (type-errors-of res))
                      :exception   [(diagnostic (exception-error (exception-of res)))]
                      [])
              cache (store-form-diagnostics (get @form-diagnostics uri {}) rng k diags)
              all   (all-diagnostics cache)]
          (swap! form-diagnostics assoc uri cache)
          (if (seq all)
            (swap! files-with-diagnostics conj uri)
            (swap! files-with-diagnostics disj uri))
          (publish! send! uri all))))))

(t/ann lines-between [t/Int t/Int :-> Lines])
(defn- lines-between
  "The lines from start to end. Lines 1 when they are not numbers."
  [start end]
  (if (int? start)
    (if (int? end) [start end] [start start])
    [1 1]))

(t/ann entry-lines [forms/Entry :-> Lines])
(defn- entry-lines
  "The first and last line of a top-level form entry."
  [entry]
  (lines-between (:start-line entry) (:end-line entry)))

(t/ann schedule-form-check! [Context t/Str t/Symbol forms/Entry :-> t/Any])
(defn- schedule-form-check!
  "Starts a check of one top-level form entry (from forms/read-top-level-forms) of the document
  at uri, in namespace ns. The check of the same form, if it is still running, is cancelled
  first."
  [ctx uri ns entry]
  (let [lock        (:lock ctx)
        pending     (:pending ctx)
        check-form  (:check-form ctx)
        form        (:form entry)
        rng         (entry-lines entry)
        k           [uri (forms/form-key entry)]
        token       (Object.)
        ^ExecutorService pool (Executors/newVirtualThreadPerTaskExecutor)
        task        (fn []
                      (let [res (try
                                  (check-form {:ns ns :form form :check-threadpool pool})
                                  (catch Throwable e
                                    {:result :exception :exception e}))]
                        (try
                          (finish-form-check! ctx uri k token rng res)
                          (finally
                            (.shutdown pool)))))]
    (locking lock
      (bump-generation! ctx uri)
      (cancel-pending! ctx (fn [key] (= key k)))
      (swap! pending assoc k {:token token :pool pool}))
    (let [fut (.submit pool ^Callable task)]
      (locking lock
        (when-let [entry (get @pending k)]
          (when (identical? token (:token entry))
            (swap! pending assoc k (assoc entry :future fut))))))))

(t/ann file-error-uri [ErrorMap :-> t/Str])
(defn- file-error-uri
  "The file:/// URI of the file an error was reported in."
  [e]
  (let [f (:file (:env e))]
    (if (string? f) (file->uri f) "file:///")))

(t/ann finish-file-check! [Context t/Str t/Any t/Any :-> t/Any])
(defn- finish-file-check!
  "Publishes the result of a whole-file check, unless a newer check of that file has started.
  Publishes diagnostics for the checked file and for any other file the check reported errors
  in. Files reported earlier and not touched by this check keep their diagnostics."
  [ctx checked-uri token res]
  (let [send!                  (:send! ctx)
        files-with-diagnostics (:files-with-diagnostics ctx)
        lock                   (:lock ctx)
        form-diagnostics       (:form-diagnostics ctx)
        file-checks            (:file-checks ctx)
        generations            (:generations ctx)
        result                 (:result res)]
    (when (= result :exception)
      (log! (str "type checker threw: " (pr-str (exception-of res)))))
    (let [by-uri  (cond-> (when (= result :type-errors)
                            (group-by file-error-uri (type-errors-of res)))
                    (= result :exception)
                    (assoc checked-uri [(exception-error (exception-of res))]))
          touched (conj (set (keys by-uri)) checked-uri)]
      (locking lock
        (when-let [entry (get @file-checks checked-uri)]
          (when (identical? token (:token entry))
            (swap! file-checks dissoc checked-uri)
            ;; A file edited or checked since this check started has newer results, which
            ;; this check must not cancel or overwrite.
            (doseq [u touched
                    :when (= (get (:generations entry) u 0) (get @generations u 0))
                    :let [errors (get by-uri u [])]]
              (cancel-form-checks! ctx u)
              (swap! form-diagnostics dissoc u)
              (publish! send! u (mapv diagnostic errors))
              (if (seq errors)
                (swap! files-with-diagnostics conj u)
                (swap! files-with-diagnostics disj u)))))))))

(t/ann type-check-and-notify! [Context t/Str :-> t/Any])
(defn type-check-and-notify!
  "Starts a whole-file type check of the namespace in the file at uri, and returns at once.
  The check runs on the file executor, so the reader keeps serving messages while it runs.
  Its diagnostics are published when it finishes, unless a newer check of the file has
  started. Starting the check cancels the form checks of the file, and of the other files the
  check will report errors in."
  [ctx uri]
  (let [file-checks    (:file-checks ctx)
        file-executor  (:file-executor ctx)
        check-file     (:check-file ctx)
        lock           (:lock ctx)
        checked-uri    (file->uri (uri->path uri))
        token          (Object.)]
    (locking lock
      (bump-generation! ctx checked-uri)
      (cancel-form-checks! ctx checked-uri)
      (swap! file-checks assoc checked-uri {:token token
                                            :generations @(:generations ctx)}))
    (let [fut (.submit ^ExecutorService file-executor
                       ^Callable
                       (fn []
                         (let [res (try (check-file (uri->path uri))
                                        (catch Throwable e
                                          {:result :exception :exception e}))]
                           (finish-file-check! ctx checked-uri token res))))]
      (locking lock
        (when-let [entry (get @file-checks checked-uri)]
          (when (identical? token (:token entry))
            (swap! file-checks assoc checked-uri (assoc entry :future fut))))))))

(t/ann text-document-uri [t/Any :-> t/Str])
(defn- text-document-uri
  "The uri of the textDocument of a notification's params."
  [params]
  (str-arg (:uri (:textDocument params))))

(t/ann did-open! [Context t/Any :-> t/Any])
(defn- did-open! [ctx params]
  (let [uri  (text-document-uri params)
        text (str-arg (:text (:textDocument params)))]
    (swap! (:documents ctx) assoc (canonical-uri uri) text)
    (type-check-and-notify! ctx uri)))

(t/ann edit-lines [t/Int t/Str :-> Lines])
(defn- edit-lines
  "The 1-based first and last line of an edit that starts at line and inserts text."
  [line text]
  (let [first-line (inc line)]
    [first-line (+ first-line (count (filter #(= \newline %) text)))]))

(t/ann changed-lines-of [t/Any t/Any :-> (t/Nilable Lines)])
(defn- changed-lines-of [line text]
  (if (int? line)
    (if (string? text) (edit-lines line text) nil)
    nil))

(t/ann change-of [t/Any :-> (t/Nilable forms/Change)])
(defn- change-of
  "Narrows one contentChanges element from the client, a JSON map of untyped values, to a
  forms/Change. Nil when it has no text, or when its range is not all integer positions."
  [c]
  (loop [text (:text c)]
    (if (string? text)
      (if (nil? (:range c))
        {:text text}
        (loop [sl (:line (:start (:range c)))
               sc (:character (:start (:range c)))
               el (:line (:end (:range c)))
               ec (:character (:end (:range c)))]
          (if (and (int? sl) (int? sc) (int? el) (int? ec))
            {:text text :range {:start {:line sl :character sc} :end {:line el :character ec}}}
            nil)))
      nil)))

(t/ann changed-lines [forms/Change :-> (t/Nilable Lines)])
(defn- changed-lines
  "The 1-based first and last line a ranged edit covers, in the text after the edit. An edit
  without a range covers no lines."
  [change]
  (when-let [rng (:range change)]
    (changed-lines-of (:line (:start rng)) (:text change))))


(t/ann apply-edit [t/Str forms/Change :-> t/Str])
(defn- apply-edit [text change]
  (forms/apply-change text change))

(t/ann did-change! [Context t/Str t/Any :-> t/Any])
(defn- did-change!
  "Applies the edits to the document's text, then starts a check of each top-level form the
  edits touched. An edit without a range replaces the whole text, and touches no form."
  [ctx uri changes]
  (let [documents (:documents ctx)]
    (when-let [old (get @documents uri)]
      (let [edits    (mapv (fn [c]
                             (or (change-of c)
                                 (throw (ex-info "a content change with no text" {:change c}))))
                           (if (instance? java.util.List changes) (vec changes) []))
            new-text (reduce apply-edit old edits)
            _        (swap! documents assoc uri new-text)
            spans    (vec (keep changed-lines edits))
            read-forms (:forms (forms/read-top-level-forms new-text))
            touched  (distinct
                       (mapcat (fn [[l1 l2]] (forms/forms-touching read-forms l1 l2))
                               spans))]
        (doseq [entry touched]
          (when-let [ns (:ns entry)]
            (schedule-form-check! ctx uri ns entry)))))))

(t/ann did-close! [Context t/Any :-> t/Any])
(defn- did-close! [ctx params]
  (let [uri (canonical-uri (text-document-uri params))]
    (locking (:lock ctx)
      (cancel-pending! ctx (fn [k] (same-uri? uri k)))
      (swap! (:documents ctx) dissoc uri))))

(t/ann initialize! [Context t/Any :-> t/Any])
(defn- initialize! [ctx params]
  (reset! (:root ctx) (root-path params))
  {:capabilities {:textDocumentSync {:openClose true
                                     :change    2
                                     :save      {:includeText false}}}
   :serverInfo   {:name "typedclojure"}})

(t/ann handle-request [Context t/Any t/Any :-> t/Any])
(defn- handle-request
  "Returns the result for a request, or ::unknown. The method and params are as decoded from
  JSON."
  [ctx method params]
  (case method
    "initialize" (initialize! ctx params)
    "shutdown"   nil
    ::unknown))

(t/ann handle-notification [Context t/Any t/Any :-> t/Any])
(defn- handle-notification
  "Handles a notification. The method and params are as decoded from JSON."
  [ctx method params]
  (case method
    "textDocument/didOpen"   (did-open! ctx params)
    "textDocument/didChange" (did-change! ctx (text-document-uri params) (:contentChanges params))
    "textDocument/didSave"   (type-check-and-notify! ctx (text-document-uri params))
    "textDocument/didClose"  (did-close! ctx params)
    nil))

(t/ann await-form-checks! [Context :-> t/Any])
(defn- await-form-checks!
  "Waits for the form and whole-file checks that are still running. Each one publishes its
  result, or is discarded, when it finishes. The snapshot is taken under the lock, because a
  check removes itself from its table and then publishes, while holding the lock."
  [ctx]
  (loop []
    (when-let [futs (seq (locking (:lock ctx)
                           (concat (keep :future (vals @(:pending ctx)))
                                   (keep :future (vals @(:file-checks ctx))))))]
      (doseq [^Future f futs]
        (try (.get f) (catch Throwable _ nil)))
      (recur))))

(t/ann write-message! [Writer Object Message :-> t/Any])
(defn- write-message!
  "Writes one message to out, under lock."
  [^Writer out lock msg]
  (locking lock (protocol/write-message out msg)))

(t/ann serve! [Reader Writer Overrides :-> t/Any])
(defn serve!
  "Serves one client until it sends exit or closes its input. opts is merged
  into the context, which lets tests replace :check-file and :check-form.
  Form checks still running when the client exits are waited for, so their diagnostics are sent."
  [^Reader in ^Writer out opts]
  (let [lock (Object.)
        ctx  (new-context (fn [msg] (write-message! out lock msg)) opts)]
    (loop []
      (when-let [{:keys [id method params]} (protocol/read-message in)]
        (cond
          (= method "exit") nil

          id
          (let [result (try
                         (handle-request ctx method params)
                         (catch Throwable e
                           (log! (str "request failed: " method " " (.getMessage ^Throwable e)))
                           ::failed))]
            (write-message! out lock
                            (cond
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
                (log! (str "notification failed: " method " " (.getMessage ^Throwable e)))))
            (recur)))))
    (await-form-checks! ctx)
    (.shutdown ^ExecutorService (:file-executor ctx))))
