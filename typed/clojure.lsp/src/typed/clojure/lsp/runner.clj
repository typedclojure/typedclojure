;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clojure.lsp.runner
  "Runs typed.clojure over one file and returns the outcome as data.
  Ported from typedclojure-lsp's runner.clj, without its type annotations."
  (:require [clojure.java.io :as io]
            [typed.clojure :as t])
  (:import [java.io File PushbackReader]))

(t/ann type-error [t/Any :-> t/Any])
(defn- type-error
  "Normalizes one error. This typed.clojure version reports each error as a map
  {:message :form :type-error :env {:line :column :file}}. Older versions wrapped
  the map in a Throwable, so both shapes are accepted. :file is whatever typed reports,
  often a file: URI."
  [error]
  (let [m (if (instance? Throwable error)
            (assoc (ex-data error) :message (ex-message error))
            error)
        {:keys [message form type-error env]} m
        {:keys [line column file]} env]
    {:message    message
     :form       form
     :type-error type-error
     :env        {:line line :column column :file file}}))

(t/ann file-ns [t/Str :-> t/Any])
(defn- file-ns
  "The namespace symbol declared by the (ns ...) form in the file at path, or nil."
  [^String path]
  (try
    (with-open [rdr (PushbackReader. (io/reader (File. path)))]
      (loop []
        (let [form (t/tc-ignore
                     (read {:eof ::eof :read-cond :allow :features #{:clj}} rdr))]
          (cond
            (= form ::eof)                         nil
            (and (seq? form) (= 'ns (first form))) (second form)
            :else                                  (recur)))))
    (catch Exception _ nil)))

(t/ann check-file [t/Str :-> (t/Map t/Keyword t/Any)])
(defn check-file
  "Type checks the namespace declared in the file at path. Returns one of:
    {:result :ok}                                ; also for files that declare no namespace
    {:result :type-errors :type-errors [...]}   ; each has :message :form :env {:line :column :file}
    {:result :exception :exception Throwable}"
  [path]
  (if-let [nsym (t/tc-ignore (file-ns path))]
    (try
      (let [{:keys [type-errors]} (t/tc-ignore
                                    ((requiring-resolve 'typed.clj.checker/check-ns-info) nsym))]
        (if (seq type-errors)
          {:result :type-errors
           :type-errors (t/tc-ignore (mapv type-error type-errors))}
          {:result :ok}))
      (catch Throwable e
        {:result :exception
         :exception e}))
    {:result :ok}))

(t/ann ensure-ns [t/Symbol :-> t/Any])
(defn- ensure-ns
  "The namespace named sym, required if it is not loaded. require takes the same lock as
  requiring-resolve and the checker's own require, so the two cannot load a file at once.
  require does not reload a loaded namespace."
  [sym]
  (t/tc-ignore
    (locking clojure.lang.RT/REQUIRE_LOCK
      (require sym))
    (the-ns sym)))

(t/ann check-form [(t/Map t/Keyword t/Any) :-> t/Any])
(defn check-form
  "Type checks one top-level form from a document, in the namespace ns. The form is read
  from the document, so its line and column metadata point into that document.
  opts:
    :ns               the namespace symbol the form is in
    :form             the form
    :check-threadpool an ExecutorService for the check's subtasks. shutdownNow on it cancels
                      the check. Returns the same shapes as check-file."
  [{:keys [ns form check-threadpool]}]
  (t/tc-ignore
    (try
      ;; The checker prints warnings to *out*. Keep them off the LSP stream.
      (binding [*ns* (ensure-ns ns)
                *out* *err*]
        ;; :never, so the form is not evaluated. An editor check must not run user code.
        (let [check-form-info (requiring-resolve 'typed.clj.checker/check-form-info)
              {:keys [ex type-errors]} (check-form-info form
                                                        :check-config {:check-form-eval :never}
                                                        :check-threadpool check-threadpool)]
          (cond
            ex                 {:result :exception :exception ex}
            (seq type-errors)  {:result :type-errors
                                :type-errors (mapv type-error type-errors)}
            :else              {:result :ok})))
      (catch Throwable e
        {:result :exception :exception e}))))
