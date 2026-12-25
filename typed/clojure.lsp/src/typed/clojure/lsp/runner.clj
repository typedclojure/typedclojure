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
  (:import [clojure.lang ExceptionInfo]
           [java.io File PushbackReader]))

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

(t/ann ex-info->type-errors [ExceptionInfo :-> t/Any])
(defn- ex-info->type-errors
  "Turns the ExceptionInfo that typed.clojure throws into plain maps."
  [exinf]
  (t/tc-ignore (mapv type-error (:errors (ex-data exinf)))))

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
      (t/check-ns-clj nsym)
      {:result :ok}
      (catch ExceptionInfo e
        {:result :type-errors
         :type-errors (ex-info->type-errors e)})
      (catch Throwable e
        {:result :exception
         :exception e}))
    {:result :ok}))
