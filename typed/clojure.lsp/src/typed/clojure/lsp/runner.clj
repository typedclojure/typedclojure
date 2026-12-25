;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clojure.lsp.runner
  "Runs typed.clojure over directories and returns the outcome as data.
  Ported from typedclojure-lsp's runner.clj, without its type annotations."
  (:require [typed.clojure :as t]))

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

(defn- ex-info->type-errors
  "Turns the ExceptionInfo that typed.clojure throws into plain maps."
  [exinf]
  (mapv type-error (:errors (ex-data exinf))))

(defn check-dirs
  "Type checks dirs. Returns one of:
    {:result :ok}
    {:result :type-errors :type-errors [...]}   ; each has :message :form :env {:line :column :file}
    {:result :exception :exception Throwable}"
  [dirs]
  (try
    (t/check-dir-clj dirs)
    {:result :ok}
    (catch clojure.lang.ExceptionInfo e
      {:result :type-errors
       :type-errors (ex-info->type-errors e)})
    (catch Throwable e
      {:result :exception
       :exception e})))
