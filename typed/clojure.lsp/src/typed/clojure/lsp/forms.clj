;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clojure.lsp.forms
  "Document text for the language server: applying LSP content changes, and reading
  the top-level forms of a document so an edit can be mapped to the form it changed.

  Lines are 1-based here, as in Clojure source. LSP positions are 0-based."
  (:require [typed.clojure :as t])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.io StringReader]))

(t/ann line-starts [t/Str :-> t/Any])
(defn- line-starts
  "The offset in s where each line starts. Line 0 starts at 0."
  [^String s]
  (t/tc-ignore
    (into [0] (keep-indexed (fn [i c] (when (= \newline c) (inc i)))) s)))

(t/ann position->offset [t/Str t/Any t/Any t/Any :-> t/Any])
(defn- position->offset
  "The offset of an LSP position (0-based line and UTF-16 character) in s. Positions past
  the end are clamped to the end."
  [^String s starts line character]
  (t/tc-ignore
    (let [l (min (long line) (dec (count starts)))]
      (min (count s) (+ (long (nth starts l)) (long character))))))

(t/ann apply-change [t/Str t/Any :-> t/Any])
(defn apply-change
  "Applies one TextDocumentContentChangeEvent to text. An event with a :range replaces that
  range. An event without one replaces the whole text."
  [^String text change]
  (t/tc-ignore
    (let [range    (:range change)
          new-text (:text change)]
      (if-not range
        new-text
        (let [starts (line-starts text)
              start  (position->offset text starts (get-in range [:start :line]) (get-in range [:start :character]))
              end    (position->offset text starts (get-in range [:end :line]) (get-in range [:end :character]))]
          (str (subs text 0 start) new-text (subs text (max start end))))))))

(t/ann ns-form? [t/Any :-> t/Any])
(defn- ns-form? [form]
  (t/tc-ignore (and (seq? form) (= 'ns (first form)))))

(t/ann read-top-level-forms [t/Str :-> t/Any])
(defn read-top-level-forms
  "Reads the top-level forms of text in order. Returns
    {:forms  [{:form form :ns ns-sym :start-line n :end-line n} ...]
     :error  the exception that stopped reading, or nil}
  where :ns is the namespace in effect for the form, or nil before any (ns ...) form.
  Lines are the first and last line the form spans. A read error stops reading, so
  forms after it are missing. An incomplete form being typed usually causes one."
  [^String text]
  (t/tc-ignore
    (let [rdr  (LineNumberingPushbackReader. (StringReader. text))
          opts {:eof ::eof :read-cond :allow :features #{:clj}}]
      (loop [acc [] ns-sym nil]
        (let [before (.getLineNumber rdr)
              res    (try
                       (binding [*ns* (or (some-> ns-sym find-ns) *ns*)
                                 *read-eval* false]
                         {:form (read opts rdr)})
                       (catch Exception e {:error e}))]
          (cond
            (contains? res :error) {:forms acc :error (:error res)}
            (= ::eof (:form res))  {:forms acc :error nil}
            :else
            (let [form (:form res)
                  end  (.getLineNumber rdr)
                  entry {:form       form
                         :ns         ns-sym
                         :start-line (or (:line (meta form)) before)
                         :end-line   end}]
              (recur (conj acc entry)
                     (if (ns-form? form) (second form) ns-sym)))))))))

(t/ann forms-touching [t/Any t/Int t/Int :-> t/Any])
(defn forms-touching
  "The entries of forms (from read-top-level-forms) that span any line from first-line to
  last-line, inclusive. ns forms are left out: they are not checked on their own."
  [forms first-line last-line]
  (t/tc-ignore
    (filterv (fn [{:keys [form start-line end-line]}]
               (and (not (ns-form? form))
                    (<= start-line last-line)
                    (<= first-line end-line)))
             forms)))

(t/ann form-key [t/Any :-> t/Any])
(defn form-key
  "Identifies a top-level form across edits, so a new check of the same form can cancel
  the old one. A def-like form is identified by its head and name. Other forms are identified
  by their start line."
  [{:keys [form start-line]}]
  (t/tc-ignore
    (if (and (seq? form)
             (symbol? (first form))
             (symbol? (second form))
             (contains? '#{def defn defn- defmacro defonce defmulti defprotocol defrecord deftype}
                        (first form)))
      [(first form) (second form)]
      [:line start-line])))
