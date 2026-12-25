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

  Lines are 1-based here, as in Clojure source. LSP positions are 0-based.

  Values from the client (content changes) are untyped when they arrive. They are narrowed
  with assert or a test before they are used."
  (:require [typed.clojure :as t])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.io StringReader]))

;; An LSP position: a 0-based line and character.
(t/defalias Position (t/HMap :mandatory {:line t/Int :character t/Int}))

;; An LSP range. :end is exclusive.
(t/defalias Range (t/HMap :mandatory {:start Position :end Position}))

;; A top-level form of a document. :ns is the namespace in effect for the form, or nil before
;; any (ns ...) form. Lines are the first and last line the form spans (1-based).
(t/defalias Entry
  (t/HMap :mandatory {:form       t/Any
                      :ns         (t/Nilable t/Symbol)
                      :start-line t/Int
                      :end-line   t/Int}))

;; The result of reading a document's top-level forms. :error is the exception that stopped
;; reading, or nil.
;; A content change from the client: the text that replaces :range, or the whole document
;; when there is no :range.
(t/defalias Change
  (t/HMap :mandatory {:text t/Str}
          :optional  {:range Range}))

(t/defalias ReadResult
  (t/HMap :mandatory {:forms (t/Vec Entry)
                      :error (t/Nilable Throwable)}))

(t/ann apply-change [t/Str Change :-> t/Str])
(defn apply-change
  "Applies one content change to text. A change with a :range replaces that range. A change
  without one replaces the whole text. Positions past the end of the text are clamped to the end."
  [^String text change]
  (if-let [rng (:range change)]
    (let [;; the offset in text where each line starts. Line 0 starts at 0.
          starts (loop [i   0
                        acc (t/ann-form [0] (t/Vec t/Int))]
                   (if (< i (.length text))
                     (recur (inc i) (if (= \newline (.charAt text i)) (conj acc (inc i)) acc))
                     acc))
          ;; the offset of an LSP position (0-based line and UTF-16 character) in text
          offset (fn [pos]
                   (min (count text)
                        (+ (nth starts (min (:line pos) (dec (count starts))))
                           (:character pos))))
          start  (offset (:start rng))
          end    (offset (:end rng))]
      (str (subs text 0 start) (:text change) (subs text (max start end))))
    (:text change)))

(t/ann read-top-level-forms [t/Str :-> ReadResult])
(defn read-top-level-forms
  "Reads the top-level forms of text in order. Returns a ReadResult. A read error stops
  reading, so forms after it are missing. An incomplete form being typed usually causes one.

  Each form is read with the namespace in effect, so that its symbols resolve as they will be
  checked. The :ns of a form is the namespace its (ns ...) form declares, or nil before any."
  [^String text]
  (let [rdr (LineNumberingPushbackReader. (StringReader. text))]
    (loop [acc    (t/ann-form [] (t/Vec Entry))
           ns-sym (t/ann-form nil (t/Nilable t/Symbol))]
      (let [before (.getLineNumber rdr)
            ;; read is invoked through IFn, because the checker's annotation of read has no
            ;; options-map arity.
            form   (try
                     (binding [*ns*        (or (some-> ns-sym find-ns) *ns*)
                               *read-eval* false]
                       (let [^clojure.lang.IFn read-fn read]
                         (.invoke read-fn {:eof ::eof :read-cond :allow :features #{:clj}} rdr)))
                     (catch Exception e e))]
        (cond
          (instance? Throwable form) {:forms acc :error form}
          (= ::eof form)             {:forms acc :error nil}
          :else
          (let [l       (:line (meta form))
                entry   {:form       form
                         :ns         ns-sym
                         :start-line (if (int? l) l before)
                         :end-line   (.getLineNumber rdr)}
                ;; the namespace the next form is read in: an (ns ...) form names it
                next-ns (if (and (seq? form) (= 'ns (first form)))
                          (let [n (second form)]
                            (if (symbol? n) n nil))
                          ns-sym)]
            (recur (conj acc entry) next-ns)))))))

(t/ann forms-touching [(t/Vec Entry) t/Int t/Int :-> (t/Vec Entry)])
(defn forms-touching
  "The entries of forms (from read-top-level-forms) that span any line from first-line to
  last-line, inclusive. ns forms are left out: they are not checked on their own."
  [forms first-line last-line]
  (filterv (fn [e]
             (and (not (and (seq? (:form e)) (= 'ns (first (:form e)))))
                  (<= (:start-line e) last-line)
                  (<= first-line (:end-line e))))
           forms))

(t/ann form-key [Entry :-> (t/Vec t/Any)])
(defn form-key
  "Identifies a top-level form across edits, so a new check of the same form can cancel
  the old one. A def-like form is identified by its head and name. Other forms are identified
  by their start line."
  [entry]
  (let [form (:form entry)]
    (if (and (seq? form)
             (symbol? (second form))
             (contains? '#{def defn defn- defmacro defonce defmulti defprotocol defrecord deftype}
                        (first form)))
      [(first form) (second form)]
      [:line (:start-line entry)])))
