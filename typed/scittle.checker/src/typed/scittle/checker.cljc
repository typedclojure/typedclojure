;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker
  "A type checker for Scittle forms. MVP: it infers the types of constants,
  vectors and annotated symbols, and checks them against an expected type.

  Types are plain data:
    Any, Nothing, Nil, Boolean, Long, Double, String, Keyword, Symbol  symbols
    (Value v)     the singleton type of the constant v
    (Vector t)    a vector whose elements all have type t
    (U t ...)     a union

  Type syntax, as written in `ann`, uses the same forms without `Value`'s
  quoting: (Value 1), (Vector Long), (U Long String)."
  (:require [typed.scittle.analyzer :as an]
            [typed.scittle.runtime :as rt]))

(def ^:private atomic-types
  '#{Any Nothing Nil Boolean Long Double String Keyword Symbol})

(defn- parse-type
  "Parses the type syntax `syn` into a type. Throws an ex-info for unknown syntax."
  [syn]
  (cond
    (contains? atomic-types syn) syn

    (and (seq? syn) (= 'Value (first syn)) (= 2 (count syn)))
    (list 'Value (second syn))

    (and (seq? syn) (= 'Vector (first syn)) (= 2 (count syn)))
    (list 'Vector (parse-type (second syn)))

    (and (seq? syn) (= 'U (first syn)))
    (apply list 'U (map parse-type (rest syn)))

    :else
    (throw (ex-info (str "Unsupported type syntax: " (pr-str syn)) {:syntax syn}))))

(defn- ctor
  "The constructor of the type `t` (Value, Vector or U), or nil for an atomic type."
  [t]
  (when (seq? t) (first t)))

(defn- base-type
  "The atomic type of the constant `v`."
  [v]
  (cond
    (nil? v) 'Nil
    (boolean? v) 'Boolean
    (integer? v) 'Long
    (number? v) 'Double
    (string? v) 'String
    (keyword? v) 'Keyword
    (symbol? v) 'Symbol
    :else 'Any))

(defn- union
  "The union of the types `ts`, without Nothing or duplicates."
  [ts]
  (let [ts (distinct (remove #{'Nothing} ts))]
    (case (count ts)
      0 'Nothing
      1 (first ts)
      (apply list 'U ts))))

(defn subtype?
  "True when the type `s` is a subtype of `t`."
  [s t]
  (cond
    (= t 'Any) true
    (= s 'Nothing) true
    (= s t) true
    (= 'U (ctor s)) (every? #(subtype? % t) (rest s))
    (= 'U (ctor t)) (boolean (some #(subtype? s %) (rest t)))
    (= 'Value (ctor s)) (if (= 'Value (ctor t))
                          (= (second s) (second t))
                          (subtype? (base-type (second s)) t))
    (and (= 'Vector (ctor s)) (= 'Vector (ctor t))) (subtype? (second s) (second t))
    :else false))

(defmulti infer
  "Infers the type of an AST node from an/analyze, dispatching on its ::op
  (eg :typed.cljc.analyzer/const), as typed.cljc.analyzer's nodes do. Each
  method returns a type."
  :typed.cljc.analyzer/op)

(defmethod infer :typed.cljc.analyzer/const [{:keys [val]}]
  (list 'Value val))

(defmethod infer :typed.cljc.analyzer/vector [{:keys [items]}]
  (list 'Vector (union (map infer items))))

(defmethod infer :typed.scittle.analyzer/var [{:keys [var]}]
  (if-let [syn (rt/annotation var)]
    (parse-type syn)
    (throw (ex-info (str "No annotation for " var) {:var var}))))

(defmethod infer :default [{:keys [op form]}]
  (throw (ex-info (str "No type checking for " op " in " (pr-str form)) {:op op})))

(defn- error-message [e]
  (or (ex-message e) (str e)))

(defn check-form
  "Type checks `form`.

  With one argument, returns {:type T}, the type of the form.

  With `expected`, the type syntax of the expected type, returns {:type T} when
  T is a subtype of expected, and otherwise {:type T :error msg}. Any analysis
  or checking failure returns {:error msg}."
  ([form]
   (try
     {:type (infer (an/analyze form))}
     (catch #?(:clj Exception :cljs :default) e
       {:error (error-message e)})))
  ([form expected]
   (try
     (let [{:keys [type] :as result} (check-form form)
           expected-type (parse-type expected)]
       (cond
         (:error result) result
         (subtype? type expected-type) result
         :else {:type type
                :error (str "Type mismatch: expected " (pr-str expected-type)
                            ", got " (pr-str type))}))
     (catch #?(:clj Exception :cljs :default) e
       {:error (error-message e)}))))
