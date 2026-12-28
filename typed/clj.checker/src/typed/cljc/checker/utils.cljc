;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc typed.cljc.checker.utils
  (:refer-clojure :exclude [defrecord defprotocol])
  (:require [typed.clojure #?(:scittle :as-alias :default :as) t]
            [clojure.core.typed.util-vars #?(:scittle :as-alias :default :as) uvs]
            #?(:clj [typed.cljc.runtime.env-utils :as env-utils])
            #?(:clj [clojure.repl :as repl])
            [clojure.set :as set]))

#?(:clj (t/ann cs-gen-exn Exception))
#?(:clj (def cs-gen-exn (Exception. "Constraint generation failed.")))
#?(:scittle (def cs-gen-exn (js/Error. "Constraint generation failed.")))

(defmacro handle-cs-gen-failure [& body]
  `(try
     (do ~@body)
     (catch Exception e#
       (when-not (identical? cs-gen-exn e#)
         (throw e#)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utils

(defmacro OR
  "Like `clojure.core/or` but produces better bytecode when used with
  compile-time known booleans."
  ([] false)
  ([x] `(if ~x true false))
  ([x & next] `(if ~x true (OR ~@next))))

(defmacro AND
  "Like `clojure.core/and` but produces better bytecode when used with
  compile-time known booleans."
  ([] true)
  ([x] `(if ~x true false))
  ([x & next] `(if ~x (AND ~@next) false)))

(defmacro ann-record 
  "Like ann-record, but also adds an unchecked annotation for core.contract's generated
  nme? predicate."
  [nme fields & {:keys [maker-name]}]
  `(do ~(-> `(clojure.core.typed/ann-record ~nme ~fields)
            (with-meta (meta &form)))
       ~(-> `(clojure.core.typed/ann ~(with-meta (or maker-name (symbol (str nme "-maker"))) {:no-check true})
                                     [~@(map #(nth % 2) (partition 3 fields)) (t/Option (t/Map t/Any t/Any)) :? :-> ~nme])
            (with-meta (meta &form)))))

#?(:clj (t/def ^:const default-xor :- Long, 1))

(defn update-deftype-maker [maker compute-valAt fields meta-field clsym this cases]
  {:pre [(symbol? clsym)
         (every? vector? cases)]}
  (let [ks (map first cases)
        fset (into #{} (map keyword) fields)
        _ (assert (every? simple-keyword? ks))
        _ (assert (apply distinct? ks))
        kw->case (zipmap (map first cases)
                         (map rest cases))
        gthis (with-meta (gensym 'this) {:tag clsym})
        lookup-kw (fn [k]
                    {:pre [(simple-keyword? k)]}
                    (assert (fset k) (str "Can only update fields " fset ": " k))
                    (if-some [f (get compute-valAt k)]
                      ((eval f) gthis)
                      (list (symbol (str ".-" (name k))) gthis)))
        gchanged? (gensym 'changed)
        lcases (into {} (map (fn [k]
                               (let [c (kw->case k)
                                     _ (assert (seq c))]
                                 [k [;; local
                                     (gensym (symbol (name k)))
                                     ;; rhs
                                     `(let [prev# ~(lookup-kw k)
                                            next# (~(first c) prev# ~@(rest c))]
                                        (when-not (identical? prev# next#)
                                          (vreset! ~gchanged? true))
                                        next#)]])))
                     ks)]
    `(let [~gthis ~this
           ~gchanged? (volatile! false)
           ~@(mapcat lcases ks)]
       (if (deref ~gchanged?)
         (~maker ~@(sequence (comp
                               (map keyword)
                               (map (fn [kw]
                                      (if-let [[_ [lhs]] (find lcases kw)]
                                        lhs
                                        (lookup-kw kw)))))
                             fields)
                 (. ~gthis ~(symbol (str "-" meta-field))))
         ~gthis))))

#?(:clj (t/tc-ignore

(defmacro or-non-zero
  ([] 0)
  ([x] x)
  ([x & next]
   `(let [or# ~x]
      (if (zero? or#) (or-non-zero ~@next) or#))))

(defn ^:private inner-deftype [fields hash-field meta-field this that name-sym type-hash gs
                               maker methods* compute-valAt compare-self]
  (let [_ (assert (not-any? #(= name-sym %) (list* hash-field meta-field fields)))
        this (gensym 'this)
        gclass (gensym 'gclass)
        k (gensym 'k)
        this->field (fn [this fld]
                      {:pre [(symbol? fld)]}
                      (let [kfld (keyword fld)
                            this (vary-meta this update :tag #(or % name-sym))]
                        (if-some [f (get compute-valAt kfld)]
                          ((eval f) this)
                          `(. ~this ~(symbol (str "-" fld))))))
        ;; note: intentionally avoids condp throughout due to lack of inlining https://github.com/frenchy64/clojure/pull/13
        valAt-body `(cond
                      ~@(mapcat (fn [fld]
                                  [`(identical? ~k ~(keyword fld))
                                   (this->field this fld)])
                                fields)
                      :else (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) (str "lookup on " '~name-sym " " ~k))))]
    `(deftype ~name-sym [~@fields ~(with-meta hash-field {:unsynchronized-mutable true}) ~meta-field]
       #?@(:clj
           [clojure.lang.IHashEq
            (equals [~this ~that]
              (AND (instance? ~name-sym ~that)
                   ~@(let [that (with-meta that {:tag name-sym})]
                       (for [f fields
                             :let [f (symbol (str "-" f))]]
                         `(= (. ~that ~f)
                             (. ~this ~f))))))
            (hasheq [~this] (or (. ~this ~(symbol (str "-" hash-field)))
                                (let [h# ~(if-let [ts (seq (map (fn [f] `(hash (. ~this ~(symbol (str "-" f))))) fields))]
                                            `(bit-xor ~type-hash ~@ts)
                                            `(bit-xor ~type-hash ~default-xor))]
                                  (set! (. ~this ~(symbol (str "-" hash-field))) h#)
                                  h#)))
            (hashCode [~this] (or (. ~this ~(symbol (str "-" hash-field)))
                                  (let [h# ~(if-let [ts (seq (map (fn [f] `(hash (. ~this ~(symbol (str "-" f))))) fields))]
                                              `(bit-xor ~type-hash ~@ts)
                                              `(bit-xor ~type-hash ~default-xor))]
                                    (set! (. ~this ~(symbol (str "-" hash-field))) h#)
                                    h#)))])

       clojure.lang.IObj
       (meta [~this] (. ~this ~(symbol (str "-" meta-field))))
       ;; can use unchecked ctor
       (withMeta [~this ~gs] (new ~name-sym
                                  ~@(map #(do `(. ~this ~(symbol (str "-" %)))) fields)
                                  (. ~this ~(symbol (str "-" hash-field)))
                                  ~gs))
       clojure.lang.ILookup
       (valAt [~this ~k else#] ~valAt-body)
       (valAt [~this ~k] ~valAt-body)

       clojure.lang.IKeywordLookup
       (getLookupThunk [this# ~k]
         (let [~gclass (class this#)]
           (cond
             ~@(let [gtarget (gensym 'gtarget)
                     hinted-target (with-meta gtarget {:tag name-sym})
                     thunk (gensym 'thunk)]
                 (mapcat
                   (fn [fld]
                     (let [kfld (keyword fld)]
                       [`(identical? ~k ~kfld)
                        `(reify clojure.lang.ILookupThunk
                           (get [~thunk ~gtarget]
                             (if (identical? (class ~gtarget) ~gclass)
                               ~(this->field hinted-target fld)
                               ~thunk)))]))
                   fields))
             :else (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) (str "lookup on " '~name-sym " " ~k))))))

       #?(:cljr clojure.lang.Associative :default clojure.lang.IPersistentMap)
       (~(with-meta 'assoc {:tag #?(:cljr clojure.lang.Associative :default 'clojure.lang.IPersistentMap)}) [~this ~k ~gs]
         (cond
           ~@(mapcat (fn [fld]
                       [`(identical? ~k ~(keyword fld))
                        `(if (identical? ~gs (. ~this ~(symbol (str "-" fld))))
                           ~this ;; don't reconstruct if field is unchanged
                           (~maker ~@(map (fn [fld']
                                            (if (= fld fld')
                                              gs
                                              `(. ~this ~(symbol (str "-" fld')))))
                                          fields)
                                   (. ~this ~(symbol (str "-" meta-field)))))])
                     fields)
           :else (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) (str "assoc on " '~name-sym " " ~k)))))
       (entryAt [this# k#]
         (let [v# (.valAt this# k# this#)]
           (when-not (identical? this# v#)
             (clojure.lang.MapEntry/create k# v#))))
       (count [this#] (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) ~(str "count on " name-sym))))
       ;; hack for pr-on, don't use empty
       (empty [this#] this#)
       (~(with-meta (quote cons) #?(:cljr {:tag (quote clojure.lang.IPersistentCollection)} :default {}))  [this# e#] (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) ~(str "cons on " name-sym))))
       (equiv [~this ~that]
         (AND (instance? ~name-sym ~that)
              ~@(let [that (with-meta that {:tag name-sym})]
                  (for [f fields
                        :let [f (symbol (str "-" f))]]
                    `(= (. ~that ~f)
                        (. ~this ~f))))))
       (containsKey [this# k#] (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) ~(str "containsKey on " name-sym))))
       (seq [~this] (seq [~@(map #(list `new `clojure.lang.MapEntry (keyword %) `(. ~this ~(symbol (str "-" %))))
                                 fields)]))

       #?(:clj (iterator [this#] (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) ~(str "iterator on " name-sym)))))
       #?(:clj (without [this# k#] (throw (#?(:cljr NotSupportedException. :default UnsupportedOperationException.) ~(str "without on " name-sym)))))

       #?(:cljr System.IComparable
          :default Comparable)
       (#?(:cljr CompareTo :default compareTo) [~this ~that]
         (if (= ~this ~that)
           0
           (if (instance? ~name-sym ~that)
             (or-non-zero
               ~@(map (fn [field]
                        (let [coerce (get compare-self field `identity)]
                          `(compare (~coerce ~(this->field this field))
                                    (~coerce ~(this->field that field)))))
                      fields))
             (compare (#?(:cljr .FullName :default .getName) (class ~this))
                      (#?(:cljr .FullName :default .getName) (class ~that))))))

       ~@methods*)))

(defn emit-deftype [original-ns def-kind name-sym fields invariants {methods* :methods :keys [computed-fields ctor-meta compute-valAt compare-self] :as opt}]
  (assert (symbol? name-sym))
  (let [classname (with-meta (symbol (str (namespace-munge *ns*) "." name-sym)) (meta name-sym))
        ->ctor (symbol (-> *ns* ns-name str) (str "->" name-sym))
        maker (with-meta (or (:maker-name opt)
                             (symbol (str name-sym "-maker")))
                         ctor-meta)
        qmaker (symbol (-> *ns* ns-name name) (name maker))
        _ (assert (apply distinct? maker fields))
        pred (or (:pred-name opt) (symbol (str name-sym "?")))
        this (gensym)
        that (gensym)
        gs (gensym)
        type-hash (hash classname)
        meta-field '_meta
        hash-field '_hash;
        assertions (map #(do `(assert ~% [~@fields])) invariants)]
    `(do
       (declare ~maker)
       ~(inner-deftype fields hash-field meta-field this that name-sym type-hash gs
                       maker methods* compute-valAt compare-self)

       (swap! ~(symbol (str original-ns) (str "all-" def-kind "s")) conj '~classname)

       (alter-meta! (var ~->ctor) assoc :private true)

       (t/ann ~pred (t/Pred ~name-sym))
       (defn ~pred
         {:inline (fn [a#] (list 'instance? '~(with-meta classname nil) a#))}
         [a#]
         (instance? ~name-sym a#))

       (let [gcompute-valAt# ~compute-valAt]
         (defmacro ~(symbol (str "update-" (name name-sym)))
           [this# & cases#]
           (update-deftype-maker '~qmaker gcompute-valAt# '~fields '~meta-field '~classname this# cases#)))

       (defn ~maker
         ([~@fields]
          (let [~@computed-fields]
            ~@assertions
            (~->ctor ~@fields nil nil)))
         ([~@fields meta#]
          (let [~@computed-fields]
            ~@assertions
            (~->ctor ~@fields nil meta#)))))))

(defmacro mk [original-ns def-kind name-sym fields invariants & {:keys [methods computed-fields maker-name] :as opts}]
  (when-not (resolve name-sym)
    (let [unannotated-fields (loop [out []
                                    fields (seq fields)]
                               (if (nil? fields)
                                 out
                                 (let [fst (first fields)]
                                   (if (keyword? fst)
                                     (recur out (nnext fields))
                                     (recur (conj out fst) (next fields))))))]
      `(t/tc-ignore
         (ann-record ~name-sym ~fields
                     ~@(when maker-name [:maker-name maker-name]))
         (env-utils/invalidate-parsed-types!)
         ~(emit-deftype original-ns def-kind name-sym unannotated-fields invariants opts)))))

(defmacro defspecial [name]
  (let [all-entries (symbol (str "all-" name "s"))]
    `(do (defn ~(symbol (str name "="))
           [t1# t2#]
           (= t1# t2#))
         (defn ~(symbol (str name "<"))
           [t1# t2#]
           (neg? (compare t1# t2#)))
         (def ~all-entries (atom #{}))
         (defmacro ~(with-meta (symbol (str "def-" name))
                               {::t/ignore true})
           [name# fields# doc# invariants# & opts#]
           `(mk ~'~(ns-name *ns*)
                ~'~name
                ~name# 
                ~fields# 
                ~invariants# 
                ~@opts#)))))

(defspecial type)
(defspecial proposition)
(defspecial object)
(defspecial path)

))

#?(:scittle (do

(defn- emit-deftype-scittle
  "Emits a deftype for Scittle. The type implements the ClojureScript protocols
  IEquiv, IHash, IMeta, IWithMeta, ILookup and IComparable, which are what the JVM
  version gets from clojure.lang.IHashEq, IObj, ILookup and Comparable. Its
  constructor is ->name-sym. Fields are read as locals inside its methods."
  [original-ns def-kind name-sym fields invariants {methods* :methods :keys [computed-fields ctor-meta compute-valAt compare-self] :as opt}]
  (assert (symbol? name-sym))
  (let [->ctor (symbol (str "->" name-sym))
        maker (with-meta (or (:maker-name opt) (symbol (str name-sym "-maker")))
                         ctor-meta)
        pred (or (:pred-name opt) (symbol (str name-sym "?")))
        this (gensym 'this)
        that (gensym 'that)
        gs (gensym 'gs)
        k (gensym 'k)
        else* (gensym 'else)
        acc (gensym 'acc)
        ax (gensym 'x)
        ay (gensym 'y)
        meta-field '_meta
        assertions (map #(do `(assert ~% [~@fields])) invariants)
        ;; The value of field fld of obj: the local when obj is this, a computed
        ;; lookup when there is one, and otherwise a field access.
        field-of (fn [obj fld]
                   (cond
                     (contains? compute-valAt (keyword fld)) ((eval (get compute-valAt (keyword fld))) obj)
                     (= obj this) (symbol (str fld))
                     :else (list '. obj (symbol (str "-" fld)))))]
    `(do
       (declare ~maker)
       (deftype ~name-sym [~@fields ~meta-field]
         ~'IEquiv
         (~'-equiv [~this ~that]
           (boolean (and (instance? ~name-sym ~that)
                         ~@(for [f fields]
                             `(= ~(field-of this f) ~(field-of that f))))))
         ~'IHash
         (~'-hash [~this] (hash [~@(map #(field-of this %) fields)]))
         ~'IMeta
         (~'-meta [~this] ~meta-field)
         ~'IWithMeta
         (~'-with-meta [~this ~gs] (~->ctor ~@(map #(field-of this %) fields) ~gs))
         ~'ILookup
         ;; Like the JVM version, a key that is not a field throws, even with a default.
         (~'-lookup [~this ~k]
           (case ~k
             ~@(mapcat (fn [f] [(keyword f) (field-of this f)]) fields)
             (throw (ex-info (str "lookup on " '~name-sym " " ~k) {}))))
         (~'-lookup [~this ~k ~else*]
           (case ~k
             ~@(mapcat (fn [f] [(keyword f) (field-of this f)]) fields)
             (throw (ex-info (str "lookup on " '~name-sym " " ~k) {}))))
         ~'IComparable
         (~'-compare [~this ~that]
           (if (= ~this ~that)
             0
             (if (instance? ~name-sym ~that)
               (reduce (fn [~acc [~ax ~ay]] (if (zero? ~acc) (compare ~ax ~ay) ~acc)) 0
                       [~@(for [f fields
                                :let [coerce (get compare-self f 'identity)]]
                            `[(~coerce ~(field-of this f)) (~coerce ~(field-of that f))])])
               (compare (str (type ~this)) (str (type ~that))))))
         ~@methods*)
       (swap! ~(symbol (str original-ns) (str "all-" def-kind "s")) conj '~name-sym)
       (defn ~pred [a#] (instance? ~name-sym a#))
       (let [gcompute-valAt# ~compute-valAt]
         (defmacro ~(symbol (str "update-" (name name-sym)))
           [this# & cases#]
           (update-deftype-maker '~maker gcompute-valAt# '~fields '~meta-field '~name-sym this# cases#)))
       (defn ~maker
         ([~@fields]
          (let [~@computed-fields]
            ~@assertions
            (~->ctor ~@fields nil)))
         ([~@fields meta#]
          (let [~@computed-fields]
            ~@assertions
            (~->ctor ~@fields meta#)))))))

(defmacro mk-scittle
  "The Scittle counterpart of `mk`: defines the type `name-sym` unless it is already defined."
  [original-ns def-kind name-sym fields invariants & {:keys [methods computed-fields maker-name] :as opts}]
  (when-not (resolve name-sym)
    (let [unannotated-fields (loop [out []
                                    fields (seq fields)]
                               (if (nil? fields)
                                 out
                                 (let [fst (first fields)]
                                   (if (keyword? fst)
                                     (recur out (nnext fields))
                                     (recur (conj out fst) (next fields))))))]
      (emit-deftype-scittle original-ns def-kind name-sym unannotated-fields invariants opts))))

(defmacro defspecial
  "Defines the registry of types, propositions, objects or paths `name`, and the
  macro def-<name> that defines one, as the JVM version does."
  [name]
  (let [all-entries (symbol (str "all-" name "s"))]
    `(do (defn ~(symbol (str name "="))
           [t1# t2#]
           (= t1# t2#))
         (defn ~(symbol (str name "<"))
           [t1# t2#]
           (neg? (compare t1# t2#)))
         (def ~all-entries (atom #{}))
         (defmacro ~(with-meta (symbol (str "def-" name))
                               {::t/ignore true})
           [name# fields# doc# invariants# & opts#]
           `(mk-scittle ~'~(ns-name *ns*)
                        ~'~name
                        ~name#
                        ~fields#
                        ~invariants#
                        ~@opts#)))))

(defspecial type)
(defspecial proposition)
(defspecial object)
(defspecial path)

(defn pad-right
  "Pad s with v until length cnt."
  [cnt s v]
  {:pre [(integer? cnt)
         (<= (count s) cnt)]
   :post [(= cnt (count %))]}
  (concat s
          (repeat (- cnt (count s)) v)))

))

#?(:clj (t/ann typed-ns-opts [t/Any -> t/Any]))
(defn typed-ns-opts [ns]
  (-> ns meta :core.typed))

#?(:clj (t/ann demunge-ns [(t/U t/Sym t/Str) -> t/Sym]))
#?(:clj (defn demunge-ns [nsym]
  (symbol (repl/demunge (str nsym)))))
#?(:scittle (defn demunge-ns [nsym]
  (symbol (str nsym))))

#?(:clj (t/tc-ignore
;; multimethods for dispatching on special forms like (do ::special-form ::foobar ...)
(defn internal-dispatch-val [expr]
  (:form (second (:statements expr))))


(defmacro special-do-op
  "Define a multimethod that takes an expr and an expected type
  and dispatches on the second statement"
  [kw nme]
  `(defmulti ~nme (fn [expr# _expected# _opts#] (internal-dispatch-val expr#))))

(defn internal-form? [expr kw]
  (= kw (:form (first (:statements expr)))))

(defn ns? [n]
  (instance? clojure.lang.Namespace n))

(def expr-type ::expr-type)

(t/ann tc-warning [t/Any t/Any :-> nil])
(defn tc-warning [msg opts]
  {:pre [(map? opts)]}
  (let [env (::uvs/current-env opts)]
    (binding [*out* *err*]
      (println 
        (str "WARNING (" (:file env) ":" (:line env) 
             (when-let [col (:column env)]
               (str ":" col))
             "): " msg))
      (flush))))

(defn- trace? [] (= "true" (#?(:cljr System.Environment/GetEnvironmentVariable :default System/getProperty) "typed.cljc.checker.utils.trace")))

(defmacro trace [ss opts]
  (when (trace?)
    `(let [opts# ~opts]
       (when (::uvs/trace opts#)
         (println
           "TRACE: " 
           " "
           (get-in opts# [::uvs/current-env :line])
           ~ss)))))

(defmacro trace-when [p ss opts]
  (when (trace?)
    `(let [opts# ~opts]
       (when (::uvs/trace opts#)
         (when ~p
           (println 
             "TRACE: " 
             " "
             (get-in opts# [::uvs/current-env :line])
             ~ss))))))

(defmacro trace-when-let [p ss opts]
  (when (trace?)
    `(let [opts# ~opts]
       (when (::uvs/trace opts#)
         (when-let ~p
           (println 
             "TRACE: "
             " "
             (get-in opts# [::uvs/current-env :line])
             ~ss))))))

(defn pad-right
  "Pad s with v until length cnt."
  [^long cnt s v]
  {:pre [(integer? cnt)
         (<= (count s) cnt)]
   :post [(= cnt (count %))]}
  (concat s
          (repeat (- cnt (count s)) v)))

(defn core-typed-ns-meta 
  "Returns the :core.typed entry in the given namespace's
  metadata"
  [ns]
  {:pre [(instance? clojure.lang.Namespace ns)]}
  (-> ns meta :core.typed))

(defn ns-has-feature? [ns k]
  (-> (core-typed-ns-meta ns)
      :features
      (contains? k)))

(defn should-runtime-check-ns?
  [ns]
  (ns-has-feature? ns :runtime-check))

(defn should-runtime-infer-ns?
  [ns]
  (ns-has-feature? ns :runtime-infer))

(defn expr->checker [expr]
  (get-in expr ))
))
