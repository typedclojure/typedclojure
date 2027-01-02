;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc typed.clj.checker.subtype
  "Use [[subtype?]] to check if s <: t, and [[subtype-proposition?]] for filters."
  (:refer-clojure :exclude [every? #?(:clj requiring-resolve) repeatedly some #?@(:scittle [class?])])
  (:require [clojure.core.typed.coerce-utils :as coerce]
            [clojure.core.typed.current-impl :as impl]
            [typed.clj.runtime.yield :as yield]
            [clojure.core.typed.errors :as err]
            [clojure.string :as str]
            [typed.cljc.runtime.perf-utils :refer [vrepeatedly every? some]]
            [clojure.set :as set]
            [clojure.core.typed.util-vars :as vs]
            #?(:clj [io.github.frenchy64.fully-satisfies.requiring-resolve :refer [requiring-resolve]])
            [typed.cljc.checker.check :as check]
            [typed.clj.checker.assoc-utils :as assoc-u]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.proposition-ops :as fops]
            [typed.cljc.checker.proposition-rep :as fr]
            [typed.cljc.checker.free-ops :as free-ops]
            [typed.cljc.checker.frees :as frees]
            [typed.cljc.checker.indirect-ops :as ind]
            [typed.cljc.checker.object-rep :as orep]
            [typed.cljc.checker.path-rep :as pth-rep]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u :refer [AND OR]])
  (:import (typed.cljc.checker.type_rep Poly TApp F FnIntersection Intersection
                                        NotType AssocType DissocType
                                        RClass Bounds HSequential HeterogeneousMap
                                        Protocol JSObj B F Top NotType SymbolicClosure
                                        TopKwArgsSeq TopHSequential MergeType Wildcard MatchType
                                        GetType JSNumber FnIntersection JSBoolean JSSymbol JSString JSNull JSUndefined
                                        Regex CountRange Instance DataType Result TypeFn
                                        Satisfies HSet Value Union Name Unchecked TCError TypeOf
                                        CLJSInteger Mu TopFunction Function DottedPretype Scope JSNominal KwArgs
                                        KwArgsSeq HSequential KwArgsArray ArrayCLJS JSObject)
           #?(:clj (typed.cljc.checker.type_rep PrimitiveArray))))

#?(:clj (set! *warn-on-reflection* true))

(defn ^:private gen-repeat [times repeated]
  (reduce into [] (repeat times repeated)))

(defn ^:private every?'
  "Like `every?`, but supports varargs."
  ([f coll]
   (reduce (fn [acc e]
             (if (f e)
               true
               (reduced false)))
           true
           coll))
  ([f c1 c2]
   (loop [s1 (seq c1) s2 (seq c2)]
     (or (not (and s1 s2))
         (and (boolean (f (first s1) (first s2)))
              (recur (next s1) (next s2))))))
  ([f c1 c2 c3]
   (loop [s1 (seq c1) s2 (seq c2) s3 (seq c3)]
     (or (not (and s1 s2 s3))
         (and (boolean (f (first s1) (first s2) (first s3)))
              (recur (next s1) (next s2) (next s3))))))
  ([f c1 c2 c3 c4]
   (loop [s1 (seq c1) s2 (seq c2) s3 (seq c3) s4 (seq c4)]
     (or (not (and s1 s2 s3 s4))
         (and (boolean (f (first s1) (first s2) (first s3) (first s4)))
              (recur (next s1) (next s2) (next s3) (next s4))))))
  ([f c1 c2 c3 c4 & colls]
   (loop [ss (list* (seq c1) (seq c2) (seq c3) (seq c4) (map seq colls))]
     (or (not (every?' identity ss))
         (and (boolean (apply f (map first ss)))
              (recur (map next ss)))))))

;(defalias Seen Any)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Subtype

;[Type Type -> nil]
(defmacro ^:private report-not-subtypes [s t]
  `(do ;(prn "not" ~s ~t)
       nil))

;keeps track of currently seen subtype relations for recursive types.
;(Nilable (Set [Type Type]))
;; nil => not subtyping
;; set => subtyping, contains the 'seen' pairs since the last subtype? call.
;;        internal functions like subtypeA* don't update *sub-current-seen*.
(defn currently-subtyping? [{::keys [sub-current-seen] :as opts}]
  (some? sub-current-seen))

(declare subtypeA* supertype-of-one-arr subtypes*-varargs subtype?)

(defmacro ^:private do-top-level-subtype-using [f & args]
  ;; maintain sub-current-seen for subtyping checks that span
  ;; beyond just this file (eg., subtyping => cs-gen => subtyping)
  (let [opts (last args)
        args (butlast args)]
    (assert (= 'opts opts) opts)
    `(let [opts# ~opts
           f# (fn [A# opts#] (~f A# ~@args opts#))]
       (assert (not (::vs/under-scope opts#)))
       (if-some [A# (::sub-current-seen opts#)]
         (f# A# opts#)
         (let [A# #{}]
           (f# A# (assoc opts# ::sub-current-seen A#)))))))

;[(t/Vec Type) (t/Vec Type) Type -> Boolean]
(defn subtypes-varargs?
  "True if argtys are under dom"
  [argtys dom rst kws opts]
  (boolean
    (do-top-level-subtype-using
      subtypes*-varargs argtys dom rst kws opts)))

(defn subtypes-prest?
  "True if argtys are under dom and prest"
  [argtys dom prest opts]
  (let [dom-count (count dom)
        [argtys-dom argtys-rest] (split-at dom-count argtys)]
    (boolean
      (and (do-top-level-subtype-using
             subtypes*-varargs (vec argtys-dom) dom nil nil opts)
           (do-top-level-subtype-using
             subtypeA* (r/-hvec (vec argtys-rest) {} opts) prest opts)))))

;subtype and subtype? use sub-current-seen for remembering types (for Rec)
;subtypeA* takes an extra argument (the current-seen subtypes), called by subtype
;
; In short, only call subtype (or subtype?)

(declare subtype-proposition*)

;[Type Type -> Boolean]
(defn subtype? [s t opts]
  {:post [(boolean? %)]}
  (yield/yield-point opts ::subtype?)
  (letfn [(do-subtype []
            (boolean
              (do-top-level-subtype-using subtypeA* s t opts)))]
    (if true ;; true == disable cache
      (do-subtype)
      (let [{::keys [subtype-cache]} opts]
        (if-let [[_ res] (when subtype-cache (find @subtype-cache [s t]))]
          res
          (let [res (do-subtype)]
            (when-not (currently-subtyping? opts)
              (some-> subtype-cache (swap! assoc [s t] res)))
            res))))))

(defn subtype-proposition? [f1 f2 opts]
  (boolean
    (do-top-level-subtype-using
      subtype-proposition* f1 f2 opts)))

(declare subtype-type-proposition* subtype-not-type-proposition*)

(defn subtype-type-proposition? [f1 f2 opts]
  (boolean
    (do-top-level-subtype-using
      subtype-type-proposition* f1 f2 opts)))

(defn subtype-not-type-proposition? [f1 f2 opts]
  (boolean
    (do-top-level-subtype-using
      subtype-not-type-proposition* f1 f2 opts)))

;[(Map Symbol Bounds) (Map Symbol Bounds) (t/Seqable Type) (t/Seqable Type)
;  -> Boolean]
(defn unify [X Y S T R opts]
  (boolean 
    (u/handle-cs-gen-failure
      (ind/infer X Y S T R opts))))

(declare protocol-extenders
         subtype-datatypes-or-records subtype-Result #?@(:scittle [] :default [subtype-PrimitiveArray])
         subtype-CountRange subtype-TypeFn subtype-RClass subtype-rclass-or-datatype-with-protocol
         subtype-datatype-rclass subtype-TApp
         subtype-Satisfies has-Type-kind?)

(defn subtype-HSet [A s t]
  {:pre [(r/HSet? s)
         (r/HSet? t)]}
  (if (and (= (:fixed s) (:fixed t))
           (:complete? s)
           (:complete? t))
    A
    (report-not-subtypes s t)))

;; TODO add repeat support
(defn subtype-compatible-HSequential [A s t opts]
  {:pre [(r/HSequential? s)
         (r/HSequential? t)
         (r/compatible-HSequential-kind? (:kind s) (:kind t))]}
  (let [subtypeA* #(subtypeA* A %1 %2 opts)]
  (if (and (cond
             ; simple case, no rest, drest, repeat types
             (and (not-any? :rest [s t])
                  (not-any? :drest [s t])
                  (not-any? :repeat [s t]))
             (let []
               (and (= (count (:types s))
                       (count (:types t)))
                    (every?' subtypeA* (:types s) (:types t))))

             ; repeat on left
             (and (:repeat s)
                  (not (:drest t)))
             (let [s-types (:types s)
                   t-types (:types t)
                   s-types-count (count s-types)
                   t-types-count (count t-types)]
               (cond
                 (:rest t)
                 (and (= 1 s-types-count)
                      (every?' subtypeA*
                               (repeat (first s-types))
                               t-types)
                      (subtypeA* (first s-types) (:rest t)))

                 ; both s & t have :repeat
                 (:repeat t)
                 (and (<= t-types-count
                          s-types-count)
                      (zero? (rem s-types-count
                                  t-types-count))
                      (every?' subtypeA*
                               s-types
                               (gen-repeat (/ (count s-types)
                                              (count t-types))
                                           t-types)))

                 ; nothing on right
                 :else
                 false))

             ; repeat on right
             (and (:repeat t)
                  (not (:drest s)))
             (let [s-types (:types s)
                   t-types (:types t)
                   s-types-count (count s-types)
                   t-types-count (count t-types)]
               (if (:rest s)
                 (and (= 1 t-types-count)
                      (every?' subtypeA*
                               s-types
                               (repeat (first t-types)))
                      (subtypeA* (:rest s) (first t-types)))

                 ; nothing on left
                 (and (or (zero? s-types-count)
                          (<= t-types-count
                              s-types-count))
                      (if (zero? (rem s-types-count
                                      t-types-count))
                        (every?' subtypeA*
                                 s-types
                                 (gen-repeat (/ s-types-count
                                                t-types-count)
                                             t-types))
                        false))))

             ; rest on right
             (and (:rest t)
                  (not ((some-fn :drest :repeat) s)))
             (and (>= (count (:types s))
                      (count (:types t)))
                  (or (not (:rest s))
                      (subtypeA* (:rest s) (:rest t)))
                  ;pad t to the right
                  (every?' subtypeA*
                           (:types s)
                           (concat (:types t)
                                   (repeat (- (count (:types s)) (count (:types t)))
                                           (:rest t)))))

             (and (:drest s)
                  (:rest t))
             (and
               (every?' subtypeA*
                        (:types s)
                        (concat (:types t)
                                (repeat (- (count (:types s)) (count (:types t)))
                                        (:rest t))))
               (r/Top? (:rest t)))

             ;TODO other cases
             :else nil)
           ; ignore interesting results
           (every?' (fn _hvec1 [f1 f2]
                      (or (= (fops/-FS fr/-top fr/-top) f2)
                          (= f1 f2)))
                    (:fs s) (:fs t))
           ; ignore interesting results
           (every?' (fn _hvec2 [o1 o2]
                      (or (orep/EmptyObject? o2)
                          (= o1 o2)))
                    (:objects s) (:objects t)))
    A
    (report-not-subtypes s t))))

(defn simplify-In [t opts]
  {:pre [(r/Intersection? t)]}
  (:types t)
  ;; very slow
  #_
  (let [mi (c/In (:types t) opts)]
    (if (r/Intersection? mi)
      (:types mi)
      [mi])))

(defn subtype-symbolic-closure
  "Return A if symbolic closure s is a subtype of t, otherwise nil."
  [A s t {::check/keys [check-expr] :as opts}]
  {:pre [(set? A)
         (r/SymbolicClosure? s)
         (r/AnyType? t)]
   :post [((some-fn nil? set?) %)]}
  ;(prn :subtype-symbolic-closure s t)
  (let [type-errors (err/-init-type-errors)]
    (when (try (check-expr (:fexpr s) (r/ret t)
                           (-> opts
                               (assoc ::vs/type-errors type-errors)
                               (assoc ::sub-current-seen A)
                               (into (select-keys (:opts s) [::vs/lexical-env]))))
               (catch #?(:scittle :default :default clojure.lang.ExceptionInfo) e ; non-ex-info is rethrown below either way
                 ;(prn e) ;;tmp
                 (when-not (-> e ex-data err/tc-error?)
                   (throw e))))
      ;(prn @type-errors) ;;tmp
      (when (empty? @type-errors)
        A))))

(defn check-symbolic-closure
  "Check symbolic closure s against type t (propagating all errors to caller),
  returning the checked expression."
  [{{::vs/keys [lexical-env]} :opts :as s} t {::check/keys [check-expr] :as opts}]
  {:pre [(r/SymbolicClosure? s)
         (r/AnyType? t)]
   :post [(-> % u/expr-type r/TCResult?)]}
  ;(prn :check-symbolic-closure s t)
  (check-expr (:fexpr s) (r/ret t)
              ;; keep :type-errors
              ;; hmm, additional error msg context needed to orient the user
              ;; to the problem? symbolic closure will be blamed
              (assoc opts ::vs/lexical-env lexical-env)))

(declare subtype-regex-cat)

(defn flatten-alt-types
  "Recursively flatten nested alt types into a single list of alternatives.
  (alt Int) => [Int]
  (alt Int (alt Str Bool)) => [Int Str Bool]"
  [types]
  (mapcat (fn [t]
            (if (and (r/Regex? t) (= :alt (:kind t)))
              (flatten-alt-types (:types t))
              [t]))
          types))

(defn subtype-regex [A s t opts]
  {:pre [(r/Regex? s)
         (r/Regex? t)]}
  (let [subtypeA* #(subtypeA* A %1 %2 opts)]
    (letfn [(subtype-type-or-regex [s t]
              (cond
                (and (r/Regex? s) (r/Regex? t))
                (subtype-regex A s t opts)
                
                (and (r/Type? s) (r/Type? t))
                (subtypeA* s t)
                
                (and (r/Type? s) (r/Regex? t))
                ;; Type can be subtype of alt if it matches one alternative
                ;; Don't flatten here - check against direct alternatives
                ;; Handle both Type and Regex alternatives recursively
                (when (= :alt (:kind t))
                  (some (fn [t-alt]
                          (subtype-type-or-regex s t-alt))
                        (:types t)))
                
                :else nil))]
      (let [s-kind (:kind s)
            t-kind (:kind t)
            s-types (:types s)
            t-types (:types t)]
    (cond
      ;; alt on left: s is a union, each alternative must be subtype of t
      (= :alt s-kind)
      ;; Flatten when comparing alt-to-alt or alt-to-anything at top level
      (let [flattened-s-types (flatten-alt-types s-types)]
        (if (every? (fn [s-alt] (subtype-type-or-regex s-alt t)) flattened-s-types)
          A
          (report-not-subtypes s t)))
      
      ;; alt on right (but not on left): s must be subtype of at least one alternative
      (and (= :alt t-kind) (not= :alt s-kind))
      ;; Flatten the right side for proper nested alt handling
      (let [flattened-t-types (flatten-alt-types t-types)]
        (if (some (fn [t-alt] (subtype-type-or-regex s t-alt)) flattened-t-types)
          A
          (report-not-subtypes s t)))
      
      ;; * on left and right: check inner types match
      (and (= :* s-kind) (= :* t-kind))
      (let [inner-s (first s-types)
            inner-t (first t-types)]
        (if (subtype-type-or-regex inner-s inner-t)
          A
          (report-not-subtypes s t)))
      
      ;; + on left and right: check inner types match
      (and (= :+ s-kind) (= :+ t-kind))
      (let [inner-s (first s-types)
            inner-t (first t-types)]
        (if (subtype-type-or-regex inner-s inner-t)
          A
          (report-not-subtypes s t)))
      
      ;; ? on left and right: check inner types match
      (and (= :? s-kind) (= :? t-kind))
      (let [inner-s (first s-types)
            inner-t (first t-types)]
        (if (subtype-type-or-regex inner-s inner-t)
          A
          (report-not-subtypes s t)))
      
      ;; Cross-kind subtyping: + <: * (one-or-more is subtype of zero-or-more)
      (and (= :+ s-kind) (= :* t-kind))
      (let [inner-s (first s-types)
            inner-t (first t-types)]
        (if (subtype-type-or-regex inner-s inner-t)
          A
          (report-not-subtypes s t)))
      
      ;; Cross-kind subtyping: ? <: * (zero-or-one is subtype of zero-or-more)
      (and (= :? s-kind) (= :* t-kind))
      (let [inner-s (first s-types)
            inner-t (first t-types)]
        (if (subtype-type-or-regex inner-s inner-t)
          A
          (report-not-subtypes s t)))
      
      ;; Cross-kind: cat that looks like + <: *
      ;; (cat T (* T)) <: (* T) when + expands to cat
      (and (= :cat s-kind) (= :* t-kind) (= 2 (count s-types)))
      (let [[s-first s-second] s-types
            inner-t (first t-types)]
        (if (and (r/Regex? s-second)
                 (= :* (:kind s-second))
                 (subtype-type-or-regex s-first inner-t)
                 (subtype-type-or-regex (first (:types s-second)) inner-t))
          A
          (report-not-subtypes s t)))
      
      ;; cat-cat: pattern matching with potential regex operators in t
      (and (= :cat s-kind) (= :cat t-kind))
      (subtype-regex-cat A s-types t-types opts subtype-type-or-regex)
      
      ;; Other cases not yet implemented
      :else (report-not-subtypes s t))))))

(defn subtype-regex-cat [A s-types t-types opts subtype-type-or-regex]
  "Match s-types (concrete sequence) against t-types (pattern that may contain regex operators)."
  ;; Helper to consume matching elements greedily
  (letfn [(consume-matching [s-idx inner-t]
            ;; Returns the index after consuming all matching elements
            (loop [idx s-idx]
              (if (>= idx (count s-types))
                idx
                (let [s-e (nth s-types idx)
                      matches? (subtype-type-or-regex s-e inner-t)]
                  (if matches?
                    (recur (inc idx))
                    idx)))))]
    ;; Try to match s-types against the pattern in t-types
    (loop [s-idx 0
           t-idx 0]
      (cond
        ;; Both exhausted - success
        (and (>= s-idx (count s-types))
             (>= t-idx (count t-types)))
        A
        
        ;; t exhausted but s has more - fail
        (>= t-idx (count t-types))
        (report-not-subtypes {:cat s-types} {:cat t-types})
        
        ;; s exhausted but t has more - check if remaining t elements are optional
        (>= s-idx (count s-types))
        (let [t-elem (nth t-types t-idx)]
          (if (and (r/Regex? t-elem)
                   (#{:* :?} (:kind t-elem)))
            ;; Optional element, skip it
            (recur s-idx (inc t-idx))
            ;; Required element but no more s - fail
            (report-not-subtypes {:cat s-types} {:cat t-types})))
        
        ;; Both have elements - try to match
        :else
        (let [t-elem (nth t-types t-idx)
              s-elem (when (< s-idx (count s-types)) (nth s-types s-idx))]
          (cond
            ;; t-elem is a * regex - match zero or more (but only if s-elem is not also a * regex)
            (and (r/Regex? t-elem) 
                 (= :* (:kind t-elem))
                 (not (and (r/Regex? s-elem) (= :* (:kind s-elem)))))
            (let [inner-t (first (:types t-elem))
                  ^long new-s-idx (consume-matching s-idx inner-t)]
              (recur (long new-s-idx) (inc t-idx)))
            
            ;; t-elem is a + regex - match one or more (but only if s-elem is not also a + regex)
            (and (r/Regex? t-elem) 
                 (= :+ (:kind t-elem))
                 (not (and (r/Regex? s-elem) (= :+ (:kind s-elem)))))
            (let [inner-t (first (:types t-elem))]
              (if (>= s-idx (count s-types))
                ;; Need at least one element
                (report-not-subtypes {:cat s-types} {:cat t-types})
                (let [s-e (nth s-types s-idx)
                      matches? (subtype-type-or-regex s-e inner-t)]
                  (if-not matches?
                    (report-not-subtypes {:cat s-types} {:cat t-types})
                    ;; Matched one, now consume greedily like *
                    (let [^long new-s-idx (consume-matching (inc s-idx) inner-t)]
                      (recur (long new-s-idx) (inc t-idx)))))))
            
            ;; t-elem is a ? regex - match zero or one (but only if s-elem is not also a ? regex)
            (and (r/Regex? t-elem) 
                 (= :? (:kind t-elem))
                 (not (and (r/Regex? s-elem) (= :? (:kind s-elem)))))
            (let [inner-t (first (:types t-elem))]
              (if (>= s-idx (count s-types))
                ;; No element to match, skip t-elem
                (recur s-idx (inc t-idx))
                (let [s-e (nth s-types s-idx)
                      matches? (subtype-type-or-regex s-e inner-t)]
                  (if matches?
                    ;; Matched, consume both
                    (recur (inc s-idx) (inc t-idx))
                    ;; Doesn't match, skip t-elem
                    (recur s-idx (inc t-idx))))))
            
            ;; t-elem is an alt regex - try each alternative
            (and (r/Regex? t-elem) 
                 (= :alt (:kind t-elem)))
            ;; Alt can contain Types or Regexes (including cats)
            ;; If alt contains cat regexes, we need to try matching remaining s against each
            (let [remaining-s (vec (drop s-idx s-types))
                  remaining-t (vec (drop (inc t-idx) t-types))
                  matched (some (fn [alt-option]
                                  (if (and (r/Regex? alt-option) (= :cat (:kind alt-option)))
                                    ;; Alt option is a cat - try matching remaining s against it + remaining t
                                    (let [alt-cat-types (:types alt-option)
                                          combined-t (vec (concat alt-cat-types remaining-t))
                                          result (subtype-regex-cat A remaining-s combined-t opts subtype-type-or-regex)]
                                      (when (= result A)  ; Check if subtyping succeeded
                                        :cat-matched))  ; Return marker for cat match
                                    ;; Alt option is a Type or other Regex - check if first element matches
                                    (when (< s-idx (count s-types))
                                      (let [s-e (nth s-types s-idx)]
                                        (when (subtype-type-or-regex s-e alt-option)
                                          :type-matched)))))  ; Return marker for type match
                                (:types t-elem))]
              (cond
                (= matched :cat-matched)
                A  ; Cat alternative matched, done
                
                (= matched :type-matched)
                (recur (inc s-idx) (inc t-idx))  ; Type alternative matched, continue
                
                :else
                (report-not-subtypes {:cat s-types} {:cat t-types})))
            
            ;; Both are regular types or non-matching regexes
            :else
            (if (>= s-idx (count s-types))
              (report-not-subtypes {:cat s-types} {:cat t-types})
              (let [s-elem (nth s-types s-idx)
                    matches? (subtype-type-or-regex s-elem t-elem)]
                (if matches?
                  (recur (inc s-idx) (inc t-idx))
                  (report-not-subtypes {:cat s-types} {:cat t-types}))))))))))

(defn subtype-heterogeneous-map [A s t opts]
  {:pre [(r/HeterogeneousMap? s)
         (r/HeterogeneousMap? t)]}
  (let [; convention: prefix things on left with l, right with r
        ltypes (:types s)
        labsent (:absent-keys s)
        rtypes (:types t)
        rabsent (:absent-keys t)]
    (if (and                           ; if t is complete, s must be complete ..
         (if (c/complete-hmap? t)
           (if (c/complete-hmap? s)
                                        ; mandatory keys on the right must appear as
                                        ; mandatory on the left, but extra keys may appear
                                        ; on the left
             (and (let [right-mkeys (set (keys rtypes))
                        left-mkeys (set (keys ltypes))]
                    (set/subset? right-mkeys
                                 left-mkeys))
                                        ; extra mandatory keys on the left must appear
                                        ; as optional on the right
                  (let [left-extra-mkeys (set/difference (set (keys ltypes))
                                                         (set (keys rtypes)))
                        right-optional-keys (set (keys (:optional t)))]
                    (set/subset? left-extra-mkeys
                                 right-optional-keys)))
                                        ;Note:
                                        ; optional key keys on t must be optional or mandatory or absent in s,
                                        ; which is always the case so we don't need to check.
             false)
           true)
                                        ; all absent keys in t should be absent in s
         (every? (fn [rabsent-key]
                                        ; Subtyping is good if rabsent-key is:
                                        ; 1. Absent in s
                                        ; 2. Not present in s, but s is complete
                   (or ((set labsent) rabsent-key)
                       (when (c/complete-hmap? s)
                         (not ((set (keys ltypes)) rabsent-key)))))
                 rabsent)
                                        ; all present keys in t should be present in s
         (every? (fn [[k v]]
                   (when-let [t (get ltypes k)]
                     (subtypeA* A t v opts)))
                 rtypes)
                                        ; all optional keys in t should match optional/mandatory entries in s
         (every? (fn [[k v]]
                   (let [matches-entry?
                         (if-let [actual-v 
                                  ((merge-with #(c/In [%1 %2] opts)
                                               (:types s)
                                               (:optional s))
                                   k)]
                           (subtypeA* A actual-v v opts)
                           (c/complete-hmap? s))]
                     (cond
                       (c/partial-hmap? s)
                       (or (contains? (:absent-keys s) k)
                           matches-entry?)
                       :else matches-entry?)))
                 (:optional t)))
      A
      (report-not-subtypes s t))))

(defn subtype-Union-left [A {:keys [types] :as s} t
                          {::vs/keys [#?(:cljr check-threadpool :default ^java.util.concurrent.ExecutorService check-threadpool)] :as opts}]
  {:pre [(r/Union? s)]}
  (let [good? (if false #_(and check-threadpool (< 1 (count types)))
                #?(:cljr (err/nyi-error "TODO CLR parallelism")
                   :scittle (err/nyi-error "TODO Scittle parallelism")
                   :default
                   (let [fs (mapv (fn [s] (fn [] (subtypeA* A s t opts))) types)
                         bs (get-thread-bindings)]
                     (reduce (fn [acc ^java.util.concurrent.Future future]

                               (let [{:keys [ex res out]} (try (.get future)
                                                               (catch java.util.concurrent.ExecutionException e
                                                                 (throw (or (.getCause e) e))))]
                                 (some-> out str/trim not-empty println)
                                 (some-> ex throw)
                                 (and acc res)))
                             true (.invokeAll check-threadpool (map (fn [f]
                                                                      (fn []
                                                                        (with-bindings bs
                                                                          (let [ex (volatile! nil)
                                                                                res (volatile! nil)
                                                                             out (with-out-str
                                                                                   (try (vreset! res (f))
                                                                                        (catch Throwable e (vreset! ex e))))]
                                                                         {:ex @ex
                                                                          :res @res
                                                                          :out out}))))
                                                                 fs)))))
                (every? (fn [s] (subtypeA* A s t opts)) types))]
    (if good?
      A
      (report-not-subtypes s t))))

(defn subtype-Intersection-right [A s t opts]
  {:pre [(r/Intersection? t)]}
  (let [ts (simplify-In t opts)]
    (if (every? #(subtypeA* A s % opts) ts)
      A
      (report-not-subtypes s t))))

;;only pay cost of dynamic binding when absolutely necessary (eg., before unfolding Mu)
(defn subtype-Mu-left [A s t opts]
  {:pre [(r/Mu? s)]}
  (let [opts (assoc opts ::sub-current-seen A)]
    (subtypeA* A (c/unfold s opts) t opts)))

(defonce unknown-result #?(:scittle (js-obj) :default (Object.)))

(defprotocol SubtypeA*SameProtocol
  "When (identical? (class s) (class t))"
  (subtypeA*-same [s t A opts]))

(extend-protocol SubtypeA*SameProtocol
  ;;TODO
  Bounds (subtypeA*-same [s t A opts] (throw (ex-info "TODO SubtypeA*SameProtocol Bounds" {})))
  Function (subtypeA*-same [s t A opts] (throw (ex-info "TODO SubtypeA*SameProtocol Function" {})))
  DottedPretype (subtypeA*-same [s t A opts] (throw (ex-info "TODO SubtypeA*SameProtocol DottedPretype" {})))
  Scope (subtypeA*-same [s t A opts] (throw (ex-info "TODO SubtypeA*SameProtocol Scope" {})))
  JSNominal (subtypeA*-same [s t A opts] (throw (ex-info "TODO SubtypeA*SameProtocol JSNominal" {})))
  KwArgs (subtypeA*-same [s t A opts] (throw (ex-info "TODO SubtypeA*SameProtocol KwArgs" {})))

  ;;unknown
  ArrayCLJS (subtypeA*-same [s t A opts] unknown-result)
  JSObject (subtypeA*-same [s t A opts] unknown-result)
  Name (subtypeA*-same [s t A opts] unknown-result)
  F (subtypeA*-same [s t A opts] unknown-result)
  B (subtypeA*-same [s t A opts] (throw (ex-info "B unsupported in subtype" {})))
  TypeOf (subtypeA*-same [s t A opts] unknown-result)
  MatchType (subtypeA*-same [s t A opts] unknown-result)
  ;;TODO
  DissocType (subtypeA*-same [s t A opts] unknown-result)
  ;;TODO
  KwArgsSeq (subtypeA*-same [s t A opts] unknown-result)
  ;;TODO
  KwArgsArray (subtypeA*-same [s t A opts] unknown-result)

  ;;true
  Top (subtypeA*-same [s t A opts] A)
  Wildcard (subtypeA*-same [s t A opts] A)
  Unchecked (subtypeA*-same [s t A opts] A)
  TCError (subtypeA*-same [s t A opts] A)
  TopKwArgsSeq (subtypeA*-same [s t A opts] A)
  TopFunction (subtypeA*-same [s t A opts] A)
  TopHSequential (subtypeA*-same [s t A opts] A)
  JSUndefined (subtypeA*-same [s t A opts] A)

  ;;false
  ;; note: already (not= s t)
  Value (subtypeA*-same [s t A opts] (report-not-subtypes s t))
  SymbolicClosure (subtypeA*-same [s t A opts] (report-not-subtypes s t))
  CLJSInteger (subtypeA*-same [s t A opts] (report-not-subtypes s t))
  JSBoolean (subtypeA*-same [s t A opts] (report-not-subtypes s t))
  JSNull (subtypeA*-same [s t A opts] (report-not-subtypes s t))
  JSNumber (subtypeA*-same [s t A opts] (report-not-subtypes s t))
  JSString (subtypeA*-same [s t A opts] (report-not-subtypes s t))
  JSSymbol (subtypeA*-same [s t A opts] (report-not-subtypes s t))

  AssocType
  (subtypeA*-same [s ^AssocType t A opts]
    (if (AND (r/F? (:target s))
             (r/F? (:target t))
             (not (:dentries s))
             (not (:dentries t)))
      (if (= (:target s) (:target t))
        (subtypeA* A
                   (assoc-u/assoc-pairs-noret (c/-complete-hmap {} opts) (:entries s) opts)
                   (assoc-u/assoc-pairs-noret (c/-complete-hmap {} opts) (:entries t) opts)
                   opts)
        (report-not-subtypes s t))
      unknown-result))

  Poly
  (subtypeA*-same [s t A opts]
    (if (AND (= :Poly (:kind s))
             (= :Poly (:kind t)))
      (if (AND (= (:nbound s) (:nbound t))
               (= (:bbnds s) (:bbnds t)))
        (let [;instantiate both sides with the same fresh variables
              names (vrepeatedly (:nbound s) #(gensym "Poly-Poly"))
              bbnds1 (c/Poly-bbnds* names s opts)
              b1 (c/Poly-body* names s opts)
              b2 (c/Poly-body* names t opts)]
          (if (subtypeA* A b1 b2 (-> opts (free-ops/with-bounded-frees names bbnds1)))
            A
            (report-not-subtypes s t)))
        unknown-result)
      unknown-result))

  Regex (subtypeA*-same [s t A opts] (subtype-regex A s t opts))
  CountRange (subtypeA*-same [s t A opts] (subtype-CountRange A s t))
  RClass (subtypeA*-same [s t A opts] (subtype-RClass A s t opts))
  Instance (subtypeA*-same [s t A opts] (subtype-RClass A s t opts))
  DataType (subtypeA*-same [s t A opts] (subtype-datatypes-or-records A s t opts))
  Result (subtypeA*-same [s t A opts] (subtype-Result A s t opts))
  #?@(:scittle [] :default [
  PrimitiveArray (subtypeA*-same [s t A opts] (subtype-PrimitiveArray A s t opts))
  ])
  TypeFn (subtypeA*-same [s t A opts] (subtype-TypeFn A s t opts))
  HSet (subtypeA*-same [s t A opts] (subtype-HSet A s t))
  HeterogeneousMap (subtypeA*-same [s t A opts] (subtype-heterogeneous-map A s t opts))

  MergeType
  (subtypeA*-same [s t A opts]
    (if (c/Merge-requires-resolving? s opts)
      (subtypeA* A (c/resolve-Merge s opts) t opts)
      (report-not-subtypes s t)))

  GetType
  (subtypeA*-same [s t A opts]
    (if (c/Get-requires-resolving? s opts)
      (subtypeA* A (c/resolve-Get s opts) t opts)
      (report-not-subtypes s t)))

  ;; The order of checking protocols and datatypes is subtle.
  ;; It is easier to calculate the ancestors of a datatype than
  ;; the descendants of a protocol, so Datatype <: Any comes
  ;; before Protocol <: Any.
  Satisfies (subtypeA*-same [s t A opts] (subtype-Satisfies A s t))

  Protocol
  (subtypeA*-same
    [s ^Protocol t A opts]
    (let [var1 (:the-var s)
          variances* (:variances s)
          poly1 (:poly? s)
          var2 (:the-var t)
          poly2 (:poly? t)]
      ;(prn "protocols subtype" s t)
      (when (AND (= var1 var2)
                 (every?' (fn _prcol-variance [v l r]
                            (case v
                              :covariant (subtypeA* A l r opts)
                              :contravariant (subtypeA* A r l opts)
                              :invariant (and (subtypeA* A l r opts)
                                              (subtypeA* A r l opts))))
                          variances* poly1 poly2))
        A)))

  FnIntersection
  (subtypeA*-same
    [s t A opts]
    (loop [A* A
           arr2 (:types t)]
      (let [arr1 (:types s)]
        (if (empty? arr2)
          A*
          (if-let [A (supertype-of-one-arr A* (first arr2) arr1 opts)]
            (recur A (next arr2))
            (report-not-subtypes s t))))))

  ;; JSObj is covariant, taking after TypeScript & Google Closure. Obviously unsound.
  JSObj
  (subtypeA*-same
    [s ^JSObj t A opts]
    (let [; convention: prefix things on left with l, right with r
          ltypes (:types s)
          rtypes (:types t)]
      (when (every? (fn [[k rt]]
                      (when-let [lt (get ltypes k)]
                        (subtypeA* A lt rt opts)))
                    rtypes)
        A)))

  TApp
  (subtypeA*-same
    [s t A opts]
    (if (= (c/fully-resolve-type (:rator s) opts)
           (c/fully-resolve-type (:rator t) opts))
      (subtype-TApp A s t opts)
      unknown-result))

  Union
  (subtypeA*-same [s t A opts]
    (subtype-Union-left A s t opts))

  Intersection
  (subtypeA*-same [s t A opts]
    (subtype-Intersection-right A s t opts))

  ;; TODO here we might want to take advantage of the locally nameless representation of Mu's
  ;; to avoid having to instantiate them.
  ;; i.e., the fact that (Mu (Scope (Vec (B 0)))) <: (Mu (Scope (Seqable (B 0)))) can be
  ;; reduced to (Scope (Vec (B 0))) :< (Scope (Seqable (B 0)))
  ;; but we must not cache bound variables outside of this call!
  ;; in fact, I'm not sure if it's even safe to have any caches at all with B's floating about.
  Mu
  (subtypeA*-same [s t A opts]
    (subtype-Mu-left A s t opts))

  ;       B <: A
  ;_______________________________
  ; (Not A) <: (Not B)
  NotType
  (subtypeA*-same [s t A opts]
    (subtypeA* A (:type t) (:type s) opts))

  HSequential
  (subtypeA*-same [s ^HSequential t A opts]
    (when (r/compatible-HSequential-kind? (:kind s) (:kind t))
      (subtype-compatible-HSequential A s t opts)))
)

(defprotocol SubtypeA*LeftProtocol
  "Assume that (not= (class s) (class t))"
  (subtypeA*-for-s [s t A opts]))

(extend-protocol SubtypeA*LeftProtocol
  ArrayCLJS (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol ArrayCLJS" {})))
  Bounds (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Bounds" {})))
  DottedPretype (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol DottedPretype" {})))
  Function (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Function" {})))
  Intersection (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Intersection" {})))
  JSNominal (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol JSNominal" {})))
  JSObject (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol JSObject" {})))
  KwArgs (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol KwArgs" {})))
  Mu (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Mu" {})))
  Name (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Name" {})))
  Scope (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Scope" {})))
  TApp (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol TApp" {})))
  TypeOf (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Name" {})))
  Union (subtypeA*-for-s [s t A opts] (throw (ex-info "TODO SubtypeA*LeftProtocol Union" {})))

  CountRange (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  JSObj (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  Regex (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  Result (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  Satisfies (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  TypeFn (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  DissocType (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  TopFunction (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))
  KwArgsSeq (subtypeA*-for-s [s t A opts] (report-not-subtypes s t)) ;;TODO
  KwArgsArray (subtypeA*-for-s [s t A opts] (report-not-subtypes s t)) ;;TODO

  TCError (subtypeA*-for-s [s t A opts] A)

  AssocType
  (subtypeA*-for-s
    [s t A opts]
    (if (r/RClass? t)
      (if (= 'clojure.lang.IPersistentMap (:the-class t))
        (let [target (:target s)
              entries (:entries s)
              dentries (:dentries s)
              ; (Map xx yy)
              [l r] (:poly? t)
              the-class (:the-class t)
              ; _ (when-not (nil? dentries) (err/nyi-error (pr-str "NYI subtype of dentries AssocType " s) opts))
              ]
          (if (and (subtypeA* A target t opts)
                   (every? #(let [[k v] %]
                              (AND (subtypeA* A k l opts)
                                   (subtypeA* A v r opts)))
                           entries))
            A
            (report-not-subtypes s t)))
        (report-not-subtypes s t))
      (if (r/F? (:target s)) ; avoids infinite expansion because associng an F is a fixed point
        (let [bnds (free-ops/free-with-name-bnds (-> s .target :name) opts)
              _ (assert bnds
                        (str "Bounds not found for free variable: " (-> s .target :name)))]
          (if (subtypeA* A (:upper-bound bnds) t opts)
            (subtypeA* A
                       (assoc-u/assoc-pairs-noret (c/-complete-hmap {} opts) (:entries s) opts)
                       t
                       opts)
            (report-not-subtypes s t)))
        (if-let [s-or-n (assoc-u/assoc-pairs-noret (:target s) (:entries s) opts)]
          (subtypeA* A s-or-n t opts)
          (report-not-subtypes s t)))))

  CLJSInteger
  (subtypeA*-for-s [s t A opts]
    (when (r/JSNumber? t)
      A))

  FnIntersection
  (subtypeA*-for-s [s t A opts]
    (if (r/TopFunction? t)
      A
      (when (impl/checking-clojure? opts)
        ;; hack for FnIntersection <: clojure.lang.IFn
        (subtypeA* A (c/RClass-of 'clojure.lang.IFn opts) t opts))))

  RClass
  (subtypeA*-for-s [s t A opts]
    (cond
      (r/Instance? t)
      (subtype-RClass A s t opts)

      (OR (r/Protocol? t)
          (r/Satisfies? t))
      (subtype-rclass-or-datatype-with-protocol A s t opts)

      ;; handles classes with FnIntersection ancestors
      (r/FnIntersection? t)
      (if (= 'clojure.lang.Var (:the-class s))
        ;; Var doesn't actually have an FnIntersection ancestor,
        ;; but this case simulates it.
        (let [args (:poly? s)
              read-type (first args)
              _ (when-not (= 1 (count args))
                  (err/int-error
                   (str "clojure.lang.Var takes 1 argument, "
                        "given " (count (:poly? s)))
                   opts))]
          (subtypeA* A read-type t opts))

        (some #(let [s (c/fully-resolve-type % opts)]
                 (when (r/FnIntersection? s)
                   (subtypeA* A s t opts)))
              (c/RClass-supers* s opts)))

      ;; handles classes with heterogeneous vector ancestors (eg. IMapEntry)
      (OR (r/HSequential? t)
          (r/TopHSequential? t))
      (some #(let [s (c/fully-resolve-type % opts)]
               (when (r/HSequential? s)
                 (subtypeA* A s t opts)))
            (c/RClass-supers* s opts))))

  Instance
  (subtypeA*-for-s [s t A opts]
    (when (r/RClass? t)
      (subtype-RClass A s t opts)))

  DataType
  (subtypeA*-for-s [s t A opts]
    (cond (r/RClass? t)
          (subtype-datatype-rclass A s t opts)

          (OR (r/Protocol? t)
              (r/Satisfies? t))
          (subtype-rclass-or-datatype-with-protocol A s t opts)))

  #?@(:scittle [] :default [
  PrimitiveArray
  (subtypeA*-for-s [s t A opts]
    (subtypeA* A (c/upcast-PrimitiveArray s opts) t opts))
  ])

  typed.cljc.checker.type_rep.JSNull
  (subtypeA*-for-s [s t A opts] (subtypeA* A r/-nil t opts))

  typed.cljc.checker.type_rep.JSUndefined
  (subtypeA*-for-s [s t A opts] (subtypeA* A r/-nil t opts))

  ;;values are subtypes of their classes
  typed.cljc.checker.type_rep.Value
  (subtypeA*-for-s [s t A opts]
    (cond
      ;; repeat Heterogeneous* can always accept nil
      (AND (= s r/-nil)
           (r/HSequential? t)
           (:repeat t))
      A

      (AND (= s r/-nil)
           (r/Protocol? t)
           (impl/checking-clojure? opts)
           (contains? (c/Protocol-normal-extenders t opts) nil))
      A

      :else
      (let [sval (:val s)]
        (impl/impl-case opts
         :clojure (if (nil? sval)
                    ; this is after the nil <: Protocol case, so just add non-protocol ancestors here
                    (subtypeA* A (r/make-ExactCountRange 0) t opts)
                    (subtypeA* A
                               (c/In (cons (c/RClass-of (#?(:scittle type :default class) sval) opts)
                                           (cond
                                             ;keyword values are functions
                                             (keyword? sval) [(c/keyword->Fn sval opts)]
                                             ;strings have a known length as a seqable
                                             (string? sval) [(r/make-ExactCountRange (count sval))]))
                                     opts)
                               t
                               opts))
         :cljs (cond
                 (integer? sval) (subtypeA* A (r/CLJSInteger-maker) t opts)
                 (number? sval) (subtypeA* A (r/JSNumber-maker) t opts)
                 (string? sval) (subtypeA* A (r/JSString-maker) t opts)
                 (boolean? sval) (subtypeA* A (r/JSBoolean-maker) t opts)
                 (symbol? sval) (subtypeA* A (c/DataType-of 'cljs.core/Symbol opts) t opts)
                 (keyword? sval) (subtypeA* A (c/DataType-of 'cljs.core/Keyword opts) t opts)
                 :else (report-not-subtypes s t))))))

  Protocol
  (subtypeA*-for-s [s t A opts]
    (when (r/Satisfies? t)
      (subtype-Satisfies A s t)))

  JSObj
  (subtypeA*-for-s [s t A opts] (report-not-subtypes s t))

  typed.cljc.checker.type_rep.HSet
  (subtypeA*-for-s [s t A opts]
    (subtypeA* A (c/upcast-hset s opts) t opts))

  typed.cljc.checker.type_rep.KwArgsSeq
  (subtypeA*-for-s [s t A opts]
    (if (r/TopKwArgsSeq? t)
      A
      (subtypeA* A (c/upcast-kw-args-seq s opts) t opts)))

  HSequential
  (subtypeA*-for-s [s ^HSequential t A opts]
    (if (r/TopHSequential? t)
      A
      (subtypeA* A (c/upcast-HSequential s opts) t opts)))

  ;;every rtype entry must be in ltypes
  ;;eg. {:a 1, :b 2, :c 3} <: {:a 1, :b 2}
  HeterogeneousMap
  (subtypeA*-for-s [s t A opts]
    (if (r/HeterogeneousMap? t)
      (subtype-heterogeneous-map A s t opts)
      (subtypeA* A (c/upcast-hmap s opts) t opts)))

  ;; TODO see Mu Mu case on alpha-equivalent types
  Poly
  (subtypeA*-for-s [s ^Poly t A opts]
    (if (r/-Poly? t)
      (when (AND (= :PolyDots (:kind s))
                 (= :PolyDots (:kind t))
                 (= (:nbound s) (:nbound t)))
        (let [;instantiate both sides with the same fresh variables
              names (vrepeatedly (:nbound s) #(gensym "Poly-for-s"))
              bbnds1 (c/PolyDots-bbnds* names s opts)
              bbnds2 (c/PolyDots-bbnds* names t opts)
              b1 (c/PolyDots-body* names s opts)
              b2 (c/PolyDots-body* names t opts)]
          (when (= bbnds1 bbnds2)
            (subtypeA* A b1 b2 (free-ops/with-bounded-frees opts names bbnds1)))))
      (if (OR ;use unification to see if we can use the Poly type here
              (case (:kind s) 
                :Poly (let [names (c/Poly-fresh-symbols* s)
                            bnds (c/Poly-bbnds* names s opts)
                            opts (free-ops/with-bounded-frees opts names bnds)
                            b1 (c/Poly-body* names s opts)
                            ;_ (prn "try unify on left")
                            X (zipmap names bnds)
                            u (unify X {} [b1] [t] r/-any (-> opts (free-ops/with-bounded-frees (update-keys X r/make-F))))]
                        ;(prn "unified on left")
                        u)
                :PolyDots (let [names (c/PolyDots-fresh-symbols* s)
                                bnds (c/PolyDots-bbnds* names s opts)
                                opts (free-ops/with-bounded-frees opts names bnds)
                                b1 (c/PolyDots-body* names s opts)
                                ;_ (prn "try PolyDots unify on left")
                                X (zipmap (pop names) (pop bnds))
                                Y {(peek names) (peek bnds)}
                                u (unify X Y [b1] [t] r/-any (-> opts
                                                                 (free-ops/with-bounded-frees (update-keys (into X Y) r/make-F))))]
                            ;(prn "unified on left" u)
                            u))
              ;; go after presumably cheaper unification cases
              (AND (r/FnIntersection? t)
                   (= 1 (count (:types t)))
                   (every? #(= :fixed (:kind %)) (:types t))
                   (let [type-errors (err/-init-type-errors)]
                     ((requiring-resolve 'typed.cljc.checker.check.funapp/check-funapp)
                      nil nil
                      (r/ret s)
                      (mapv r/ret (-> t :types first :dom))
                      (-> t :types first :rng r/Result->TCResult)
                      {} (assoc opts ::vs/type-errors type-errors))
                     (empty? @type-errors))))
        A
        (report-not-subtypes s t))))

  SymbolicClosure
  (subtypeA*-for-s
    [s t A opts]
    (let [frt (c/fully-resolve-type t opts)]
      (if (OR (r/FnIntersection? frt)
              (r/-Poly? frt)) ;; handle before unwrapping polymorphic types
        (or (subtype-symbolic-closure A s t opts)
            (report-not-subtypes s t))
        (report-not-subtypes s t))))

  Unchecked (subtypeA*-for-s [s t A opts] A)

  B (subtypeA*-for-s [s t _ _] (throw (ex-info "B unsupported in subtype" {})))
  F (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  NotType (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  TopKwArgsSeq (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  TopHSequential (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  MergeType
  (subtypeA*-for-s [s t A opts]
                   (if (c/Merge-requires-resolving? s opts)
                     (subtypeA* A (c/resolve-Merge s opts) t opts)
                     (report-not-subtypes s t)))
  Wildcard (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  MatchType (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  GetType (subtypeA*-for-s [s t A opts] (if (c/Get-requires-resolving? s opts)
                                          (subtypeA* A (c/resolve-Get s opts) t opts)
                                          (report-not-subtypes s t)))
  JSNumber (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  JSString (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  JSBoolean (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  JSSymbol (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  JSNull (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  Top (subtypeA*-for-s [s t _ _] (report-not-subtypes s t))
  )

(comment
  (doseq [clsym (disj (deref u/all-types)
                      'typed.cljc.checker.type_rep.FunctionCLJS
                      'typed.cljc.checker.type_rep.TCResult)
          :when (clojure.string/starts-with? (name clsym) "typed.cljc.checker.type_rep.")
          :let [c (resolve clsym)]]
    (assert (class? c))
    (assert (extends? SubtypeA*SameProtocol c) c)
    (assert (extends? SubtypeA*LeftProtocol c) c))
  )

(defn supertype-of-all-types? [t]
  (OR (r/Top? t)
      (r/Wildcard? t)
      (r/Unchecked? t)
      (r/TCError? t)))

(defn subtype-of-all-types? [s]
  (OR (r/Bottom? s)
      (r/Unchecked? s)
      (r/TCError? s)))

;;TODO replace hardcoding cases for unfolding Mu? etc. with a single case for unresolved types.
;;[(t/Set '[Type Type]) Type Type -> (t/Nilable (t/Set '[Type Type]))]
(defn- obj-class
  "The class of x, or its type under Scittle, which has no .getClass."
  [^Object x]
  (#?(:cljr .GetType :scittle type :default .getClass) x))

(defn ^:private subtypeA* [A s t opts]
  {:pre [(r/AnyType? s)
         (r/AnyType? t)]
   ;; for recur
   ;:post [(or (set? %) (nil? %))]
   }
  ;(prn "subtypeA*" s t)
  #?(:clj (u/trace (str (pr-str s) " < " (pr-str t)) opts)) ; JVM-only debug trace
  (yield/yield-point opts ::subtypeA* (fn [] {:s s :t t}))
  (let [subtypeA* (fn
                    ([A s t] (subtypeA* A s t opts))
                    ([A s t opts] (subtypeA* A s t opts)))]
  (if (OR (AND (supertype-of-all-types? t)
               ;; expensive, should only be called by Type's anyway
               #_(has-Type-kind? s opts))
          (AND (subtype-of-all-types? s)
               ;; expensive, should only be called by Type's anyway
               #_(has-Type-kind? t opts))
          (= s t)
          (contains? A [s t]))
    A
    (let [A (conj A [s t])
          short-circuit-same (if (identical? (obj-class s) (obj-class t))
                               (subtypeA*-same s t A opts)
                               unknown-result)]
      ;(prn "short-circuit-same" short-circuit-same)
      (cond
        (not (identical? unknown-result short-circuit-same))
        short-circuit-same

        ; use bounds to determine subtyping between frees and types
        ; 2 frees of the same name are handled in the (= s t) case.
        (AND (r/F? s)
             (if-some [bnd (free-ops/free-with-name-bnds (:name s) opts)]
               ;;TODO other kinds?
               (and (r/Bounds? bnd)
                    (has-Type-kind? t opts)
                    (subtypeA* A (:upper-bound bnd) t))
               (err/int-error (str "No bounds for " (:name s)) opts)))
        A

        (AND (r/F? t)
             (if-some [bnd (free-ops/free-with-name-bnds (:name t) opts)]
               ;;TODO other kinds?
               (and (r/Bounds? bnd)
                    (has-Type-kind? s opts)
                    (subtypeA* A s (:lower-bound bnd)))
               (err/int-error (str "No bounds for " (:name t)) opts)))
        A

        (r/TypeOf? s)
        (recur A (c/resolve-TypeOf s opts) t opts)

        (r/TypeOf? t)
        (recur A s (c/resolve-TypeOf t opts) opts)

        (AND (r/MatchType? s)
             (c/Match-can-resolve? s opts))
        (recur A (c/resolve-Match s opts) t opts)

        (AND (r/MatchType? t)
             (c/Match-can-resolve? t opts))
        (recur A s (c/resolve-Match t opts) opts)

        (and (r/Poly? t)
             (empty? (frees/fv-variances t opts))
             (let [names (c/Poly-fresh-symbols* t)
                   bbnds (c/Poly-bbnds* names t opts)
                   b (c/Poly-body* names t opts)]
               (subtypeA* A s b
                          (-> opts (free-ops/with-bounded-frees names bbnds)))))
        A

        (r/Name? s)
        (recur A (c/resolve-Name s opts) t opts)

        (r/Name? t)
        (recur A s (c/resolve-Name t opts) opts)

        (r/Mu? s) (subtype-Mu-left A s t opts)

        ;;only pay cost of dynamic binding when absolutely necessary (eg., before unfolding Mu)
        (r/Mu? t)
        (let [opts (assoc opts ::sub-current-seen A)]
          (subtypeA* A s (c/unfold t opts) opts))

        (r/Bottom? t)
        (report-not-subtypes s t)

        (and (r/TApp? s)
             (r/TypeFn? (c/fully-resolve-type (:rator s) opts)))
        (let [rands (:rands s)
              rator (c/fully-resolve-type (:rator s) opts)]
          (cond
            (r/F? rator) (report-not-subtypes s t)

            (r/TypeFn? rator)
            (let [names (c/TypeFn-fresh-symbols* rator)
                  bbnds (c/TypeFn-bbnds* names rator opts)
                  res (c/instantiate-typefn rator rands {:names names} opts)]
              (subtypeA* A res t))

            :else (err/int-error (str "First argument to TApp must be TFn, actual: " (prs/unparse-type rator opts)) opts)))

        (and (r/TApp? t)
             (r/TypeFn? (c/fully-resolve-type (:rator t) opts)))
        (let [rands (:rands t)
              rator (c/fully-resolve-type (:rator t) opts)]
          (cond
            (r/F? rator) (report-not-subtypes s t)

            (r/TypeFn? rator)
            (let [names (c/TypeFn-fresh-symbols* rator)
                  res (c/instantiate-typefn rator rands {:names names} opts)]
              (recur A s res opts))

            :else (err/int-error (str "First argument to TApp must be TFn, actual: " (prs/unparse-type rator opts)) opts)))

        (r/Union? s) (subtype-Union-left A s t opts)

        (r/Union? t)
        (some (fn union-right [t] (subtypeA* A s t)) (:types t))

;does it matter which order the Intersection cases are?
        (r/Intersection? t) (subtype-Intersection-right A s t opts)

        (r/Intersection? s)
        (let [ss (simplify-In s opts)]
          (some #(subtypeA* A % t) ss))

        ;  A <!: B  A is not free  B is not free
        ;________________________________________
        ; A <: (Not B)
;   Should this also require (fv s) U (fv t) to be empty?
        (r/NotType? t)
        (if (and (not-any? (some-fn r/B? r/F?) [s (:type t)])
                 (not (subtypeA* A s (:type t))))
          A
          (report-not-subtypes s t))

        (or (and (r/GetType? t)
                 (c/Get-requires-resolving? t opts))
            (and (r/MergeType? t)
                 (c/Merge-requires-resolving? t opts)))
        (recur A s (c/-resolve t opts) opts)

        ; avoids infinite expansion because associng an F is a fixed point
        (and (r/AssocType? t)
             (not (r/F? (:target t))))
        (if-let [t-or-n (assoc-u/assoc-pairs-noret (:target t) (:entries t) opts)]
          (recur A s t-or-n opts)
          (report-not-subtypes s t))

        ;; TODO (All [r x :..] [x :.. x -> r]) <: (All [r x] [x * -> r]) ?
        :else (subtypeA*-for-s s t A opts))))))

(defn ^:private resolve-JS-reference [sym opts]
  (impl/assert-cljs opts)
  (cond
    (= "js" (namespace sym)) (c/JSNominal-with-unknown-params sym opts)
    :else (let [_ (assert nil "FIXME typed.clj.checker.analyze-cljs/analyze-qualified-symbol has been deleted")
                {{:keys [protocol-symbol name]} :info} ((requiring-resolve 'typed.clj.checker.analyze-cljs/analyze-qualified-symbol) sym)]
            (if protocol-symbol
              (c/Protocol-with-unknown-params name opts)
              (c/DataType-with-unknown-params name opts)))))


#?(:scittle (defn- class? [_] (throw (ex-info "class? is not supported under Scittle" {}))))

(defn protocol-extenders [p opts]
  {:pre [(r/Protocol? p)]
   :post [(every? r/Type? %)]}
  (impl/impl-case opts
    :clojure (let [exts (c/Protocol-normal-extenders p opts)]
               (for [ext exts]
                 (cond
                   (class? ext) (c/RClass-of-with-unknown-params ext opts)
                   (nil? ext) r/-nil
                   :else (throw (#?(:scittle js/Error. :default Exception.) (str "What is this?" ext))))))
    :cljs (let [exts ((requiring-resolve 'typed.clj.checker.analyze-cljs/extenders) (:the-var p))]
            (for [ext exts]
              (cond
                (symbol? ext) (resolve-JS-reference ext opts)
                (nil? ext) r/-nil
                :else (throw (#?(:scittle js/Error. :default Exception.) (str "What is this?" ext))))))))

;[(IPersistentSet '[Type Type]) (t/Seqable Type) (t/Seqable Type) (Option Type)
;  -> (IPersistentSet '[Type Type])]
(defn ^:private subtypes*-varargs-info [A0 argtys dom rst kws opts]
  {:pre [(vector? argtys)
         (vector? dom)
         ((some-fn nil? r/Type?) rst)
         ((some-fn nil? r/KwArgs?) kws)]
   :post [((some-fn map? nil?) %)]}
  (letfn [(all-mandatory-kws? [found-kws]
            {:pre [(set? found-kws)]}
            (or (not kws)
                (empty? (set/difference (set (keys (:mandatory kws)))
                                        found-kws))))]
    (loop [dom dom
           argtys argtys
           A A0
           found-kws #{}]
      (let [ndom (count dom)
            nargtys (count argtys)]
        (cond
          (and (zero? ndom) (zero? nargtys))
          (if (all-mandatory-kws? found-kws)
            {:result :ok
             :A A}
            (report-not-subtypes argtys dom))

          (zero? nargtys) (report-not-subtypes argtys dom)

          (zero? ndom)
          (cond rst
                (let [fargty (nth argtys 0)]
                  (if-some [A (subtypeA* A fargty rst opts)]
                    (recur dom (subvec argtys 1) A found-kws)
                    (report-not-subtypes fargty rst)))

                (and kws (<= 2 nargtys))
                (let [kw (c/fully-resolve-type (nth argtys 0) opts)
                      val (nth argtys 1)
                      expected-val ((some-fn (:mandatory kws) (:optional kws))
                                    kw)]
                  (if (and expected-val (subtypeA* A val expected-val opts))
                    (recur dom (subvec argtys 2) A (conj found-kws kw))
                    (report-not-subtypes (subvec argtys 0 2) kws)))

                :else (report-not-subtypes argtys dom))

          :else
          (let [[arg-t] argtys
                [dom-t] dom]
            (if-some [A (subtypeA* A0 arg-t dom-t opts)]
              (recur (subvec dom 1) (subvec argtys 1) A found-kws)
              (report-not-subtypes arg-t dom-t))))))))

(defn ^:private subtypes*-varargs
  [A0 argtys dom rst kws opts]
  {:pre [(vector? argtys)
         (vector? dom)
         ((some-fn nil? r/Type?) rst)
         ((some-fn nil? r/KwArgs?) kws)]
   :post [((some-fn set? nil?) %)]}
  (let [{:keys [result A]} (subtypes*-varargs-info A0 argtys dom rst kws opts)]
    (when (= :ok result)
      A)))

;FIXME
(defn subtype-kwargs* [A s t opts]
  {:pre [((some-fn r/KwArgs? nil?) s)
         ((some-fn r/KwArgs? nil?) t)]}
  (if (= s t)
    A
    (err/nyi-error "subtype kwargs" opts)))

;; simple co/contra-variance for ->
;[(IPersistentSet '[Type Type]) Function Function -> (IPersistentSet '[Type Type])]
(defn ^:private arr-subtype [A0 s t opts]
  {:pre [(r/Function? s)
         (r/Function? t)]}
  ;; top for functions is above everything
  (cond
    ;; top for functions is above everything
    (r/TopFunction? t) A0
    ;; the really simple case
    ((every-pred #(= :fixed (:kind %))) s t)
    (if (and (= (count (:dom s))
                (count (:dom t)))
             (some-> (reduce (fn [A* [s t]]
                               (cond-> (subtypeA* A* s t opts)
                                 nil? reduced))
                             A0
                             (map vector (:dom t) (:dom s)))
                     (subtypeA* (:rng s) (:rng t) opts)))
      A0
      (report-not-subtypes s t))

    (and (:prest s)
         (:prest t))
    (if (and (= (count (:dom s))
                (count (:dom t)))
             (some-> (reduce (fn [A* [s t]]
                               (cond-> (subtypeA* A* s t opts)
                                 nil? reduced))
                             A0
                             (map vector (:dom t) (:dom s)))
                     (subtypeA* (:rng s) (:rng t) opts))
             (subtypeA* A0 (:prest s) (:prest t) opts))
      A0
      (report-not-subtypes s t))

    (and (:rest s)
         (:prest t))
    (let [subtype-list? (fn [s t]
                          (every? identity
                                  (for [s s
                                        t t]
                                    (subtypeA* A0 s t opts))))
          s-dom (:dom s)
          s-dom-count (count s-dom)
          t-dom (:dom t)
          t-dom-count (count t-dom)
          s-rest (:rest s)
          t-prest-types (-> t :prest :types)
          t-prest-types-count (count t-prest-types)]
      (if-not (and (subtypeA* A0 (:rng s) (:rng t) opts)
                   (subtype-list? (repeat t-prest-types-count s-rest) t-prest-types))
        (report-not-subtypes s t)
        (if (> s-dom-count t-dom-count)
          ; hard mode
          (let [[s-dom-short s-dom-rest] (split-at t-dom-count s-dom)]
            (if-not (subtype-list? t-dom s-dom-short)
              (report-not-subtypes s t)
              (let [remain-repeat-count (rem (count s-dom-rest) t-prest-types-count)
                    ceiling (fn [up low]
                              {:pre [(every? integer? [up low])]}
                              (let [result (quot up low)]
                                (if (zero? (rem up low))
                                  result
                                  (inc result))))
                    repeat-times (if (empty? s-dom-rest)
                                   0
                                   (ceiling (count s-dom-rest) t-prest-types-count))
                    _ (subtype-list? (concat s-dom-rest (repeat remain-repeat-count s-rest))
                                     (gen-repeat repeat-times t-prest-types))]
                A0)))
          ; easy mode
          (let [[t-dom-short t-dom-rest] (split-at s-dom-count t-dom)]
            (if (and (subtype-list? t-dom-short s-dom)
                     (subtype-list? t-dom-rest (repeat (count t-dom-rest) s-rest)))
              A0
              (report-not-subtypes s t))))))

    ;kw args
    (and (:kws s)
         (:kws t))
    (if (and (every?' #(subtypeA* A0 %1 %2 opts) (:dom t) (:dom s))
             (subtypeA* A0 (:rng s) (:rng t) opts)
             (subtype-kwargs* A0 (:kws t) (:kws s) opts))
      A0
      (report-not-subtypes s t))

    (and (:rest s)
         (= :fixed (:kind t)))
    (if (some-> A0
                (subtypes*-varargs (:dom t) (:dom s) (:rest s) nil opts)
                (subtypeA* (:rng s) (:rng t) opts))
      A0
      (report-not-subtypes s t))

    (and (= :fixed (:kind t))
         (:rest t))
    (report-not-subtypes s t)

    (and (:rest s)
         (:rest t))
    (if (some-> A0
                (subtypes*-varargs (:dom t) (:dom s) (:rest s) nil opts)
                (subtypeA* (:rest t) (:rest s) opts)
                (subtypeA* (:rng s) (:rng t) opts))
      A0
      (report-not-subtypes s t))

    ;; TODO unit test
    ;; handle :.. varargs when the bounds are the same
    (and (:drest s)
         (:drest t)
         (= (-> s :drest :name)
            (-> t :drest :name)))
    (if (and (subtypeA* A0 (-> t :drest :pre-type) (-> s :drest :pre-type) opts)
             (some-> (reduce (fn [A* [s t]]
                               (cond-> (subtypeA* A* s t opts)
                                 nil? reduced))
                             A0 (map vector (:dom t) (:dom s)))
                     (subtypeA* (:rng s) (:rng t) opts)))
      A0
      (report-not-subtypes s t))
    :else (report-not-subtypes s t)))

;[(IPersistentSet '[Type Type]) Function (t/Seqable Function) -> (Option (IPersistentSet '[Type Type]))]
(defn supertype-of-one-arr [A s ts opts]
  (some #(arr-subtype A % s opts) ts))

#_
(defn fully-resolve-proposition [fl opts]
  {:pre [(fr/Proposition? fl)]
   :post [(fr/Proposition? %)]}
  (cond
    (fr/TypeProposition? fl) (update fl :type c/fully-resolve-type opts)
    (fr/NotTypeProposition? fl) (update fl :type c/fully-resolve-type opts)
    (fr/AndProposition? fl) (update fl :fs #(into #{} (map (fn [s] (fully-resolve-proposition s opts))) %))
    (fr/OrProposition? fl) (update fl :fs #(into #{} (map (fn [s] (fully-resolve-proposition s opts))) %))
    (fr/ImpProposition? fl) (-> fl
                           (update :a fully-resolve-proposition opts)
                           (update :c fully-resolve-proposition opts))
    :else fl))

(defn simplify-type-proposition [f opts]
  {:pre [(fr/TypeProposition? f)]}
  (let [[fpth & rstpth] (:path f)]
    (cond 
      (empty? (:path f)) 
      f

      (pth-rep/KeyPE? fpth)
      (simplify-type-proposition
        (fops/-proposition 
          (c/make-HMap opts {:mandatory {(r/-val (:val fpth)) (:type f)}})
          (:id f)
          rstpth)
        opts)
      :else f)))

(defn ^:private subtype-type-proposition* [A s t opts]
  {:pre [(fr/TypeProposition? s)
         (fr/TypeProposition? t)]}
  (let [s (simplify-type-proposition s opts)
        t (simplify-type-proposition t opts)]
    (if (fr/equal-paths? s t)
      (subtypeA* A (:type s) (:type t) opts)
      (report-not-subtypes s t))))

(defn simplify-not-type-proposition [f opts]
  {:pre [(fr/NotTypeProposition? f)]}
  (let [[fpth & rstpth] (:path f)]
    (cond 
      (empty? (:path f)) 
      f

      (pth-rep/KeyPE? fpth)
      (simplify-not-type-proposition
        (fops/-not-proposition 
          ; keys is optional
          (c/make-HMap opts
            {:optional {(r/-val (:val fpth)) (:type f)}})
          (:id f)
          rstpth)
        opts)
      :else f)))

(defn ^:private subtype-not-type-proposition* [A s t opts]
  {:pre [(fr/NotTypeProposition? s)
         (fr/NotTypeProposition? t)]
   :post [(or (nil? %) (set? %))]}
  (let [s (simplify-not-type-proposition s opts)
        t (simplify-not-type-proposition t opts)]
    (and (fr/equal-paths? s t)
         (subtypeA* A (:type t) (:type s) opts))))

(defn ^:private subtype-proposition-set* [A f1 f2 opts]
  {:pre [(fr/PropositionSet? f1)
         (fr/PropositionSet? f2)]
   :post [(or (nil? %) (set? %))]}
  ;(prn `subtype-proposition-set* f1 f2)
  (if (= f2 (fops/-simple-proposition))
    A
    (letfn [(sub-helper [f1 f2 pred field subf]
              (let [fld1 (field f1)
                    fld2 (field f2)]
                (when (and (pred fld1)
                           (pred fld2))
                  (subf A fld1 fld2 opts))))]
      (or
        (and (sub-helper f1 f2 fr/TypeProposition? :then subtype-type-proposition*)
             (sub-helper f1 f2 fr/TypeProposition? :else subtype-not-type-proposition*))
        (and (sub-helper f1 f2 fr/TypeProposition? :then subtype-type-proposition*)
             (sub-helper f1 f2 fr/NotTypeProposition? :else subtype-not-type-proposition*))
        (and (sub-helper f1 f2 fr/NotTypeProposition? :then subtype-not-type-proposition*)
             (sub-helper f1 f2 fr/NotTypeProposition? :else subtype-not-type-proposition*))
        (and (sub-helper f1 f2 fr/NotTypeProposition? :then subtype-not-type-proposition*)
             (sub-helper f1 f2 fr/TypeProposition? :else subtype-type-proposition*))))))

(defn ^:private subtype-proposition* [A f1 f2 opts]
  {:pre [(fr/Proposition? f1)
         (not (fr/NoProposition? f1))
         (fr/Proposition? f2)
         (not (fr/NoProposition? f2))]
   :post [(or (nil? %) (set? %))]}
  ; assume disjunctive normal form
  ; ie. (V (^ ...) (^ ...))
  (cond
    (= f1 f2) A
    (fr/TopProposition? f2) A
    (fr/BotProposition? f1) A

    (and (fr/TypeProposition? f1)
         (fr/TypeProposition? f2))
    (subtype-type-proposition* A f1 f2 opts)

    (and (fr/NotTypeProposition? f1)
         (fr/NotTypeProposition? f2))
    (subtype-not-type-proposition* A f1 f2 opts)

    (fr/AndProposition? f2) (if (every? (fn [f2*]
                                     (subtype-proposition* A f1 f2* opts))
                                   (:fs f2))
                         A
                         (report-not-subtypes f1 f2))
    (fr/AndProposition? f1) (some (fn [f1*]
                               (subtype-proposition* A f1* f2 opts))
                             (:fs f1))
    (fr/OrProposition? f1) (if (every? (fn [f1*]
                                    (subtype-proposition* A f1* f2 opts))
                                  (:fs f1))
                        A
                        (report-not-subtypes f1 f2))
    (fr/OrProposition? f2) (some (fn [f2*]
                              (subtype-proposition* A f1 f2* opts))
                            (:fs f2))
    :else (report-not-subtypes f1 f2)))


(defn subtype-Result
  [A
   {t1 :t f1 :fl o1 :o :as s}
   {t2 :t f2 :fl o2 :o :as t}
   opts]
  (cond
    ;trivial case
    (and (= o1 o2)
         (subtype-proposition-set* A f1 f2 opts))
    (subtypeA* A t1 t2 opts)

    ;we can ignore some interesting results
    (and (orep/EmptyObject? o2)
         (= f2 (fops/-FS fr/-top fr/-top)))
    (subtypeA* A t1 t2 opts)

    (and (orep/EmptyObject? o2)
         (= f1 f2))
    (subtypeA* A t1 t2 opts)

    ;special case for (& (is y sym) ...) <: (is y sym)
    (and (fr/AndProposition? (:then f1))
         (fr/TypeProposition? (:then f2))
         (every? fops/atomic-proposition? (:fs (:then f1)))
         (= 1 (count (filter fr/TypeProposition? (:fs (:then f1)))))
         (= fr/-top (:else f2))
         (= o1 o2))
    (let [f1-tf (first (filter fr/TypeProposition? (:fs (:then f1))))]
      (if (= f1-tf (:then f2))
        (subtypeA* A t1 t2 opts)
        (report-not-subtypes t1 t2)))

    :else (report-not-subtypes t1 t2)))

(defn ^:private subtype-TypeFn-rands
  [A tfn rands1 rands2 opts]
  {:pre [(r/TypeFn? tfn)
         (every? r/Type? rands1)
         (every? r/Type? rands2)]
   :post [(or (nil? %) (set? %))]}
  (if (and (= (count rands1)
              (count rands2)
              (count (:variances tfn)))
           (every?' (fn [v l r]
                      {:pre [(r/variance? v)
                             (r/Type? l)
                             (r/Type? r)]}
                      (case v
                        :covariant (subtypeA* A l r opts)
                        :contravariant (subtypeA* A r l opts)
                        :invariant (and (subtypeA* A l r opts)
                                        (subtypeA* A r l opts))
                        (err/int-error (str "Unknown variance: " v) opts)))
                    (:variances tfn) rands1 rands2))
    A
    (report-not-subtypes rands1 rands2)))

(defn subtype-TApp
  [A s t opts]
  {:pre [(r/TApp? s)
         (r/TApp? t)]}
  (let [s (update s :rator c/fully-resolve-type opts)
        t (update t :rator c/fully-resolve-type opts)
        _ (assert (= (:rator s) (:rator t)))]
    (cond
      (and (r/F? (:rator s))
           (r/F? (:rator t)))
      (let [{:keys [upper-bound] :as bnd} (free-ops/free-with-name-bnds (-> s :rator :name) opts)]
        (cond 
          (not bnd) (err/int-error (str "No bounds for " (:name s)) opts)
          :else (let [upper-bound (c/fully-resolve-type upper-bound opts)]
                  (if (r/TypeFn? upper-bound)
                    (subtype-TypeFn-rands A upper-bound (:rands s) (:rands t) opts)
                    (report-not-subtypes s t)))))
      (r/TypeFn? (:rator s))
      (let [rator (:rator s)
            variances (:variances rator)
            names (vrepeatedly (:nbound rator) #(gensym "TypeFn-sub"))
            bbnds (c/TypeFn-bbnds* names rator opts)]
        (if (and (= (count variances)
                    (count (:rands s))
                    (count (:rands t)))
                 (every?' (fn [variance bnd s t]
                            (when-not (r/Bounds? bnd)
                              (err/nyi-error (str "TypeFn bounds " #?(:scittle (type bnd) :default (class bnd))) opts))
                            (let [{:keys [lower-bound upper-bound]} bnd
                                  chk (fn [s t]
                                        (and (subtypeA* A lower-bound s opts)
                                             (subtypeA* A t upper-bound opts)
                                             (subtypeA* A s t opts)))]
                              (case variance
                                :covariant (chk s t)
                                :contravariant (chk t s)
                                :invariant (and (chk s t)
                                                (chk t s)))))
                          variances bbnds (:rands s) (:rands t)))
          A
          (report-not-subtypes s t)))
      :else (report-not-subtypes s t))))

(defn subtype-Bounds [A S T opts]
  {:pre [(r/Bounds? S)
         (r/Bounds? T)]}
  (and (subtypeA* A (:upper-bound S) (:upper-bound T) opts)
       (subtypeA* A (:lower-bound T) (:lower-bound S) opts)
       #_(subtypeA* A (:lower-bound S) (:upper-bound S) opts)
       #_(subtypeA* A (:lower-bound T) (:upper-bound T) opts)))

(defn subtype-TypeFn
  [A S T opts]
  {:pre [(r/TypeFn? S)
         (r/TypeFn? T)]}
  (let [;instantiate both type functions with the same names
        names (vrepeatedly (:nbound S) #(gensym "subtype-TypeFn"))
        sbnds (c/TypeFn-bbnds* names S opts)
        tbnds (c/TypeFn-bbnds* names T opts)
        sbody (c/TypeFn-body* names sbnds S opts)
        tbody (c/TypeFn-body* names tbnds T opts)]
    (if (and (= (:nbound S) (:nbound T))
             (= (:variances S) (:variances T))
             (every?' (fn [lbnd rbnd]
                        ;;TODO register kind of frees
                        (subtype-Bounds A rbnd lbnd opts))
                      sbnds tbnds))
      (subtypeA* A sbody tbody (free-ops/with-bounded-frees opts names
                                 ;;FIXME which side?
                                 sbnds))
      (report-not-subtypes S T))))

#?(:scittle nil :default
(defn subtype-PrimitiveArray
  [A s t opts]
  {:pre [(r/PrimitiveArray? s)
         (r/PrimitiveArray? t)]}
  (if (and ;(= (:jtype s) (:jtype t))
           ;contravariant
           (subtypeA* A
                      (:input-type t)
                      (:input-type s)
                      opts)
           ;covariant
           (subtypeA* A
                      (:output-type s)
                      (:output-type t)
                      opts))
    A
    (report-not-subtypes s t)))
)

(defn ^:private subtype-rclass-or-datatype-with-protocol
  [A s t opts]
  {:pre [((some-fn r/RClass? r/DataType?) s)
         ((some-fn r/Protocol? r/Satisfies?) t)]
   :post [(or (set? %) (nil? %))]}
  (let [s-kind (cond
                 (r/RClass? s) (do (impl/assert-clojure (str "subtype-rclass-or-datatype-with-protocol not yet implemented for implementations other than Clojure: "
                                                             (prs/unparse-type s opts) " " (prs/unparse-type t opts))
                                                        opts)
                                   :RClass)
                 (r/DataType? s) :DataType
                 :else (err/int-error (str "what is this? " s) opts))
        ;first try and find the datatype in the protocol's extenders
        in-protocol-extenders? (impl/impl-case opts
                                 :clojure (boolean
                                            (seq
                                              (sequence
                                                (comp (filter class?)
                                                      (map coerce/Class->symbol)
                                                      (filter #{(:the-class s)}))
                                                (c/Protocol-normal-extenders t opts))))
                                 :cljs (err/nyi-error "Protocol extenders under ClojureScript" opts))
        relevant-ancestor (some (fn [p] 
                                  (let [p (c/fully-resolve-type p opts)]
                                    (when (and ((some-fn r/Protocol? r/Satisfies?) p)
                                               (= (:the-var p) (:the-var t)))
                                      p)))
                                ((case s-kind
                                   :RClass c/RClass-supers*
                                   :DataType c/Datatype-ancestors)
                                 s
                                 opts))]
    (cond
      ; the extension is via the protocol
      (or in-protocol-extenders?
          ; extension via the protocol's interface, or explicitly overriden
          relevant-ancestor)
      (let [relevant-protocol-extender (or relevant-ancestor
                                           ((case s-kind
                                              :RClass c/RClass-of-with-unknown-params
                                              :DataType c/DataType-with-unknown-params)
                                            (:the-class s)
                                            opts))]
        (subtypeA* A relevant-protocol-extender t opts))
      :else (report-not-subtypes s t))))

(defn subtype-Satisfies
  [A s t]
  {:pre [((some-fn r/Protocol? r/Satisfies?) s)
         (r/Satisfies? t)]}
  (if (= (:the-var s) (:the-var t))
    A
    (report-not-subtypes s t)))

;(t/ann subtype-datatype-rclass [DataType RClass -> Seen])
(defn ^:private subtype-datatype-rclass
  [A s t opts]
  {:pre [(r/DataType? s)
         (r/RClass? t)]}
  (impl/assert-clojure opts)
  (if-some [relevant-datatype-ancestor (some (fn [p]
                                               (let [p (c/fully-resolve-type p opts)]
                                                 (when (and (r/RClass? p)
                                                            (= (:the-class p) (:the-class t)))
                                                   p)))
                                             (c/Datatype-ancestors s opts))]
    (subtypeA* A s relevant-datatype-ancestor opts)
    (report-not-subtypes s t)))

(defn- subtype-datatypes-or-records
  [A
   {cls1 :the-class poly1 :poly? :as s} 
   {cls2 :the-class poly2 :poly? :as t}
   opts]
  {:pre [(every? r/DataType? [s t])]}
  (if (and (= cls1 cls2)
           (every?' (fn [v l r]
                      (case v
                        :covariant (subtypeA* A l r opts)
                        :contravariant (subtypeA* A r l opts)
                        :invariant (and (subtypeA* A l r opts)
                                        (subtypeA* A r l opts))))
                    (:variances s) poly1 poly2))
    A
    (report-not-subtypes s t)))

; does this really help?
(defn class-isa?
  "A faster version of isa?, both parameters must be classes"
  [s t]
  (#?(:cljr Type/.IsAssignableFrom :default Class/.isAssignableFrom) t s))

; (Cons Integer) <: (Seqable Integer)
; (ancestors (Seqable Integer)

(defn- subtype-RClass-common-base
  [A
   {polyl? :poly? lcls-sym :the-class :as s}
   {polyr? :poly? rcls-sym :the-class :as t}
   opts]
  (impl/assert-clojure opts)
  (let [subtypeA* #(subtypeA* A %1 %2 opts)
        {variances :variances} s]
    (and (= lcls-sym rcls-sym)
         (or (and (empty? polyl?) (empty? polyr?))
             (and (seq polyl?)
                  (seq polyr?)
                  (every?' #(case %1
                              :covariant (subtypeA* %2 %3)
                              :contravariant (subtypeA* %3 %2)
                              (and (subtypeA* %2 %3)
                                   (subtypeA* %3 %2)))
                           variances
                           polyl?
                           polyr?))))))

;(IPersistentMap Class Class)
(def boxed-primitives
  #?(:cljr {} ;; TODO anything to say here?
     :scittle {} ; no primitive classes under Scittle
     :default
     {Byte/TYPE Byte
      Short/TYPE Short
      Integer/TYPE Integer
      Long/TYPE Long
      Float/TYPE Float
      Double/TYPE Double
      Character/TYPE Character
      Boolean/TYPE Boolean}))

;[RClass RClass -> Boolean]
(defn coerce-RClass-primitive
  [s t opts]
  {:pre [((some-fn r/RClass? r/Instance?) s)
         ((some-fn r/RClass? r/Instance?) t)]}
  (impl/assert-clojure opts)
  (cond
    ; (U Integer Long) <: (U int long)
    (and 
      (#{(c/RClass-of '#?(:cljr System.Int32 :default java.lang.Integer) opts) (c/RClass-of '#?(:cljr System.Int64 :default java.lang.Long) opts)} s)
      (#{(c/RClass-of 'int opts) (c/RClass-of 'long opts)} t))
    true

    :else
    (let [spcls (coerce/symbol->Class (:the-class s))
          tpcls (coerce/symbol->Class (:the-class t))
          scls (or (boxed-primitives spcls)
                   spcls)
          tcls (or (boxed-primitives tpcls)
                   tpcls)]
      (class-isa? scls tcls))))

(defn subtype-RClass
  [A s t opts]
  {:pre [((some-fn r/RClass? r/Instance?) s)
         ((some-fn r/RClass? r/Instance?) t)]}
  (impl/assert-clojure opts)
  (let [scls (r/RClass->Class s)
        tcls (r/RClass->Class t)]
    (cond
      (or (r/Instance? s) (r/Instance? t))
      (if (r/Instance? t)
        ;; (U RClass Instance) <: Instance
        (if (class-isa? scls tcls)
          A
          (report-not-subtypes s t))
        ;;  :< (U RClass Instance)
        ;find a supertype of s that is the same base as t, and subtype of it
        (some #(let [frt (c/fully-resolve-type % opts)]
                 (when (and (or (r/RClass? frt) (r/Instance? frt))
                            (= (:the-class t) (:the-class frt)))
                   (subtype-RClass-common-base A frt t opts)))
              (c/RClass-supers* s opts)))

      :else
      ;; RClass <: RClass
      (let [{polyl? :poly?} s
            {polyr? :poly?} t]
        (if (or
              ; use java subclassing
              (and (empty? polyl?)
                   (empty? polyr?)
                   (class-isa? scls tcls))

              ;same base class
              (and (= scls tcls)
                   (subtype-RClass-common-base A s t opts))

              ;one is a primitive, coerce
              (and (or (#?(:cljr .IsPrimitive :default .isPrimitive) scls)
                       (#?(:cljr .IsPrimitive :default .isPrimitive) tcls))
                   (coerce-RClass-primitive s t opts))

              ;find a supertype of s that is the same base as t, and subtype of it
              (some #(when (r/RClass? %)
                       (and (= (:the-class t) (:the-class %))
                            (subtype-RClass-common-base A % t opts)))
                    (map #(c/fully-resolve-type % opts) (c/RClass-supers* s opts))))
          A
          (report-not-subtypes s t))))))

;subtype if t includes all of s. 
;tl <= sl, su <= tu
(defn subtype-CountRange
  [A
   {supper :upper slower :lower :as s}
   {tupper :upper tlower :lower :as t}]
  (if (and (<= tlower slower)
           (or (not tupper)
               (and supper (<= supper tupper))))
    A
    (report-not-subtypes s t)))

;; assume Mu/Poly are Types
(defn has-Type-kind? [t opts]
  (let [t (c/fully-resolve-non-rec-type t opts)]
    (if (r/F? t)
      (if-some [bnd (free-ops/free-with-name-bnds (:name t) opts)]
        (r/Bounds? bnd)
        (err/int-error (str "No bounds for " (:name t)
                            " " (binding [*print-meta* true] (pr-str (:typed.cljc.checker.tvar-bnds/current-tvar-bnds opts))))
                       opts))
      (not (r/Kind? t)))))

(defn has-kind? [t kind opts]
  {:post [(boolean? %)]}
  (cond
    (r/Bounds? kind) (AND (has-Type-kind? t opts)
                          (OR (= kind r/no-bounds)
                              (AND (subtype? (:lower-bound kind) t opts)
                                   (subtype? t (:upper-bound kind) opts))))
    (r/Regex? kind) (case (:kind kind)
                      :* (let [inner-kind (-> kind :types first)]
                           ;(prn "inner-kind" inner-kind)
                           (AND (r/Regex? t)
                                (case (:kind t)
                                  :cat (every? #(has-kind? % inner-kind opts) (:types t))
                                  ;;TODO
                                  (err/nyi-error (str "non cat regex kinds " (prs/unparse-type kind opts)) opts))))
                      (err/nyi-error (str "non * regex kinds " (prs/unparse-type kind opts)) opts))
    :else (err/nyi-error (str "non-type kinds: " (prs/unparse-type kind opts)) opts)))
