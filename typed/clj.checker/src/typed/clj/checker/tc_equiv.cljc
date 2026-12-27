;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clj.checker.tc-equiv
  (:require [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.proposition-rep :as fl]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.check-below :as below]
            [clojure.math.combinatorics :as comb]
            [clojure.core.typed.current-impl :as impl]))

(defn equivable [t opts]
  {:pre [(r/Type? t)]
   :post [((some-fn nil? r/Type?) %)]}
  (or (when (r/Value? t)
        (when ((some-fn string? number? symbol? keyword? nil? true? false? class?) (:val t))
          t))
      (impl/impl-case opts
        :clojure nil
        ; (if (= undefined a)
        ;   .. ; a :- nil
        ;   .. ; a :- (Not nil))
        ; (if (= null a)
        ;   .. ; a :- nil
        ;   .. ; a :- (Not nil))
        :cljs (when ((some-fn r/JSNull? r/JSUndefined?) t)
                (r/-val nil)))))

;; Clojure's `=` and `case` compare numbers of the same category across classes:
;; (= (int 1) 1) is true. So the singleton type of a number only describes the
;; other operand if they can have the same class.
#?(:cljr nil
   :default
   (defn- equal-numbers
     "The numbers of other classes that are = to v."
     [v]
     (cond
       (integer? v) (let [fits? (fn [lower upper] (<= lower v upper))]
                      (cond-> [(bigint v) (biginteger v)]
                        (fits? Long/MIN_VALUE Long/MAX_VALUE) (conj (long v))
                        (fits? Integer/MIN_VALUE Integer/MAX_VALUE) (conj (int v))
                        (fits? Short/MIN_VALUE Short/MAX_VALUE) (conj (short v))
                        (fits? Byte/MIN_VALUE Byte/MAX_VALUE) (conj (byte v))))
       (float? v) (cond-> [(double v)]
                    (== v (unchecked-float v)) (conj (unchecked-float v))))))

(defn- equivable-with
  "The type an operand of type `other` has when it is = to one of type t, or nil
  if unknown."
  [t other opts]
  {:pre [(r/Type? t)
         (r/Type? other)]
   :post [((some-fn nil? r/Type?) %)]}
  (when-some [t (equivable t opts)]
    (or #?(:cljr nil
           :default (impl/impl-case opts
                      :clojure (when (and (r/Value? t)
                                          (number? (:val t))
                                          (not (c/overlap t other opts)))
                                 (some-> (seq (filter #(c/overlap % other opts)
                                                      (map r/-val (equal-numbers (:val t)))))
                                         (c/Un opts)))
                      :cljs nil))
        t)))

(defn identicalable [branch t opts]
  {:pre [(#{:then :else} branch)
         (r/Type? t)]
   :post [((some-fn nil? r/Type?) %)]}
  (or (when (r/Value? t)
        (let [v (:val t)]
          (case branch
            :then (when ((some-fn number? symbol? keyword? nil? true? false? class?) v)
                    t)
            :else (or (when ((some-fn true? false?) v)
                        t)
                      (when (nil? v)
                        (impl/impl-case opts
                          :clojure t
                          ; when (identical? (ann-form ... nil) a) is false, we can't
                          ; say `a` is non-nil (either arg could be JSUndefined or JSNull).
                          :cljs nil))))))
      (impl/impl-case opts
        :clojure nil
        :cljs (when ((some-fn r/JSNull? r/JSUndefined?) t)
                t))))

;[Any TCResult * -> TCResult]
(defn tc-equiv [comparator vs expected opts]
  {:pre [(every? r/TCResult? vs)
         ((some-fn nil? r/TCResult?) expected)]
   :post [(r/TCResult? %)]}
  (assert (not-empty vs))
  (let [[then-equivable else-equivable]
        (case comparator
          (:= :not=) [#(equivable-with %1 %2 opts) #(equivable-with %1 %2 opts)]
          :identical? [(fn [t _] (identicalable :then t opts))
                       (fn [t _] (identicalable :else t opts))])
        ; TODO sequence behaviour is subtle
        ; conservative for now
        vs-combinations (comb/combinations vs 2)
        ;_ (prn (count vs-combinations))
        then-proposition (fo/-and (apply concat
                                    (for [[{t1 :t fl1 :fl o1 :o}
                                           {t2 :t fl2 :fl o2 :o}] vs-combinations]
                                      (concat
                                        (when-some [t1 (then-equivable t1 t2)]
                                          [(fo/-proposition-at t1 o2)])
                                        (when-some [t2 (then-equivable t2 t1)]
                                          [(fo/-proposition-at t2 o1)]))))
                             opts)
        ;_ (prn "then" then-proposition)
        else-proposition (fo/-or (if-let [fs (seq (apply concat
                                                    (for [[{t1 :t fl1 :fl o1 :o}
                                                           {t2 :t fl2 :fl o2 :o}] vs-combinations]
                                                      (concat
                                                        (when-some [t1 (else-equivable t1 t2)]
                                                          ;(prn "else t1" t1 o2 (fo/-not-proposition-at t1 o2))
                                                          [(fo/-not-proposition-at t1 o2)])
                                                        (when-some [t2 (else-equivable t2 t1)]
                                                          ;(prn "else t2" t2 o1 (fo/-not-proposition-at t2 o1))
                                                          [(fo/-not-proposition-at t2 o1)])))))]
                              fs
                              ; ensure we don't simplify to ff if we have more than one
                              ; argument to = (1 arg is always a true value)
                              (when (< 1 (count vs))
                                [fl/-top]))
                            opts)
        ;_ (prn "else" else-proposition)
        [then-proposition else-proposition]  (case comparator
                                     :not= [else-proposition then-proposition]
                                     (:= :identical?) [then-proposition else-proposition])]
    (below/maybe-check-below
      (r/ret (c/Un (concat (when (not= then-proposition fl/-bot)
                             [r/-true])
                           (when (not= else-proposition fl/-bot)
                             [r/-false]))
                   opts)
             (fo/-FS then-proposition else-proposition))
      expected
      opts)))
