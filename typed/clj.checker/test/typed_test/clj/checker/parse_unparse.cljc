(ns ^:typed.clojure typed-test.clj.checker.parse-unparse
  "Tests of typed.clj.checker.parse-unparse. The platform-independent tests run on the
  JVM and under Scittle. The tests that run the checker or use type names only the JVM
  defines are excluded from Scittle, with the reader conditional at the end."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.clojure :as t]
            [typed.cljc.checker.test-utils :as tu]
            [typed.cljc.checker.type-ctors :as c]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.proposition-rep :as fr]
            [typed.cljc.checker.proposition-ops :as fo]
            [typed.cljc.checker.type-rep :as r]
            #?@(:cljs [] :default [[typed.clj.checker.test-utils :refer [clj-opts is-tc-e tc-e with-delayed-remove-ns subtype?]]])))

(def ^:private this-ns (ns-name *ns*))

(defn- opts
  "Fresh checker options that parse and unparse in this namespace."
  []
  (-> (tu/fresh-opts)
      (prs/with-parse-ns this-ns)
      (prs/with-unparse-ns this-ns)))

(defn- unparse-opts
  "Options that unparse in a namespace that aliases no typed.clojure names, so the
  names are printed in full."
  []
  (prs/with-unparse-ns (opts) 'clojure.core))

(deftest parse-type-test
  (is (= (c/Poly-body* '(x) (prs/parse-type '(clojure.core.typed/All [x] x) (opts)) (opts))
         (r/make-F 'x)))
  (is (= (c/Poly-body* '(x y) (prs/parse-type '(clojure.core.typed/All [x y] x) (opts)) (opts))
         (r/make-F 'x)))
  (is (= (c/Poly-body* '(x y) (prs/parse-type '(clojure.core.typed/All [x y] y) (opts)) (opts))
         (r/make-F 'y)))
  (is (= (c/Poly-body* '(a b c d e f g h i) (prs/parse-type '(clojure.core.typed/All [a b c d e f g h i] e) (opts)) (opts))
         (r/make-F 'e))))

(deftest polydots-unparse-test
  (is (= '[a b :..]
         (second
           (prs/unparse-type
             (prs/parse-type
               '(clojure.core.typed/All [a b :..]) (opts))
             (opts))))))

(deftest fn-type-parse-test
  (is (not= (fo/-FS fr/-bot fr/-bot)
            (fo/-FS fr/-top fr/-bot)))
  (is (not= (fo/-FS fr/-bot fr/-bot)
            (fo/-FS fr/-bot fr/-top)))
  (is (= (:then (fo/-FS fr/-bot fr/-bot))
         fr/-bot))
  (is (= (:else (fo/-FS fr/-bot fr/-bot))
         fr/-bot))
  (is (= (prs/parse-clj `[t/Any :-> t/Any] (opts))
         (prs/parse-clj `[t/Any :-> t/Any
                          :filters {:then ~'tt :else ~'tt}] (opts))))
  (is (-> (prs/parse-clj `[t/Any :-> t/Any
                           :filters {:then ~'ff :else ~'ff}] (opts))
          :types first :rng :fl
          (= (fo/-FS fr/-bot fr/-bot))))
  (is (-> (prs/parse-clj `[t/Any :-> t/Any
                           :filters {:then ~'ff :else ~'ff}] (opts))
          :types first :rng :fl :then fr/BotProposition?))
  (is (-> (prs/parse-clj `[t/Any :-> t/Any
                           :filters {:then ~'ff :else ~'ff}] (opts))
          :types first :rng :fl :else fr/BotProposition?)))

(deftest parse-type-fn-test
  (is (= (prs/parse-type '[nil :* -> nil] (opts))
         (r/make-FnIntersection (r/make-Function [] r/-nil :rest r/-nil))))
  (is (= (prs/parse-type '(clojure.core.typed/All [x :..] [nil :.. x -> nil]) (opts))
         (c/PolyDots* '(x) [r/dotted-no-bounds]
                      (r/make-FnIntersection (r/make-Function [] r/-nil :drest (r/DottedPretype1-maker r/-nil 'x)))
                      (opts)))))

(deftest poly-named-test
  (is (= (prs/unparse-type
           (prs/parse-clj
             '(typed.clojure/All [:named [a b]] [a -> b]) (opts))
           (unparse-opts))
         '(typed.clojure/All [:named [a b]] [a :-> b])))
  (is (= (prs/unparse-type
           (prs/parse-clj
             '(typed.clojure/All [a :.. :named [b c]]
                                 [c b a :.. a -> b]) (opts))
           (unparse-opts))
         '(typed.clojure/All [a :.. :named [b c]]
                             [c b a :.. a :-> b]))))

(deftest bad-dots-Poly-test
  ;; no dots in variable
  (is (tu/throws-tc-error?
        (prs/parse-clj '(clojure.core.typed/All [:.. a] [a -> a]) (opts))))
  (is (tu/throws-tc-error?
        (prs/parse-clj '(clojure.core.typed/All [. a] [a -> a]) (opts))))
  (is (tu/throws-tc-error?
        (prs/parse-clj '(clojure.core.typed/All [. a] [a -> a]) (opts))))
  ; no nil/true/false
  (is (tu/throws-tc-error?
        (prs/parse-clj `(clojure.core.typed/All [~(symbol "nil")] [nil :-> nil]) (opts))))
  (is (tu/throws-tc-error?
        (prs/parse-clj `(clojure.core.typed/All [~(symbol "true")] [nil :-> nil]) (opts))))
  (is (tu/throws-tc-error?
        (prs/parse-clj `(clojure.core.typed/All [~(symbol "false")] [nil :-> nil]) (opts))))
  ; no ns qualified
  (is (tu/throws-tc-error?
        (prs/parse-clj `(clojure.core.typed/All [a/b] [nil :-> nil]) (opts))))
  ; non-symbol
  (is (tu/throws-tc-error?
        (prs/parse-clj `(clojure.core.typed/All [:a] [nil :-> nil]) (opts))))
  ; bad kw args
  (is (tu/throws-tc-error?
        (prs/parse-clj `(clojure.core.typed/All [:a :b] [nil :-> nil]) (opts))))
  ; missing rest arg
  (is (tu/throws-tc-error?
        (prs/parse-clj `[:* :-> nil] (opts))))
  ; missing plus arg
  (is (tu/throws-tc-error?
        (prs/parse-clj `[:+ :-> nil] (opts))))
  ; missing dotted arg
  (is (tu/throws-tc-error?
        (prs/parse-clj `[:.. :-> nil] (opts))))
  ; missing optional arg
  (is (tu/throws-tc-error?
        (prs/parse-clj `[:? :-> nil] (opts))))
  (is (tu/throws-tc-error?
        (prs/parse-clj `[<... :-> nil] (opts)))))

(deftest bad-All-test
  (is (tu/throws-tc-error?
        (prs/parse-clj `(t/All nil []) (opts)))))

(deftest bad-HVec-test
  (is (tu/throws-tc-error?
        (prs/parse-clj `(t/HVec :a) (opts)))))

(deftest Infer-test
  (is (r/wild? (prs/parse-clj `t/Infer (opts)))))

;; The JVM-only tests: they run the checker, or use type names that Scittle does not
;; define. They are excluded from Scittle.
#?(:cljs :ignore
   :default
   (do
     (defn- jvm-opts
       "The JVM checker's options, with its aliases and annotations, parsing in this
       namespace."
       []
       (prs/with-parse-ns (clj-opts) this-ns))

     (defn- jvm-unparse-in-opts
       "The options of jvm-opts, unparsing in this namespace."
       []
       (prs/with-unparse-ns (jvm-opts) this-ns))

#_
(deftest parse-tfn-test
  (is-tc-e 1)
  (is (= (prs/unparse-type (prs/parse-type `(t/TFn [[~'a :variance :covariant]] (t/U t/Int t/Bool ~'a)) (jvm-unparse-in-opts)) (jvm-opts))
         '(t/TFn [[a :variance :covariant]] (t/U t/Int t/Bool a))))
  (is (= (prs/unparse-type (prs/parse-type `(t/TFn [[~'a :variance :covariant]] (t/U t/Bool t/Int ~'a)) (jvm-unparse-in-opts)) (jvm-opts))
         '(t/TFn [[a :variance :covariant]] (t/U t/Bool t/Int a))))
  (is (= (prs/unparse-type (prs/parse-type `(t/TFn [[~'a :variance :covariant]] (t/I t/Int t/Bool ~'a)) (jvm-unparse-in-opts)) (jvm-opts))
         '(t/TFn [[a :variance :covariant]] (t/I t/Int t/Bool a))))
  (is (= (prs/unparse-type (prs/parse-type `(t/TFn [[~'a :variance :covariant]] (t/I t/Bool t/Int ~'a)) (jvm-unparse-in-opts)) (jvm-opts))
         '(t/TFn [[a :variance :covariant]] (t/I t/Bool t/Int a))))
  (is (= (prs/unparse-type (prs/parse-type `(t/TFn [[~'a :variance :covariant]] (t/SequentialSeq ~'a)) (jvm-unparse-in-opts)) (jvm-opts))
         '(t/TFn [[a :variance :covariant]] (t/SequentialSeq a))))
  (is (= (prs/unparse-type (prs/parse-type `(t/TFn [[~'a :variance :covariant]]
                                                   (t/I (t/SequentialSeq ~'a)
                                                        (Iterable ~'a)
                                                        (java.util.Collection ~'a)
                                                        (java.util.List ~'a)
                                                        clojure.lang.IObj)) (jvm-opts))
                           (jvm-unparse-in-opts))
         '(t/TFn [[a :variance :covariant]] (t/I (t/SequentialSeq a) (Iterable a) (java.util.Collection a) (java.util.List a) IObj))))
  (is (= (prs/unparse-type (prs/parse-type `(t/TFn [[~'a :variance :covariant]] t/Type) (jvm-unparse-in-opts)) (jvm-opts))
         '(t/TFn [[a :variance :invariant]] t/Type))))

(deftest unparse-free-scoping-test
  (is (= (second
           (prs/unparse-type
             (prs/parse-type
               `(t/All ~'[a b] [t/Any t/Any :-> t/Any]) (jvm-opts)) (jvm-opts)))
         '[a b]))
  (is (= (rest (prs/unparse-type (prs/parse-type `(t/TFn ~'[[a :variance :covariant]] ~'a) (jvm-unparse-in-opts)) (jvm-opts)))
         '([[a :variance :covariant]] a)))
  (is (= '([a b] [a b :-> [a b :-> nil]])
         (with-delayed-remove-ns
           (->
             (tc-e
               (fn :forall [a b]
                 [f :- a, coll :- b] :- [a b :-> nil]
                 (fn
                   [x :- a
                    y :- b]))
               (t/All [a b] [a b :-> [a b :-> nil]]))
             :t
             (prs/unparse-type (jvm-opts))
             rest)))))

(deftest expanded-regex-test
  (is (= (prs/parse-clj `[(t/? t/Any) :-> t/Any] (jvm-opts))
         (prs/parse-clj `(t/IFn [:-> t/Any]
                                [t/Any :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/? t/Bool) t/Any (t/? t/Int) :-> t/Any] (jvm-opts))
         (prs/parse-clj
           `(t/IFn [t/Any :-> t/Any]
                   [t/Any t/Int :-> t/Any]
                   [t/Bool t/Any :-> t/Any]
                   [t/Bool t/Any t/Int :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/* t/Bool) :-> t/Any] (jvm-opts))
         (prs/parse-clj `[t/Bool :* :-> t/Any] (jvm-opts))))
  (is (not= (prs/parse-clj `[(t/* t/Bool) :-> t/Any] (jvm-opts))
            (prs/parse-clj `[(t/HSequential [t/Bool] :repeat true) ~'<* :-> t/Any] (jvm-opts))))
  (is (tu/throws-tc-error? (prs/parse-clj `[:-> (t/? t/Bool)] (jvm-opts))))
  (is (= (prs/parse-clj `[(t/? t/Int) (t/* t/Bool) :-> t/Any] (jvm-opts))
         (prs/parse-clj `(t/IFn [t/Bool :* :-> t/Any]
                                [t/Int t/Bool :* :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/? t/Int) (t/+ t/Bool) :-> t/Any] (jvm-opts))
         (prs/parse-clj `(t/IFn [t/Bool :+ :-> t/Any]
                                [t/Int t/Bool :+ :-> t/Any]) (jvm-opts))
         (prs/parse-clj `(t/IFn [t/Bool t/Bool :* :-> t/Any]
                                [t/Int t/Bool t/Bool :* :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/cat t/Int t/Bool) :-> t/Any] (jvm-opts))
         (prs/parse-clj `[t/Int t/Bool :-> t/Any] (jvm-opts))))
  (is (= (prs/parse-clj `[(t/cat t/Int t/Bool) (t/? t/Any) :-> t/Any] (jvm-opts))
         (prs/parse-clj `(t/IFn [t/Int t/Bool :-> t/Any]
                                [t/Int t/Bool t/Any :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/* (t/cat t/Int t/Bool)) :-> t/Any] (jvm-opts))
         (prs/parse-clj `[(t/HSequential [t/Int t/Bool] :repeat true) ~'<* :-> t/Any] (jvm-opts))))
  (is (= (prs/parse-clj `[(t/cat t/Int t/Bool) :* :-> t/Any] (jvm-opts))
         (prs/parse-clj `[(t/HSequential [t/Int t/Bool] :repeat true) ~'<* :-> t/Any] (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [x# y#] [[x# x# :-> t/Int] (t/* (t/cat x# y#)) :-> (t/Map x# y#)]) (jvm-opts))
         (prs/parse-clj `(t/All [x# y#] [[x# x# :-> t/Int] (t/HSequential [x# y#] :repeat true) ~'<* :-> (t/Map x# y#)]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [x# y#] [[x# x# :-> t/Int] (t/cat x# y#) :* :-> (t/Map x# y#)]) (jvm-opts))
         (prs/parse-clj `(t/All [x# y#] [[x# x# :-> t/Int] (t/HSequential [x# y#] :repeat true) ~'<* :-> (t/Map x# y#)]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/alt (t/cat (t/? java.io.Reader))
                                 (t/cat java.io.Reader t/Bool)
                                 (t/cat java.io.Reader t/Bool t/Any (t/? t/Bool)))
                          :-> t/Any] (jvm-opts))
         (prs/parse-clj `(t/IFn [:-> t/Any]
                                [java.io.Reader :-> t/Any]
                                [java.io.Reader t/Bool :-> t/Any]
                                [java.io.Reader t/Bool t/Any :-> t/Any]
                                [java.io.Reader t/Bool t/Any t/Bool :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/? t/Bool) (t/? t/Int) :-> t/Any] (jvm-opts))
         (prs/parse-clj `(t/IFn [:-> t/Any]
                                [t/Int :-> t/Any]
                                [t/Bool :-> t/Any]
                                [t/Bool t/Int :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/alt (t/? t/Bool) (t/? t/Int) (t/* t/Int)) :-> t/Any] (jvm-opts))
         (prs/parse-clj `(t/IFn [:-> t/Any]
                                [t/Bool :-> t/Any]
                                [t/Int :-> t/Any]
                                [t/Int :* :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/IFn [(t/? (t/cat (t/? t/AnyInteger) t/Num)) :-> (t/ASeq t/AnyInteger)]
                                [t/AnyInteger t/Num t/AnyInteger :-> (t/ASeq t/AnyInteger)]
                                [t/Num t/Num (t/? t/Num) :-> (t/ASeq t/Num)]) (jvm-opts))
         (prs/parse-clj `(t/IFn [:-> (t/ASeq t/AnyInteger)]
                                [t/Num :-> (t/ASeq t/AnyInteger)]
                                [t/AnyInteger t/Num :-> (t/ASeq t/AnyInteger)]
                                [t/AnyInteger t/Num t/AnyInteger :-> (t/ASeq t/AnyInteger)]
                                [t/Num t/Num :-> (t/ASeq t/Num)]
                                [t/Num t/Num t/Num :-> (t/ASeq t/Num)]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [x#] [(t/Sorted x#) [t/Int t/Int :-> t/Bool] t/Int (t/? (t/cat t/Int t/Int t/Int)) :-> (t/Nilable (t/ASeq x#))]) (jvm-opts))
         (prs/parse-clj `(t/All [y#] (t/IFn [(t/Sorted y#) [t/Int t/Int :-> t/Bool] t/Int :-> (t/Nilable (t/ASeq y#))]
                                            [(t/Sorted y#) [t/Int t/Int :-> t/Bool] t/Int t/Int t/Int t/Int :-> (t/Nilable (t/ASeq y#))])) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/alt (t/cat (t/U t/Keyword t/Sym t/Str))
                                 (t/cat t/Str t/Str))
                          :-> (t/Option t/Keyword)] (jvm-opts))
         (prs/parse-clj `(t/IFn [(t/U t/Keyword t/Sym t/Str) :-> (t/Option t/Keyword)]
                                [t/Str t/Str :-> (t/Option t/Keyword)]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [a#] [t/Int (t/? t/Int) (t/? t/Int) (t/Seqable a#) :-> (t/ASeq (t/NonEmptyASeq a#))]) (jvm-opts))
         (prs/parse-clj `(t/All [a#] (t/IFn [t/Int (t/Seqable a#) :-> (t/ASeq (t/NonEmptyASeq a#))]
                                            [t/Int t/Int (t/Seqable a#) :-> (t/ASeq (t/NonEmptyASeq a#))]
                                            [t/Int t/Int t/Int (t/Seqable a#) :-> (t/ASeq (t/NonEmptyASeq a#))])) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [m# k# v# c# :..] [m# k# v# (t/cat c# c#) :.. c# :-> (t/Assoc m# k# v# c# :.. c#)]) (jvm-opts))
         (prs/parse-clj `(t/All [m# k# v# c# :..] [m# k# v# (t/HSequential [c# c#] :repeat true) <... c# :-> (t/Assoc m# k# v# c# :.. c#)]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [m# k# v# c# :..] [nil k# v# (t/cat c# c#) :.. c# :-> (t/Assoc nil k# v# c# :.. c#)]) (jvm-opts))
         (prs/parse-clj `(t/All [m# k# v# c# :..] [nil k# v# (t/HSequential [c# c#] :repeat true) <... c# :-> (t/Assoc nil k# v# c# :.. c#)]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [m# k# v#] [nil k# v# (t/* (t/cat k# v#)) :-> (t/Map k# v#)]) (jvm-opts))
         (prs/parse-clj `(t/All [m# k# v#] [nil k# v# (t/* (t/cat k# v#)) :-> (t/Map k# v#)]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [m# k# v#] [nil k# v# (t/* (t/cat k# v#)) :-> (t/Map k# v#)]) (jvm-opts))
         (prs/parse-clj `(t/All [m# k# v#] [nil k# v# (t/HSequential [k# v#] :repeat true) ~'<* :-> (t/Map k# v#)]) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [a# y#] [[(t/* a#) :-> y#] (t/* a#) :-> [(t/* a#) :-> y#]]) (jvm-opts))
         (prs/parse-clj `(t/All [a# y#] [[a# :* :-> y#] a# :* :-> [a# :* :-> y#]]) (jvm-opts))))
  (is (-> (prs/parse-clj `[(t/+ [t/Any :-> t/Any]) :-> [t/Any :* :-> t/Any]] (jvm-opts))
          :types
          first
          :rest
          boolean)))

(deftest unexpanded-regex-test
  (is-tc-e :load-checker)
  (let [t (prs/parse-clj `[(t/* t/Int) (t/* t/Bool) :-> t/Any] (jvm-opts))]
    (is (-> t :types count (= 1)) t)
    (is (-> t :types first :kind (= :regex)) t)
    (is (-> t :types first :regex :kind (= :cat)) t)
    (is (= 2 (-> t :types first :regex :types count)) t))
  (let [t (prs/parse-clj `[(t/* t/Int) t/Bool :* :-> t/Any] (jvm-opts))]
    (is (-> t :types count (= 1)) t)
    (is (-> t :types first :kind (= :regex)) t)
    (is (-> t :types first :regex :kind (= :cat)) t)
    (is (= 2 (-> t :types first :regex :types count)) t))
  (is (= (prs/parse-clj `[t/Int :*    t/Bool :* :-> t/Any] (jvm-opts))
         (prs/parse-clj `[t/Int :*    (t/* t/Bool) :-> t/Any] (jvm-opts))
         (prs/parse-clj `[(t/* t/Int) t/Bool :* :-> t/Any] (jvm-opts))
         (prs/parse-clj `[(t/* t/Int) (t/* t/Bool) :-> t/Any] (jvm-opts))))
  (is (= `[t/Int :* t/Bool :* :-> t/Any]
         (prs/unparse-type (prs/parse-clj `[(t/* t/Int) t/Bool :* :-> t/Any] (jvm-unparse-in-opts)) (jvm-opts))))
  (is (= `[t/Bool :* t/Bool :-> t/Any]
         (prs/unparse-type (prs/parse-clj `[(t/* t/Bool) t/Bool :-> t/Any] (jvm-unparse-in-opts)) (jvm-opts))))
  (is (= `[t/Int t/Int :* t/Bool t/Bool :* :-> t/Any]
         (prs/unparse-type (prs/parse-clj `[(t/+ t/Int) (t/+ t/Bool) :-> t/Any] (jvm-unparse-in-opts)) (jvm-opts))))
  (is (= `[t/Int t/Int :* t/Bool :* :-> t/Any]
         (prs/unparse-type (prs/parse-clj `[(t/+ t/Int) (t/* t/Bool) :-> t/Any] (jvm-unparse-in-opts)) (jvm-opts))))
  (is (= `[t/Int :* t/Bool t/Bool :* :-> t/Any]
         (prs/unparse-type (prs/parse-clj `[(t/* t/Int) (t/+ t/Bool) :-> t/Any] (jvm-unparse-in-opts)) (jvm-opts))))
  (is (= `(t/IFn [t/Bool :* :-> t/Any]
                 [t/Bool :* t/Bool :-> t/Any])
         (prs/unparse-type (prs/parse-clj `[(t/* t/Bool) (t/? t/Bool) :-> t/Any] (jvm-unparse-in-opts)) (jvm-opts))))
  (is (= (prs/parse-clj `(t/All [y# :..] [y# :.. y# :-> t/Any]) (jvm-opts))
         (prs/parse-clj `(t/All [y# :..] [(t/cat y# :.. y#) :-> t/Any]) (jvm-opts))))
  (is (= (r/PolyDots-body-unsafe* (prs/parse-clj `(t/All [y# :..] [y# :.. y# :-> t/Any]) (jvm-opts)))
         (r/PolyDots-body-unsafe* (prs/parse-clj `(t/All [y# :..] [(t/cat y# :.. y#) :-> t/Any]) (jvm-opts)))))
  #_;TODO
  (is (subtype? (r/PolyDots-body-unsafe* (prs/parse-clj `(t/All [y# :..] [y# :.. y#, t/Int :-> t/Any]) (jvm-opts)))
                (r/PolyDots-body-unsafe* (prs/parse-clj `(t/All [y# :..] [(t/cat y# :.. y#) t/Int :-> t/Any]) (jvm-opts)))))
  #_;TODO
  (is (subtype? (prs/parse-clj `(t/All [y# :..] [y# :.. y#, t/Int :-> t/Any]) (jvm-opts))
                (prs/parse-clj `(t/All [y# :..] [(t/cat y# :.. y#) t/Int :-> t/Any]) (jvm-opts))))
  (is (= (prs/parse-clj `[(t/cat t/Int :+ t/Bool :+) :-> t/Any] (jvm-opts))
         (prs/parse-clj `[t/Int :+ t/Bool :+ :-> t/Any] (jvm-opts))
         (prs/parse-clj `[t/Int t/Int :* t/Bool :+ :-> t/Any] (jvm-opts))
         (prs/parse-clj `[t/Int :+ t/Bool t/Bool :* :-> t/Any] (jvm-opts))
         (prs/parse-clj `[(t/+ t/Int) t/Bool :+ :-> t/Any] (jvm-opts))
         (prs/parse-clj `[(t/+ t/Int) (t/+ t/Bool) :-> t/Any] (jvm-opts)))))

(deftest parse-Match-test
  (is-tc-e :load-checker)
  (is (= '(t/Match nil
                   nil :-> nil)
         (prs/unparse-type
           (prs/parse-clj `(t/Match nil
                                    nil :-> nil) (jvm-opts))
           (jvm-unparse-in-opts))))
  (is (= '(t/Match nil
                   [S] (t/Seqable S) :-> S)
         (prs/unparse-type
           (prs/parse-clj `(t/Match nil
                                    [~'S] (t/Seqable ~'S) :-> ~'S) (jvm-opts))
           (jvm-unparse-in-opts))))
  (is (= '(t/Match (t/Seqable t/Int)
                   [T] (t/NilableNonEmptySeq T) :-> T
                   [S] (t/Seqable S) :-> S)
         (prs/unparse-type
           (prs/parse-clj `(t/Match (t/Seqable t/Int)
                                    [~'T] (t/NilableNonEmptySeq ~'T) :-> ~'T
                                    [~'S] (t/Seqable ~'S) :-> ~'S) (jvm-opts))
           (jvm-unparse-in-opts)))))

(deftest parse-Instance-test
  (is (= '(t/Instance Object)
         (prs/unparse-type
           (prs/parse-clj `(t/Instance Object) (jvm-opts))
           (jvm-unparse-in-opts)))))

(t/ann-protocol [[x :variance :invariant]]
                InvariantProtocol)
(defprotocol InvariantProtocol)

(deftest parse-Satisfies-test
  (is (= 'typed.cljc.checker.impl-protocols/TCType
         (prs/unparse-type
           (prs/parse-clj `(t/Satisfies typed.cljc.checker.impl-protocols/TCType) (jvm-opts))
           (jvm-unparse-in-opts))))
  (is (= 'typed.cljc.checker.impl-protocols/TCType
         (prs/unparse-type
           (prs/parse-clj `(t/Satisfies ~'TCType)
                          (assoc (jvm-opts) ::prs/parse-type-in-ns 'typed.cljc.checker.impl-protocols))
           (jvm-unparse-in-opts))))
  (is (= '(t/Satisfies InvariantProtocol)
         (prs/unparse-type
           (prs/parse-clj `(t/Satisfies InvariantProtocol) (jvm-opts))
           (jvm-unparse-in-opts)))))

(deftest parse-UnsupportedPlatform-test
  (testing "UnsupportedPlatform throws an error with platform information"
    (is (thrown-with-msg?
          Throwable
          #"Type alias does not support.*platform"
          (prs/parse-type 'typed.clojure/UnsupportedPlatform (jvm-opts))))))))
