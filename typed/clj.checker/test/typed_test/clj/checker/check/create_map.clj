(ns ^:typed.clojure typed-test.clj.checker.check.create-map
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]))

;; Hardcoded support for the composition (clojure.lang.PersistentArrayMap/createAsIfByAssoc
;; (clojure.core/to-array x)), see typed.clj.checker.check.special.create-map. The support is
;; for this composition of operations, not for destructuring, so these tests exercise the
;; composition directly. It appears in destructuring expansions as of Clojure 1.13, but these
;; tests should not change if that expansion changes.

;; Runtime semantics of the composition.
(deftest create-map-of-to-array-runtime-test
  (testing "an array of keyword args builds an array map"
    (is (= {:a 1 :b 2}
           (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '(:a 1 :b 2))))))
  (testing "a repeated key takes its last value"
    (is (= {:a 2}
           (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '(:a 1 :a 2))))))
  (testing "an empty seq builds an empty map"
    (is (= {}
           (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '())))))
  (testing "a nil argument builds an empty map"
    (is (= {}
           (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array nil)))))
  (testing "an array with an odd number of elements is rejected"
    (is (thrown? IllegalArgumentException
                 (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '(:a)))))
    (is (thrown? IllegalArgumentException
                 (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '(:a 1 :b)))))))

;; Type semantics of the composition, which must agree with the runtime above.
(deftest create-map-of-to-array-type-test
  (testing "an argument of any seqable type is accepted"
    (is-tc-e (fn [args :- (t/Seq t/Any)]
               (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array args))))
    (is-tc-e (fn [x :- t/Any]
               (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array x)))))
  (testing "the result is a PersistentArrayMap or nil"
    (is-tc-e (fn [args :- (t/Seq t/Any)]
               (t/ann-form (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array args))
                           (t/U clojure.lang.PersistentArrayMap nil))))
    (is-tc-err (fn [args :- (t/Seq t/Any)]
                 (t/ann-form (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array args))
                             t/Int)))))

;; The composition is typed when its argument is an HMap, not only when it is an Any seq.
(deftest create-map-of-to-array-hmap-type-test
  (testing "an HMap argument is accepted and the result is bound"
    (is-tc-e (fn [m :- (t/HMap :mandatory {:a t/Int})]
               (let [mm (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array m))]
                 mm)))))

;; Realistic sources of the flattened keyword args that the composition receives: a rest
;; argument, apply, concat, a lazy seq, and a seq of map entries.
(deftest create-map-of-to-array-flattened-runtime-test
  (testing "keyword args from a rest argument, apply, concat and lazy seqs"
    (is (= {:a 1 :b 2}
           (clojure.lang.PersistentArrayMap/createAsIfByAssoc
             (to-array (apply list [:a 1 :b 2])))))
    (is (= {:a 1 :b 2}
           (clojure.lang.PersistentArrayMap/createAsIfByAssoc
             (to-array (concat [:a 1] [:b 2])))))
    (is (= {:a 1 :b 2}
           (clojure.lang.PersistentArrayMap/createAsIfByAssoc
             (to-array (map identity [:a 1 :b 2]))))))
  (testing "a seq of map entries is an array of entries, not flattened keyword args"
    (is (= 1 (count (clojure.lang.PersistentArrayMap/createAsIfByAssoc
                      (to-array (seq {:a 1 :b 2}))))))))

(deftest create-map-of-to-array-flattened-type-test
  (testing "keyword args from a seq of Any are accepted"
    (is-tc-e (fn [args :- (t/Seq t/Any)]
               (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array (concat args)))))
    (is-tc-e (fn [args :- (t/Vec t/Any)]
               (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array args)))))
  (testing "a literal seq of keyword args is accepted"
    (is-tc-e (fn []
               (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array (list :a 1 :b 2)))))))

;; A literal seq of keyword args gives the composition an HMap, with a repeated key taking its
;; last value, as at runtime. An odd number of elements is rejected at runtime, so it is not
;; given an HMap.
(deftest create-map-of-to-array-literal-type-test
  (testing "a quoted seq of keyword args has an HMap of its keys and values"
    (is-tc-e (fn []
               (t/ann-form (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '(:a 1 :b 2)))
                           (t/HMap :mandatory {:a (t/Val 1) :b (t/Val 2)} :complete? true))))
    (is-tc-err (fn []
                 (t/ann-form (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '(:a 1 :b 2)))
                             (t/HMap :mandatory {:a (t/Val 2) :b (t/Val 2)} :complete? true)))))
  (testing "a repeated key takes its last value"
    (is-tc-e (fn []
               (t/ann-form (clojure.lang.PersistentArrayMap/createAsIfByAssoc (to-array '(:a 1 :a 2)))
                           (t/HMap :mandatory {:a (t/Val 2)} :complete? true))))))
