(ns ^:typed.clojure typed-test.cljc.checker.type-ctors
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.type-ctors :as c]))

(deftest RClass-of-with-unknown-params-test
  (is-clj (r/Instance?
            (c/RClass-of-with-unknown-params
              `java.lang.Comparable
              (clj-opts))))
  (is-clj (r/RClass?
            (c/RClass-of-with-unknown-params
              `java.lang.Object
              (clj-opts)))))

(deftest RClass-supers*-test
  (is-tc-e :load)
  (is-clj (= #{(c/RClass-of `Object (clj-opts))}
             (c/RClass-supers* (r/Instance-maker `Object) (clj-opts))))
  (is-clj (= (cond-> #{(c/RClass-of Number (clj-opts))
                       (c/RClass-of Object (clj-opts))
                       (c/RClass-of 'java.io.Serializable (clj-opts))
                       (r/Instance-maker `java.lang.Comparable)}
               (try (Class/forName "java.lang.constant.ConstantDesc")
                    true
                    (catch ClassNotFoundException _))
               (into [(c/RClass-of 'java.lang.constant.ConstantDesc (clj-opts))
                      (c/RClass-of 'java.lang.constant.Constable (clj-opts))]))
             (c/RClass-supers* (r/Instance-maker `Integer) (clj-opts))))
  )

(deftest In-test
  (is-clj (not (subtype?
                 (c/-name `t/Nilable (c/-name `t/Int))
                 (c/In [(c/-name `t/Nilable (c/-name `t/Int))
                        (c/-name `t/Int)]
                       (clj-opts)))))
  (is-clj (subtype?
            (c/In [(c/-name `t/Nilable (c/-name `t/Int))
                   (c/-name `t/Int)]
                  (clj-opts))
            (c/-name `t/Nilable (c/-name `t/Int))))
  (is-clj (both-subtype?
            (c/-name `t/Int)
            (c/In [(c/-name `t/Nilable (c/-name `t/Int))
                   (c/-name `t/Int)]
                  (clj-opts)))))

;; Shared by the Poly-open* and PolyDots-open* tests.
(defn- check-open-shape
  "Checks the contract of an open* function on poly. open-fn is Poly-open* or PolyDots-open*,
  body-fn and bbnds-fn are the matching Poly-body*/PolyDots-body* and Poly-bbnds*/PolyDots-bbnds*."
  [poly open-fn body-fn bbnds-fn]
  (let [opts0 (clj-opts)
        res (open-fn poly opts0)
        {:keys [names bbnds body opts]} res]
    (testing "names are fresh symbols, one per bound"
      (is (= (:nbound poly) (count names)))
      (is (every? symbol? names))
      (is (not-any? #{'x 'b} names)))
    (testing "bbnds are instantiated with the fresh names"
      (is (= bbnds (bbnds-fn names poly opts0))))
    (testing "body is instantiated with the fresh names"
      (is (= body (body-fn names poly opts))))
    (testing "returned opts is a new map that binds the fresh names"
      (is (not= opts0 opts)))
    (testing "fresh names differ between calls"
      (is (not= names (:names (open-fn poly opts0)))))))

(deftest Poly-open*-shape-test
  (check-open-shape
    (prs/parse-type `(t/All [[x# :< t/Num]] (t/U x# t/Str)) (clj-opts))
    c/Poly-open*
    c/Poly-body*
    c/Poly-bbnds*))

(deftest Poly-open*-opts-test
  (testing "the body can be subtyped with the returned opts, using the bounds of the fresh names"
    (let [opts0 (clj-opts)
          p (prs/parse-type `(t/All [[x# :< t/Num]] (t/U x# t/Str)) opts0)
          {:keys [body opts]} (c/Poly-open* p opts0)]
      (is (sub/subtype? body (prs/parse-type `(t/U t/Num t/Str) opts0) opts)))))

(deftest PolyDots-open*-shape-test
  (check-open-shape
    (prs/parse-type `(t/All [x# :..] [x# :.. x# :-> t/Any]) (clj-opts))
    c/PolyDots-open*
    c/PolyDots-body*
    c/PolyDots-bbnds*))

(deftest restrict-poly-test
  (testing "restrict of a type with a bounded Poly does not call infer with the wrong number of args"
    (let [opts (clj-opts)
          t1 (prs/parse-type `t/Num opts)
          t2 (prs/parse-type `(t/All [[x# :< t/Num]] (t/U x# t/Str)) opts)
          res (c/restrict t1 t2 opts)]
      (is (sub/subtype? res t1 opts)))))
