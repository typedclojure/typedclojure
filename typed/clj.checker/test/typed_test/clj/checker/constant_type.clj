(ns ^:typed.clojure typed-test.clj.checker.constant-type
  (:require [clojure.test :refer :all]
            [typed.cljc.checker.constant-type :as ct]
            [typed.cljc.checker.type-ctors :as c]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.cljc.checker.type-rep :as r :refer [ret]]
            [typed.clj.checker.test-utils :refer [clj-opts]]))

(def this-nsym (ns-name *ns*))

(defn- ctype
  "The type of the constant value `v`, as computed by constant-type."
  [v]
  (ct/constant-type v (clj-opts)))

(defn- ty
  "The type denoted by the Typed syntax `s`."
  [s]
  (prs/parse-type s (clj-opts)))

(defn- unparsed
  "The Typed syntax that the type `t` unparses to."
  [t]
  (prs/unparse-type t (clj-opts)))

(deftest atomic-constant-type-test
  (testing "numbers, strings, keywords, symbols, booleans and chars are singleton values"
    (is (= (ctype 1) (r/-val 1)))
    (is (= (ctype 1.5) (r/-val 1.5)))
    (is (= (ctype 3N) (r/-val 3N)))
    (is (= (ctype "s") (r/-val "s")))
    (is (= (ctype :k) (r/-val :k)))
    (is (= (ctype 'a) (r/-val 'a)))
    (is (= (ctype true) (r/-val true)))
    (is (= (ctype \a) (r/-val \a))))
  (testing "nil is the singleton nil value"
    (is (= (ctype nil) (r/-val nil)))))

(deftest double-type-test
  (testing "NaN is not a singleton type, so it widens to Double"
    (is (= (ctype ##NaN) (c/RClass-of Double (clj-opts))))))

(deftest quote-test
  (testing "a quoted symbol is the singleton value of that symbol"
    (is (= (ct/constant-type '(quote x) (clj-opts)) (r/-val 'x))))
  (testing "a quoted list is treated as a constant, not a call"
    (is (= (ct/constant-type '(quote (1 2)) (clj-opts))
           (ty '(clojure.core.typed/HList [(clojure.core.typed/Val 1) (clojure.core.typed/Val 2)]))))))

(deftest class-constant-type-test
  (testing "a regex pattern has type java.util.regex.Pattern"
    (is (= (ctype #"x")
           (c/RClass-of java.util.regex.Pattern (clj-opts)))))
  (testing "an arbitrary object widens to its class with unknown params"
    (let [o (Object.)]
      (is (= (ctype o)
             (c/RClass-of-with-unknown-params Object (clj-opts)))))))

(deftest set-constant-type-test
  (testing "a set of fixed values is an HSet"
    (is (= (ctype #{1 2})
           (ty '(clojure.core.typed/HSet #{1 2})))))
  (testing "a set containing non-fixed values is a Set of their common type"
    (let [o (Object.)]
      (is (= (unparsed (ctype #{o}))
             '(typed.clojure/Set Object))))))

(deftest sequential-constant-type-test
  (testing "a vector is an HVec of its element types"
    (is (= (ctype [1 2])
           (ty '(clojure.core.typed/HVec [(clojure.core.typed/Val 1) (clojure.core.typed/Val 2)])))))
  (testing "a list is an HList"
    (is (= (ctype '(1 2))
           (ty '(clojure.core.typed/HList [(clojure.core.typed/Val 1) (clojure.core.typed/Val 2)])))))
  (testing "a lazy or non-list seq is an HSeq"
    (is (= (ctype (seq [1 2]))
           (ty '(clojure.core.typed/HSeq [(clojure.core.typed/Val 1) (clojure.core.typed/Val 2)])))))
  (testing "elements are typed recursively"
    (is (= (ctype [[1] nil])
           (ty '(clojure.core.typed/HVec [(clojure.core.typed/HVec [(clojure.core.typed/Val 1)])
                                          (clojure.core.typed/Val nil)]))))))

(deftest map-constant-type-test
  (testing "a map with keyword keys is a complete HMap"
    (is (= (ctype {:a 1})
           (ty '(clojure.core.typed/HMap :mandatory {:a (clojure.core.typed/Val 1)} :complete? true)))))
  (testing "values are typed recursively"
    (is (= (ctype {:a [2]})
           (ty '(clojure.core.typed/HMap :mandatory {:a (clojure.core.typed/HVec [(clojure.core.typed/Val 2)])}
                                         :complete? true)))))
  (testing "a map with a non-fixed key is not an HMap"
    (let [o (Object.)]
      (is (= (unparsed (ctype {o 1}))
             '(typed.clojure/I (typed.clojure/ExactCount 1)
                               (IPersistentMap Object (typed.clojure/Val 1))))))))

;; Direct tests of the ConstantType protocol method `constant-ret`.

(defn- o [] (clj-opts))

(deftest nil-constant-ret-test
  (is (= (ct/constant-ret nil (o))
         (ret (r/-val nil)))))

(deftest value-classes-constant-ret-test
  (testing "classes that are singleton value types"
    (doseq [v [1
               (Integer. 1)
               (java.math.BigDecimal. "1.5")
               true
               \a
               'sym
               :kw
               "str"
               3N
               (class "x")]]
      (is (= (ct/constant-ret v (o))
             (ret (r/-val v)))))))

(deftest double-constant-ret-test
  (testing "a finite double is a singleton value"
    (is (= (ct/constant-ret (Double. 1.5) (o))
           (ret (r/-val 1.5)))))
  (testing "NaN widens to Double, since it is not a valid singleton"
    (is (= (ct/constant-ret (Double. Double/NaN) (o))
           (ret (c/RClass-of Double (o)))))))

(deftest pattern-constant-ret-test
  (is (= (ct/constant-ret (re-pattern "x") (o))
         (ret (c/RClass-of java.util.regex.Pattern (o))))))

(deftest object-constant-ret-test
  (is (= (ct/constant-ret (Object.) (o))
         (ret (c/RClass-of-with-unknown-params Object (o))))))

(deftest set-constant-ret-test
  (testing "a set of fixed values is an HSet, with sorted members"
    (is (= (ct/constant-ret #{2 1} (o))
           (ret (r/-hset (r/sorted-type-set [(r/-val 1) (r/-val 2)]))))))
  (testing "a set with a non-fixed member is a clojure Set of the member types"
    (let [obj (Object.)]
      (is (= (ct/constant-ret #{obj} (o))
             (ret (c/-name 'typed.clojure/Set
                           (c/Un [(c/RClass-of-with-unknown-params Object (o))] (o)))))))))

(deftest vector-constant-ret-test
  (is (= (ct/constant-ret [1 2] (o))
         (ret (r/-hvec [(r/-val 1) (r/-val 2)] {} (o)))))
  (testing "elements are typed recursively"
    (is (= (ct/constant-ret [[1]] (o))
           (ret (r/-hvec [(r/-hvec [(r/-val 1)] {} (o))] {} (o))))))
  (testing "an empty vector is an HVec with no elements"
    (is (= (ct/constant-ret [] (o))
           (ret (r/-hvec [] {} (o)))))))

(deftest seq-constant-ret-test
  (testing "a list is an HSequential of kind :list"
    (is (= (ct/constant-ret '(1 2) (o))
           (ret (r/-hsequential [(r/-val 1) (r/-val 2)] {:kind :list} (o))))))
  (testing "a non-list seq is an HSequential of kind :seq"
    (is (= (ct/constant-ret (seq [1 2]) (o))
           (ret (r/-hsequential [(r/-val 1) (r/-val 2)] {:kind :seq} (o))))))
  (testing "a lazy seq is an HSequential of kind :seq"
    (is (= (ct/constant-ret (map identity [1]) (o))
           (ret (r/-hsequential [(r/-val 1)] {:kind :seq} (o)))))))

(deftest map-constant-ret-test
  (testing "a map with fixed keys is a complete HMap"
    (is (= (ct/constant-ret {:a 1} (o))
           (ret (c/-complete-hmap {(r/-val :a) (r/-val 1)} (o))))))
  (testing "values are typed recursively"
    (is (= (ct/constant-ret {:a [2]} (o))
           (ret (c/-complete-hmap {(r/-val :a) (r/-hvec [(r/-val 2)] {} (o))} (o))))))
  (testing "a map with a non-fixed key is an intersection with its count"
    (let [obj (Object.)
          kt (c/RClass-of-with-unknown-params Object (o))]
      (is (= (ct/constant-ret {obj 1} (o))
             (ret (c/In [(c/-name 'typed.clojure/Map
                                  (c/Un [kt] (o))
                                  (c/Un [(r/-val 1)] (o)))
                         (r/make-ExactCountRange 1)]
                        (o))))))))
