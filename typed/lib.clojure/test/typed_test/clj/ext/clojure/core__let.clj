(ns ^:typed.clojure ^:no-doc typed-test.clj.ext.clojure.core__let
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.core.typed :as t]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.test-utils :refer :all]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.utils :as u]))

(deftest let-test
  (is-tc-e (let [a 1] a) t/Int)
  (is-tc-e (let [{:keys [a]} {:a 1}] a) t/Int)
  (is-tc-err (let [{:keys [a]} {:a 1}] a) t/Bool)
  (is-tc-e (let [a (t/ann-form 1 (t/U nil t/Int))
                 _ (assert (integer? a))]
             a)
           t/Int)
  (is-tc-err (let [a (t/ann-form 1 (t/U nil t/Int))]
               a)
             t/Int))

;; Destructuring a seq of keyword args, which expands to
;; (PersistentArrayMap/createAsIfByAssoc (to-array x)) when x is a seq of more than one element.
(deftest let-destructuring-keyword-args-test
  (testing "runtime semantics"
    (is (= 1 (let [{:keys [a]} '(:a 1 :b 2)] a)))
    (is (= 2 (let [{:keys [a]} '(:a 1 :a 2)] a)))
    (is (= 1 (let [{:keys [a]} (seq [:a 1 :b 2])] a)))
    (is (nil? (let [{:keys [a]} nil] a)))
    (is (nil? (let [{:keys [a]} '(:a)] a)))
    (is (thrown? Exception (let [{:keys [a]} '(:a 1 :b)] a))))
  (testing "a quoted seq of keyword args has the type of its value"
    (is-tc-e (let [{:keys [a]} '(:a 1 :b 2)] a) t/Int)
    (is-tc-err (let [{:keys [a]} '(:a 1 :b 2)] a) t/Str))
  (testing "a repeated key has the type of its last value"
    (is-tc-e (let [{:keys [a]} '(:a 1 :a "x")] a) t/Str)
    (is-tc-err (let [{:keys [a]} '(:a 1 :a "x")] a) t/Int))
  (testing "a seq built at runtime is still accepted"
    (is-tc-e (let [{:keys [a]} (seq [:a 1 :b 2])] a) t/Int))
  (testing "keyword args in a rest argument are accepted"
    (is-tc-e (fn [& {:keys [a]}] a) t/Any)))

(deftest let-occurrence-typing-test
  ;; unreachable branches
  (is-tc-e #(let [a (ann-form 'a t/Any)
                  _ (assert (symbol? a))
                  _ (assert (not (symbol? a)))]
              (/ nil nil)))
  (is-tc-e #(let [a (ann-form 'a t/Any)
                  _ (assert (and (symbol? a) (not (symbol? a))))]
              (/ nil nil)))
  (is-tc-e #(let [a (ann-form 'a t/Any)
                  _ (assert (and (symbol? a) (not (symbol? a))))
                  _ (/ nil nil)]))
  (is-tc-err #(let [a (ann-form 'a t/Any)
                    _ (/ nil nil)
                    _ (assert (and (symbol? a) (not (symbol? a))))]))
  ;; propagating objects
  (is-tc-e #(let [a (ann-form 1 t/Any)]
              (let [b a]
                (assert (number? b)))
              (ann-form a Number)))
  (is-tc-e #(let [a (ann-form 1 t/Any)]
              (let [b a]
                (assert (number? a)))
              (ann-form a Number)))
  (is-tc-e #(let [a (ann-form 1 t/Any)
                  _ (let [b a]
                      (assert (number? b)))]
              (ann-form a Number)))
  (is-tc-e #(let [a (ann-form 1 t/Any)
                  _ (let [b a]
                      (assert (number? a)))]
              (ann-form a Number)))
  (is-tc-err #(let [a (ann-form 1 t/Any)]
                (let [b a]
                  (assert (not (number? b))))
                (ann-form a Number)))
  (is-tc-err #(let [a (ann-form 1 t/Any)
                    _ (let [b a]
                        (assert (not (number? b))))]
                (ann-form a Number)))
  ;; propagating complicated objects
  (is-tc-e #(let [m {:a (ann-form 1 t/Any)}]
              (let [b (:a m)]
                (assert (number? b)))
              (ann-form (:a m) Number)))
  (is-tc-e #(let [m {:a (ann-form 1 t/Any)}
                  _ (let [b (:a m)]
                      (assert (number? b)))]
              (ann-form (:a m) Number)))
  (is-tc-err #(let [m {:a (ann-form 1 t/Any)}]
                (let [b (:a m)]
                  (assert (not (number? b))))
                (ann-form (:a m) Number)))
  (is-tc-err #(let [m {:a (ann-form 1 t/Any)}
                    _ (let [b (:a m)]
                        (assert (not (number? b))))]
                (ann-form (:a m) Number)))
  ;; erased/uniquified shadowed bindings
  (is-tc-err #(let [a (ann-form 1 t/Any)
                    _ (let [a (ann-form 1 Number)]
                        a)]
                (ann-form a Number)))
  (is-tc-e #(let [; test if aliasing gets confused
                  m {:a (ann-form 1 t/Any)}
                  a (:a m)
                  m {:a (ann-form 1 t/Any)}
                  _ (assert (number? a))]
              (ann-form a Number)))
  (is-tc-err #(let [m {:a (ann-form 1 t/Any)}
                    a (:a m)
                    m {:a (ann-form 1 t/Any)}
                    _ (assert (number? a))]
                (ann-form (:a m) Number)))
  ;; uniquify let+do (gilardi scenario)
  (is-tc-err (do (let [m (ann-form 1 t/Any)]
                   (assert (number? m))
                   m)
                 (let [m (ann-form 1 t/Any)]
                   (ann-form m Number))))
  ;; uniquify let+do (non-gilardi scenario)
  (is-tc-err #(do (let [m (ann-form 1 t/Any)]
                    (assert (number? m))
                    m)
                  (let [m (ann-form 1 t/Any)]
                    (ann-form m Number)))))

(deftest common-destructuring-test
  ;; Note: different combinations of & and fixed vector args
  ;; generate very different code
  (is-tc-e (let [[a] [1]]
             (ann-form a Number)))
  (is-tc-e (let [[a b] [1 2]]
             (ann-form a Number)
             (ann-form b Number)))
  (is-tc-e (let [[& a] [1]]
             (ann-form a (t/Seq Number))))
  (is-tc-e (let [[a & b] [1 2]]
             (ann-form a Number)
             (ann-form b (t/Seq Number))))
  (is-tc-e (let [[a b & c] [1 2 3]]
             (ann-form a Number)
             (ann-form b Number)
             (ann-form c (t/Seq Number))))
  (is-tc-e (let [[a b c d e & r :as all] [1 2 3 4 5 6 7]]
             (ann-form b Number)
             (ann-form c Number)
             (ann-form d Number)
             (ann-form e Number)
             (ann-form r (t/Seqable Number))
             (ann-form all (t/Seqable Number))))
  (is-tc-e (seq [1 2 3])
           (t/HSeq [t/Num t/Num t/Num]))
  (is-tc-e
    '(1 2 3)
    (t/HSeq [t/Num t/Num t/Num]))
  (is-tc-e
    '(1 2 3)
    (t/HList [t/Num t/Num t/Num]))
  (is-tc-e
    (seq '(1 2 3))
    (t/HSeq [t/Num t/Num t/Num]))
  (is-tc-e
    (let [[a b c & d :as e] '(1 2 3 4 5 6 7)]
      (ann-form a (t/Val 1))
      (tc-ignore (assert (= 1 a) (pr-str a)))
      (ann-form b (t/Val 2))
      (tc-ignore (assert (= 2 b) (pr-str b)))
      (ann-form c (t/Val 3))
      (tc-ignore (assert (= 3 c) (pr-str c)))
      (ann-form d (t/HSeq [(t/Val 4) (t/Val 5) (t/Val 6) (t/Val 7)]))
      (tc-ignore (assert (seq? d) (pr-str d))
                 (assert (= [4 5 6 7] d) (pr-str d)))
      (ann-form e (t/HSeq [(t/Val 1) (t/Val 2) (t/Val 3)
                           (t/Val 4) (t/Val 5) (t/Val 6) (t/Val 7)]))
      (tc-ignore (assert (seq? e) (pr-str e))
                 (assert (= [1 2 3 4 5 6 7] e) (pr-str e)))))

  (is (t/check-ns 'typed-test.clj.ext.clojure.core.succeed.destructure))
  ;;TODO improve inference
  #_
  (is-tc-e (let [[a b] nil] [a b])
           '[nil nil])
  #_ ;;FIXME
  (is-tc-e (let [;; erase object
                 [a b] (t/ann-form nil nil)
                 a (or a 42)]
             a)
           (t/Val 42)))

(deftest let-tag-test
  (is-tc-e (let [a "a"]
             (.startsWith a "b")))
  (is-tc-e (let [a (let [foo 1] "a")]
             (.startsWith a "b")))
  ;; ensure inferred :tag is not propagated to final expansion.
  ;; this would otherwise fail to expand, complaining about primitive
  ;; type hints on locals.
  (is-tc-e (let [foo 1])))

(deftest defmulti-expansion-test
  (is-tc-e (do
             (ann some-var ':multifn)
             (let [v (def some-var)]
               (when-not (and (.hasRoot v)
                              (instance? clojure.lang.MultiFn @v))
                 (def some-var :multifn)))))
  (is-tc-e (let [v (def some-var)]
             (when (and (.hasRoot v)
                        (instance? clojure.lang.MultiFn @v)))))
  (is-tc-e (let [v (def some-var)]
             (if (let [and__5531__auto__ (.hasRoot v)]
                   (if and__5531__auto__
                     (instance? clojure.lang.MultiFn @v)
                     and__5531__auto__))
               nil)))
  (is-tc-e (let [v (def some-var)]
             (if (let [and__5531__auto__ (.hasRoot v)]
                   (if and__5531__auto__
                     (instance? clojure.lang.MultiFn @v)
                     and__5531__auto__))
               nil)))
  (is-tc-e (let [v (def some-var)]
             (if
               ;; essential to erase v from the return type
               ;; of this expression
               (let [v (.hasRoot v)]
                 v)
               nil))))

(deftest let-to-let*-test
  (testing "no destructuring"
    (let [ast (tc-ast (let [a 1 b 2] a))]
      (is (= :let (:op ast)))
      (is (= [(r/-val 1) (r/-val 2)]
             (mapv (comp :t u/expr-type) (:bindings ast))))
      (is (= :local (-> ast :body :ret :op)))
      (is (= (r/-val 1) (-> ast :body :ret u/expr-type :t)))))
  (testing "destructured"
    (let [ast (volatile! nil)
          out (with-out-str (vreset! ast (tc-ast (let [{:keys [a]} {:a 1}] a))))
          ast @ast]
      (is (empty? out) "No rechecking of let")
      (is (= :let (:op ast)))
      (is (= [(c/-complete-hmap {(r/-val :a) (r/-val 1)} (clj-opts))
              (c/-complete-hmap {(r/-val :a) (r/-val 1)} (clj-opts))
              (r/-val 1)]
             (mapv (comp :t u/expr-type) (:bindings ast))))
      (is (= :local (-> ast :body :ret :op)))
      (is (= (r/-val 1) (-> ast :body :ret u/expr-type :t)))))
  (testing "destructured with non-destructuring type error"
    (let [ast (volatile! nil)
          out (with-out-str (vreset! ast (tc-ast (let [{:keys [a]} {:a 1}] (t/ann-form a nil)))))
          ast @ast]
      (is (empty? out) "No rechecking of let")
      (is (= :let (:op ast)))
      (is (= [(c/-complete-hmap {(r/-val :a) (r/-val 1)} (clj-opts))
              (c/-complete-hmap {(r/-val :a) (r/-val 1)} (clj-opts))
              (r/-val 1)]
             (mapv (comp :t u/expr-type) (:bindings ast))))
      (is (= :local (-> ast :body :ret :op)))
      (is (= r/-error (-> ast :body :ret u/expr-type :t))))))
