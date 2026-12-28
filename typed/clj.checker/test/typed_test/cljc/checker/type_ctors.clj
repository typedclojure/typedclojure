(ns ^:typed.clojure typed-test.cljc.checker.type-ctors
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure :as t]
            [typed.clj.checker.test-utils :refer :all]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.subtype :as sub]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.free-ops :as free-ops]))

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

(deftest restrict-poly-bounds-test
  (testing "restrict uses the bounds of a Poly's fresh names when it infers against the body"
    (let [opts (clj-opts)
          t1 (prs/parse-type `t/Num opts)
          t2 (prs/parse-type `(t/All [[x# :< t/Num]] (t/U x# t/Str)) opts)
          res (c/restrict t1 t2 opts)]
      (is (both-subtype? res t1)))))

(deftest instantiate-many-scopes-test
  (let [o (clj-opts)
        p (prs/parse-clj `(t/All [[x# :< t/Num] [y# :< (t/U x# t/Str)]] [x# y# :-> t/Any]))
        q (prs/parse-clj `(t/All [[x# :< t/Num] b# :..] [x# :.. b# :-> x#]))
        names '[a b]]
    (testing "bounds of a Poly are instantiated together, the same as one at a time"
      (is (= (c/Poly-bbnds* names p o)
             (mapv #(c/instantiate-many names % o) (:bbnds p))))
      (is (= (c/instantiate-many-scopes names (:bbnds p) o)
             (mapv #(c/instantiate-many names % o) (:bbnds p)))))
    (testing "bounds of a PolyDots are instantiated together, the same as one at a time"
      (is (= (c/PolyDots-bbnds* names q o)
             (mapv #(c/instantiate-many names % o) (:bbnds q)))))
    (testing "no names: the scopes are returned unchanged"
      (is (= (:bbnds p) (c/instantiate-many-scopes [] (:bbnds p) o))))))

(deftest open-single-traversal-test
  (let [o (clj-opts)
        p (prs/parse-clj `(t/All [[x# :< Number] [y# :< (t/U x# String)]] [x# y# ~'-> t/Any]))
        q (prs/parse-clj `(t/All [[x# :< (t/U String Integer)] b# :..] [x# :.. b# ~'-> x#]))]
    (testing "Poly-open* gives the same body and bounds as instantiating them separately"
      (let [{:keys [names bbnds body opts]} (c/Poly-open* p o)]
        (is (= bbnds (c/Poly-bbnds* names p o)))
        (is (= body (c/instantiate-many names (:scope p) (free-ops/with-bounded-frees o names bbnds))))))
    (testing "PolyDots-open* gives the same body and bounds as instantiating them separately"
      (let [{:keys [names bbnds body]} (c/PolyDots-open* q o)]
        (is (= bbnds (c/PolyDots-bbnds* names q o)))
        (is (= body (c/instantiate-many names (:scope q) (free-ops/with-bounded-frees o names bbnds))))))))

(deftest open-trace-test
  (let [p (prs/parse-clj `(t/All [[x# :< Number] [y# :< (t/U x# String)]] [x# y# ~'-> t/Any]))
        q (prs/parse-clj `(t/All [[x# :< (t/U String Integer)] b# :..] [x# :.. b# ~'-> x#]))
        ;; a thunk: each call returns fresh opts with a callback that records into a fresh atom
        o (fn []
            (let [events (atom [])]
              {:opts (add-trace-fn (clj-opts) #(swap! events conj %))
               :events events}))
        open-events (fn [events kind] (filter #(= kind (:event %)) @events))]
    (testing "Poly-open* reports a poly-open event with the fresh names, bounds and body"
      (let [{o :opts events :events} (o)
            {:keys [names bbnds body]} (c/Poly-open* p o)
            [e :as evs] (open-events events ::c/Poly-open*)]
        (is (= 1 (count evs)))
        (is (= names (:names e)))
        (is (= bbnds (:bbnds e)))
        (is (= body (:body e)))))
    (testing "PolyDots-open* reports a polydots-open event"
      (let [{o :opts events :events} (o)]
        (c/PolyDots-open* q o)
        (is (= 1 (count (open-events events ::c/PolyDots-open*))))))
    (testing "the one-traversal helper reports its own event"
      (let [{o :opts events :events} (o)]
        (c/Poly-open* p o)
        (is (= 1 (count (open-events events ::c/instantiate-many-open))))))
    (testing "without a callback, nothing is reported"
      (let [{events :events} (o)]
        (c/Poly-open* p (clj-opts))
        (c/PolyDots-open* q (clj-opts))
        (is (empty? @events))))))

(deftest add-trace-fn-test
  (let [calls (atom [])
        o1 (add-trace-fn (clj-opts) #(swap! calls conj [:a %]))
        o2 (add-trace-fn o1 #(swap! calls conj [:b %]))]
    (testing "a new trace-fn is registered when there is none"
      (reset! calls [])
      (let [o (add-trace-fn (clj-opts) #(swap! calls conj [:only %]))]
        ((:typed.cljc.checker.utils/trace-fn o) {:event :x})
        (is (= [[:only {:event :x}]] @calls))))
    (testing "an existing trace-fn is kept and called first"
      (reset! calls [])
      ((:typed.cljc.checker.utils/trace-fn o2) {:event :y})
      (is (= [[:a {:event :y}] [:b {:event :y}]] @calls)))))
