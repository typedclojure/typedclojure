(ns ^:typed.clojure clojure.core.typed.test.symbolic-closures
  (:require
    [typed.clojure :as t]
    [typed.clj.checker.test-utils :refer [is-tc-e is-tc-err tc-e is-tc-err-messages]]
    [typed.clj.checker.parse-unparse :refer [parse-clj]]
    [clojure.core.typed.util-vars :as vs]
    [typed.cljc.checker.type-rep :as r]
    [clojure.test :refer [deftest is]]))

(deftest symbolic-closure-test
  ;; thunks always checked
  (is-tc-err #(identity))
  (is-tc-err (t/fn [] (identity)))
  (is-tc-err (fn [] (identity)))
  (is-tc-err (clojure.core.typed/fn [] (identity)))
  (is-tc-err (typed.clojure/fn [] (identity)))
  (is-tc-err (core/fn [] (identity)))
  (is-tc-err (fn* [] (identity)))
  (is-tc-err (let [f #(identity)]))
  (is-tc-err (let [f #(identity % %)]))
  (is-tc-e (let [f #(do %)]
             (f 1))
           t/Int)
  (is-tc-e (let [f (fn* [x] x)]
             (f 1))
           t/Int)
  (is-tc-e (let [f (t/fn [x] x)]
             (f 1))
           t/Int)
  (is-tc-e (let [f (core/fn [x] x)]
             (f 1)))
  (is-tc-e (let [f (t/fn [x] x)]
             (f 1)))
  (is-tc-e (let [f (t/fn [x] x)]
             (f 1))
           t/Int)
  (is-tc-err (let [f (fn* [x] x)]
               (f 1))
             t/Bool)
  (is-tc-err (let [f (t/fn [x] x)]
               (f 1))
             t/Bool)
  (is-tc-err (let [f (t/fn [x] x)]
               (f 1))
             t/Bool)
  (is-tc-e (let [f (t/ann-form
                     #(% 1)
                     [[t/Int :-> t/Bool] :-> t/Bool])]
             (f #(boolean (inc %))))
           t/Bool)
  (is-tc-err (let [f (t/ann-form
                       #(% 1)
                       [[t/Int :-> t/Bool] :-> t/Bool])]
               (f #(boolean (inc %))))
             t/Int)
  (is-tc-e (let [comp (fn* [f g] (fn* [x] (f (g x))))
                 f (fn* [x] x)
                 g (fn* [y] y)]
             ((comp f g) 1))
           t/Int)
  (is-tc-err (let [comp (fn* [f g] (fn* [x] (f (g x))))
                   f (fn* [x] x)
                   g (fn* [y] y)]
               ((comp f g) 1))
             t/Bool))

(deftest poly-infer
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
               (def app #(%1 %2))
               (app #(inc %) 1))
           t/Int)
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
               (def app #(%1 %2))
               (let [res (app #(do %) 1)]
                 (t/ann-form res (t/Val 1))
                 nil)))
  (is-tc-err (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
                 (def app #(%1 %2))
                 (let [res (app #(do %) 1)]
                   (t/ann-form res (t/Val 2))
                   nil)))
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
               (def app #(%1 %2))
               (app #(do (t/ann-form % (t/Val 1)))
                    1)))
  (is-tc-err (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
                 (def app #(%1 %2))
                 (app #(do (t/ann-form % (t/Val 2)))
                      1)))
  (let [res (is-tc-err (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
                           (def app #(%1 %2))
                           (fn [] (app #(#'inc %1 %2) 1))))]
    (is (= :typed.clojure/app-type-error (-> res :type-errors first :type-error)))
    (is (= '(var inc) (-> res :type-errors first :form first))))
  (let [res (is-tc-err (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
                           (def app #(%1 %2))
                           (fn [] (app #(#'inc %1 %2) 1)))
                       [:-> t/Int])]
    (is (= :typed.clojure/app-type-error (-> res :type-errors first :type-error)))
    (is (= '(var inc) (-> res :type-errors first :form first))))
  (is-tc-err (do (t/ann app (t/All [x y] [[x :-> y] x :-> y]))
                 (def app #(%1 %2))
                 (app #(inc %) 1))
             t/Bool)
  (is-tc-e (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
               (def curry cc/partial)
               (curry #(+ %1 %2) 1)))
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 (curry #(+ (t/ann-form %1 t/Nothing) %2) 1)))
  (is-tc-e (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
               (def curry cc/partial)
               (curry #(+ %1 (t/ann-form %2 t/Nothing)) 1)))
  (is-tc-e (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
               (def curry cc/partial)
               (curry #(+ %1 %2) 1))
           [t/Int :-> t/Int])
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 (curry #(+ (t/ann-form %1 t/Nothing) %2) 1))
             [t/Int :-> t/Int])
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 (curry #(+ %1 (t/ann-form %2 t/Nothing)) 1))
             [t/Int :-> t/Int])
  (is-tc-e (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
               (def curry cc/partial)
               (let [f (curry #(+ %1 %2) 1)]
                 (t/ann-form f [t/Int :-> t/Int])
                 nil)))
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 (let [f (curry #(+ %1 %2) 1)]
                   (t/ann-form f [t/Num :-> t/Int])
                   nil)))
  (is-tc-e (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
               (def curry cc/partial)
               (let [f (curry #(+ %1 %2) 1)]
                 (t/ann-form f [t/Int :-> t/Num])
                 nil)))
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 (curry #(+ %1 %2) 1))
             [t/Bool :-> t/Int])
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 (curry #(+ %1 %2) 1))
             [t/Int :-> t/Bool])
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 (curry #(+ %1 %2) 1))
             [t/Int t/Int :-> t/Int])
  (is-tc-e (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
               (def curry cc/partial)
               ((curry #(+ %1 %2) 1) 2))
           t/Int)
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 ((curry #(+ %1 %2) 1) true))
             t/Int)
  (is-tc-err (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
                 (def curry cc/partial)
                 ((curry #(+ %1 %2) 1) 2))
             t/Bool)
  (is-tc-e (do (t/ann ^:no-check curry (t/All [x y z] [[x y -> z] x -> [y -> z]]))
               (def curry cc/partial)
               (let [f (curry #(+ %1 %2) 1)]
                 (f 2)))
           t/Int))

;; when symbolic closure can be called iteratively based on its type,
;; type variables should be fixed early to avoid more complicated logic
;; for now (e.g., rechecking the symbolic closure or other arguments).
(deftest poly-iter-infer
  (is-tc-e (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
               (def app #(%1 %2))
               (let [res (app #(do %) 1)]
                 (t/ann-form res (t/Val 1))
                 nil)))
  (is-tc-e (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
               (def app #(%1 %2))
               (app #(do % true) 1)))
  (is-tc-e (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
               (def app #(%1 %2))
               (app #(do % true) 1))
           (t/U true '1))
  (is-tc-err (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
                 (def app #(%1 %2))
                 (app #(do % true) 1))
             true)
  (is-tc-err (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
                 (def app #(%1 %2))
                 (app #(do % true) 1))
             '1)
  (is-tc-e (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
               (def app #(%1 %2))
               (app #(inc %) 1)))
  (is-tc-e (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
               (def app #(%1 %2))
               (let [res (app #(inc %) 1)]
                 (t/ann-form res Long)
                 nil)))
  (is-tc-err (do (t/ann app (t/All [x] [[x :-> x] x :-> x]))
                 (def app #(%1 %2))
                 (let [res (app #(inc %) 1)]
                   (t/ann-form res (t/Val 2))
                   nil))))

;; expected return type of symbolic closure can be partially erased
(deftest poly-structured-return
  (is-tc-err (do (t/ann app (t/All [x y] [[x :-> (t/Vec y)] x :-> (t/Vec y)]))
                 (def app #(%1 %2))
                 (app #(do %) 1)))
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> (t/Vec y)] x :-> (t/Vec y)]))
               (def app #(%1 %2))
               (app #(do [%]) 1)))
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> [x :-> y]] x :-> y]))
               (def app #((%1 %2) %2))
               (app #(do % (fn [x] true)) 1)))
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> [x :-> y]] x :-> y]))
               (def app #((%1 %2) %2))
               (app #(do % (fn* [x] (t/ann-form x (t/Val 1)) true))
                    1)))
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> [x :-> y]] x :-> y]))
               (def app #((%1 %2) %2))
               (app #(do % (cc/fn [x] (t/ann-form x (t/Val 1)) true))
                    1)))
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> [x :-> y]] x :-> y]))
               (def app #((%1 %2) %2))
               (app #(do % (fn [x] (t/ann-form x (t/Val 1)) true))
                    1)))
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> [x :-> y]] x :-> y]))
               (def app #((%1 %2) %2))
               (app #(do % (fn [x] (t/ann-form x (t/Val 1)) true)) 1))
           true)
  (is-tc-err (do (t/ann app (t/All [x y] [[x :-> [x :-> y]] x :-> y]))
                 (def app #((%1 %2) %2))
                 (app #(do % (fn [x] (t/ann-form x (t/Val 1)) true)) 1))
             (t/Val 1)))

(deftest poly-rest-infer
  (is-tc-e (do (t/ann app (t/All [x y] [[x :-> y] x nil :* :-> y]))
               (def app #(%1 (do %& %2)))
               (app #(inc %) 1 nil nil))
           t/Int)
  (is-tc-err (do (t/ann app (t/All [x y] [[x :-> y] x nil :* :-> y]))
                 (def app #(%1 (do %& %2)))
                 (app #(inc %) 1 1 nil))
             t/Int)
  (is-tc-err (do (t/ann app (t/All [x y] [[x :-> y] x nil :* :-> y]))
                 (def app #(%1 (do %& %2)))
                 (app #(inc %) 1 nil nil))
             t/Bool))

(deftest poly-dots-infer
  (is-tc-e (do (t/ann ^:no-check app (t/All [x z y :..] [[x y :.. y :-> z] x y :.. y :-> z]))
               (def app #(apply %1 %2 %&))
               (app #(inc %) 1))
           t/Int)
  (is-tc-e (do (t/ann ^:no-check app (t/All [x z y :..] [[x y :.. y :-> z] x y :.. y :-> z]))
               (def app #(apply %1 %2 %&))
               (let [res (app #(do %) 1)]
                 (t/ann-form res (t/Val 1))
                 nil)))
  (is-tc-e (do (t/ann ^:no-check app (t/All [x z y :..] [[x y :.. y :-> z] x y :.. y :-> z]))
               (def app #(apply %1 %2 %&))
               (let [res (app #(do [% %2]) 1 2)]
                 ;(t/ann-form res '[(t/Val 1) (t/Val 2)])
                 nil)))
  (is-tc-err (do (t/ann ^:no-check app (t/All [x z y :..] [[x y :.. y :-> z] x y :.. y :-> z]))
                 (def app #(apply %1 %2 %&))
                 (app #(inc %) 1))
             t/Bool)
  (is-tc-e (let [f (fn* [x] x)]
             (map f [1]))
           (t/Seqable t/Int))
  (is-tc-e (map #(inc %) [1 2]))
  (is-tc-e (map #(inc (t/ann-form % t/Int)) [1 2]))
  (is-tc-err (map #(inc (t/ann-form % t/Bool)) [1 2]))
  (is-tc-e (map #(+ % %2) [1 2] [3 4]))
  (is-tc-e (map #(do (t/ann-form % t/Int) (t/ann-form %2 t/Bool)) [1 2] [true false])
           (t/Seq t/Bool))
  (is-tc-err (map #(do (t/ann-form % t/Int) (t/ann-form %2 t/Bool)) [1 2] [true false])
             (t/Seq t/Int))
  (is-tc-err (map #(do (t/ann-form % t/Bool) (t/ann-form %2 t/Bool)) [1 2] [true false])
             (t/Seq t/Bool))
  (is-tc-err (map #(do (t/ann-form % t/Int) (t/ann-form %2 t/Int)) [1 2] [true false])
             (t/Seq t/Bool))
  (is-tc-err #(map (fn [_]) [1 2] [true false]))
  (is-tc-err #(map (fn [_ _ _]) [1 2] [true false]))
  (is-tc-e (map (fn [_ _ _]) [1 2] [true false] [:a :b])))

(deftest transducer-symb
  (is-tc-e (map #(do %)))
  (is-tc-e (map identity))
  (is-tc-e (map identity)
           (t/Transducer t/Int t/Int))
  (is-tc-err (map identity)
             (t/Transducer t/Int t/Bool))
  (is-tc-e (map identity)
           (t/Transducer t/Int (t/U t/Bool t/Int)))
  (is-tc-e (map #(t/ann-form % t/Int)))
  (is-tc-e (map #(t/ann-form % t/Nothing)))
  (is-tc-e (map #(inc %)))
  (is-tc-e (map #(inc %)) (t/Transducer t/Int t/Int))
  (is-tc-e (map #(inc (t/ann-form % t/Int))) (t/Transducer t/Int t/Int))
  (is-tc-err (map #(inc (t/ann-form % t/Bool))) (t/Transducer t/Int t/Int))
  (is-tc-err (map #(inc %)) (t/Transducer t/Bool t/Int))
  (is-tc-err (map #(inc %)) (t/Transducer t/Int t/Bool))
  (is-tc-err (map (t/fn [% :- t/Int] %)) (t/Transducer t/Int t/Bool))
  (is-tc-err (map #(t/ann-form % t/Nothing)) (t/Transducer t/Int t/Bool))
  (is-tc-e (let [res (map #(do %))]
             (t/ann-form res (t/Transducer t/Nothing t/Any))))
  (is-tc-e (let [res (map (fn [% :- t/Any] %))]
             (t/ann-form res (t/Transducer t/Nothing t/Any))))
  (is-tc-e (let [res (map (fn [% :- t/Any] %))]
             (t/ann-form res (t/Transducer t/Any t/Any))))
  (is-tc-e (let [res (map #(do %))]
             (t/ann-form res (t/Transducer t/Any t/Any))))
  (is (= '{:type-errors
           [{:type-error :typed.clojure/type-mismatch-error,
             :env
             {:line "REMOVED_LINE", :column 14, :file "symbolic_closures.clj"},
             :form res,
             :data
             {:expected-type (t/Transducer t/Any t/Nothing),
              :actual-type (t/Transducer t/Nothing t/Nothing)},
             :message
             "Type mismatch:\n\nExpected: \t(t/Transducer t/Any t/Nothing)\n\nActual: \t(t/Transducer t/Nothing t/Nothing)"}]}
         (is-tc-err-messages
           (let [res (map #(do %))]
             (t/ann-form res (t/Transducer t/Any t/Nothing))))))
  (is-tc-e (map #(do %)) (t/Transducer t/Int t/Int))
  (is-tc-e (let [map (t/ann-form map (t/All [c a b :..] [[a :-> c] :-> (t/Transducer a c)]))
                 res (map #(do %))]
             (t/ann-form res (t/Transducer t/Int t/Int))))
  (is-tc-e (let [res (map #(do %))]
             (t/ann-form res (t/Transducer t/Int t/Int))))
  (is-tc-err (let [res (map #(do %))]
               (t/ann-form res [t/Any :-> t/Any])))
  (is-tc-e (let [res (map #(do %))]
             (t/ann-form res [t/Nothing :-> t/Any])))
  ;;FIXME better error message, should use Transducer type, not its expansion
  (is-tc-err (let [res (map (fn [% :- t/Int] (do %)))]
               (t/ann-form res [t/Any :-> t/Any])))
  (is-tc-e (let [res (map (fn [% :- t/Int] (do %)))]
             (t/ann-form res [t/Nothing :-> t/Any])))
  (is-tc-e (into [] (map #(do %)) [1]))
  (is-tc-e (into [] (map identity) [1]))
  (is-tc-e (into [] (map identity) [1]) (t/Vec t/Int))
  (is-tc-err (into [] (map identity) [1]) (t/Vec t/Bool))
  (is-tc-e (into [] (map #(t/ann-form % t/Int)) [1]))
  (is-tc-err (into [] (map #(t/ann-form % t/Int)) [true]))
  (is-tc-err (into [] (map #(t/ann-form % t/Bool)) [1]))
  (is-tc-e (into [] (map (fn [% :- (t/Val 1)] %)) [1])
           (t/Vec (t/Val 1)))
  (is-tc-err (into [] (map (fn [% :- (t/Val 1)] %)) [1])
             (t/Vec (t/Val 2)))
  (is-tc-err (into [] (map (fn [% :- (t/Val 1)] %)) [2])
             (t/Vec (t/Val 1)))
  (is-tc-err (into [] (map (fn [% :- (t/Val 1)] %)) [1])
             (t/Vec t/Nothing))
  (is-tc-e (into (t/ann-form [] (t/Vec (t/Val 1)))
                 (map #(do %)) [1]))
  (is-tc-e (into (t/ann-form [] (t/Vec (t/Val 1)))
                 (map identity) [1]))
  (is-tc-e (let [map (t/ann-form map (t/All [c a b :..] [[a :-> c] :-> (t/Transducer a c)]))
                 into (t/ann-form into (t/All [x y :named [a]] [(t/Vec x) (t/Transducer y x) (t/Seqable y) :-> (t/Vec x)]))
                 res (into [1] (map #(do %)) [1])]
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  (is-tc-e (let [res (into (t/ann-form [] (t/Vec (t/Val 1)))
                           (map #(do %)) [1])]
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  (is-tc-e (let [res (into [] (t/ann-form (map #(do %)) (t/Transducer (t/Val 1) (t/Val 1))) [1])]
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  (is-tc-err (let [res (into [] (t/ann-form (map #(do %)) (t/Transducer (t/Val 2) (t/Val 2))) [1])]
               (t/ann-form res (t/Vec (t/Val 1)))
               nil))
  (is-tc-e (into (t/ann-form [] (t/Vec (t/Val 1)))
                 (map #(do %)) [1])
           (t/Vec (t/Val 1)))
  (is-tc-e (into (t/ann-form [] (t/Vec (t/Val 1)))
                 (map #(do %)) []))
  (is-tc-e (into (t/ann-form [] (t/Vec (t/Val 1)))
                 (map #(do %)) [])
           (t/Vec (t/Val 1)))
  (is-tc-err (into (t/ann-form [] (t/Vec (t/Val 2)))
                   (map #(do %)) [1])
             (t/Vec (t/Val 1)))
  (is-tc-err (into (t/ann-form [] (t/Vec (t/Val 2)))
                   (map #(do %)) [2])
             (t/Vec (t/Val 1)))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[t/Any :-> c] :-> [:-> c]])]
             (let [res (t/ann-form (map (fn* [_] true))
                                   [:-> t/Infer])]
               (t/ann-form res [:-> true]))))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[t/Any :-> c] :-> [c :-> c]])]
             (let [res (t/ann-form (map (fn* [_] true))
                                   [true :-> t/Infer])]
               (t/ann-form res [true :-> true]))))
  #_;;TODO perhaps if any wild's exist in return type, we should return a symbolic closure?
  ;; (and remember the return type in the symbolic closure)
  (is-tc-e (fn [map :- (t/All [c a b :..] [[t/Any :-> c] :-> [c :-> c]])]
             (let [res (t/ann-form (map (fn* [_] true))
                                   [t/Infer :-> true])]
               (t/ann-form res [true :-> true]))))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[c :-> c] :-> [c :-> c]])]
             (t/ann-form (map (fn* [x] x))
                         [true :-> true])))
  (is-tc-err (fn [map :- (t/All [c a b :..] [[c :-> c] :-> [c :-> c]])]
               (t/ann-form (map (fn* [x] (t/ann-form x false)))
                           [true :-> true])))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[c :-> c] :-> [c :-> c]])]
             (let [res (t/ann-form (map (fn* [x] x))
                                   [true :-> t/Infer])]
               (t/ann-form res [true :-> true]))))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[t/Any :-> c] :-> [c :-> t/Any]])]
             (t/ann-form (map (fn* [_] true)) [true :-> t/Any])))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[t/Any :-> c] :-> [c :-> t/Any]])]
             (t/ann-form (map (fn* [_] true)) [true :-> t/Any])))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[t/Any :-> c] :-> [c :-> t/Any]])]
             (let [res (t/ann-form (map (fn* [_] true))
                                   [t/Infer :-> t/Any])]
               (t/ann-form res [true :-> t/Any])
               (t/ann-form res [false :-> t/Any])
               (t/ann-form res [t/Any :-> t/Any]))))
  (is-tc-e (fn [map :- (t/All [c] [[t/Any :-> c] :-> [[c :-> t/Any] :-> t/Any]])]
             (let [res (t/ann-form (map (fn* [_] true))
                                   [[t/Infer :-> t/Any] :-> t/Any])]
               (t/ann-form res [[true :-> t/Any] :-> t/Any]))))
  (is-tc-e (fn [map :- (t/All [c] [[:-> c] :-> [[c :-> t/Any] :-> t/Any]])]
             (t/ann-form (map (fn* [] true))
                         [[true :-> t/Any] :-> t/Any])))
  (is-tc-e (fn [map :- (t/All [c a b :..] [[a :-> c] :-> [[c :-> t/Any] :-> [a :-> t/Any]]])]
             (let [res (t/ann-form (map #(do %))
                                   [[t/Infer :-> t/Any] :-> [(t/Val 1) :-> t/Any]])]
               (t/ann-form res [[(t/Val 1) :-> t/Any] :-> [(t/Val 1) :-> t/Any]]))))
  (is-tc-e (let [res (t/ann-form (map #(do %))
                                 (t/Transducer (t/Val 1) t/Infer))]
             (t/ann-form res (t/Transducer (t/Val 1) (t/Val 1)))))
  (is-tc-err (into [] (map #(do %)) [2])
             (t/Vec (t/Val 1)))
  (is-tc-err (into [] (map #(do %)) [1])
             (t/Vec t/Nothing))
  (is-tc-err (fn [into :- (t/All [x y :named [a]] [(t/Vec x) (t/Transducer y x) (t/Seqable y) :-> (t/Vec x)])
                  map :- (t/All [c a b :..] [[a :-> c] :-> (t/Transducer a c)])]
               (let [res (into [] (map #(do %)) [2])]
                 (t/ann-form res (t/Vec (t/Val 1))))))
  (is-tc-err (let [res (into [] (map #(do %)) [2])]
               (t/ann-form res (t/Vec t/Nothing))))
  (is-tc-err (into (t/ann-form [] (t/Vec t/Nothing))
                   (t/ann-form (map #(do %)) (t/Transducer (t/Val 2) (t/Val 2)))
                   (t/ann-form [2] (t/Vec (t/Val 2))))
             (t/Vec (t/Val 1)))
  (is-tc-err (into (t/ann-form [] (t/Vec (t/Val 1)))
                   (t/ann-form (map #(do %)) (t/Transducer (t/Val 2) (t/Val 2)))
                   (t/ann-form [2] (t/Vec (t/Val 2))))
             (t/Vec (t/Val 1)))
  (is-tc-err (fn [x :- (t/Vec (t/Val 1))
                  xf :- (t/Transducer (t/Val 2) (t/Val 2))
                  y :- (t/Vec (t/Val 2))]
               :- (t/Vec (t/Val 1))
               (into x xf y)))
  (is-tc-e (fn [x :- (t/Vec (t/Val 1))
                xf :- (t/Transducer (t/Val 2) (t/Val 1))
                y :- (t/Vec (t/Val 2))]
             :- (t/Vec (t/Val 1))
             (into x xf y)))
  (is-tc-e (do (t/ann pour (t/All [x y] [(t/Vec x) [y :-> x] (t/Seqable y) :-> (t/Vec x)]))
               (def pour #(into %1 (map %2) %3))
               (pour [] #(do %) [1])))
  (is-tc-e (do (t/ann pour (t/All [x y] [(t/Vec x) [y :-> x] (t/Seqable y) :-> (t/Vec x)]))
               (def pour #(into %1 (map %2) %3))
               (let [res (pour [] #(do %) [1])]
                 (t/ann-form res (t/Vec (t/Val 1)))
                 nil)))
  (is-tc-e (do (t/ann pour (t/All [x y] [(t/Vec x) [y :-> x] (t/Seqable y) :-> (t/Vec x)]))
               (def pour #(into %1 (map %2) %3))
               (pour [] #(do %) [1]))
           (t/Vec (t/Val 1)))
  (is-tc-err (do (t/ann pour (t/All [x y] [(t/Vec x) [y :-> x] (t/Seqable y) :-> (t/Vec x)]))
                 (def pour #(into %1 (map %2) %3))
                 (pour [] #(do %) [1]))
             (t/Vec (t/Val 2)))
  (is-tc-e (into [] (map #(do %)) [1])
           (t/Vec (t/Val 1)))
  (is-tc-e (let [map (t/ann-form map (t/All [c a b :..] [[a :-> c] :-> (t/Transducer a c)]))
                 into (t/ann-form into (t/All [x y :named [a]] [(t/Vec x) (t/Transducer y x) (t/Seqable y) :-> (t/Vec x)]))]
             (into [] (map #(do %)) [1]))
           (t/Vec (t/Val 1)))
  (is-tc-e (do (t/ann map* (t/All [c a b :..] [[a :-> c] :-> [a :-> c]]))
               (def map* #(do %))
               (t/ann pour (t/All [x y] [(t/Vec x) [y :-> x] (t/Seqable y) :-> (t/Vec x)]))
               (def pour #(into %1 (map %2) %3))
               (pour [] (map* #(do %)) [1]))
           (t/Vec (t/Val 1)))
  (is-tc-e (into [] (map #(do %)) [1])
           (t/Vec t/Any))
  (is-tc-e (let [res (into [] (map (fn [% :- (t/Val 1)] %)) [1])]
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  (is-tc-e (let [into (t/ann-form into (t/All [x y :named [a]] [(t/Vec x) (t/Transducer y x) (t/Seqable y) :-> (t/Vec x)]))
                 xf (t/ann-form (map (fn [% :- (t/Val 1)] %)) (t/Transducer (t/Val 1) (t/Val 1)))
                 res (into [] xf [1])]
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  (is-tc-err (let [f (t/ann-form #(do %) [(t/Val 1) :-> (t/Val 1)])]
               (clojure.core.typed/print-env "f should not be SymbolicClosure!")
               (t/ann-form f [(t/Val 2) :-> (t/Val 2)])
               nil))
  (is-tc-e (let [f #(do %)]
             (t/ann-form f [(t/Val 1) :-> (t/Val 1)])
             (t/ann-form f [(t/Val 2) :-> (t/Val 2)])
             nil))
  (is-tc-err (let [f #(do %)]
               (t/ann-form f [(t/Val 1) :-> (t/Val 2)])
               (t/ann-form f [(t/Val 2) :-> (t/Val 2)])
               nil))
  (is-tc-e (let [xf (map #(do %))]
             (t/ann-form xf (t/Transducer (t/Val 1) (t/Val 1)))
             (t/ann-form xf (t/Transducer (t/Val 2) (t/Val 2)))
             nil))
  (is-tc-err (let [xf (t/ann-form (map #(do %)) (t/Transducer (t/Val 1) (t/Val 1)))]
               (clojure.core.typed/print-env "xf should not be SymbolicClosure!")
               (t/ann-form xf (t/Transducer (t/Val 2) (t/Val 2)))
               nil))
  (is-tc-e (let [into (t/ann-form into (t/All [x y :named [a]] [(t/Vec x) (t/Transducer y x) (t/Seqable y) :-> (t/Vec x)]))
                 xf (t/ann-form (map #(do %)) (t/Transducer (t/Val 1) (t/Val 1)))
                 _ (t/ann-form xf (t/Transducer (t/Val 1) (t/Val 1)))
                 res (into [] xf [1])]
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  (is-tc-e (let [into (t/ann-form into (t/All [x y :named [a]] [(t/Vec x) (t/Transducer y x) (t/Seqable y) :-> (t/Vec x)]))
                 xf (t/ann-form (map #(do %)) (t/Transducer (t/Val 1) (t/Val 1)))
                 res (into [] xf [1])]
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  (is-tc-e (let [into (t/ann-form into (t/All [x y :named [a]] [(t/Vec x) (t/Transducer y x) (t/Seqable y) :-> (t/Vec x)]))
                 res (into [] (map #(do %)) [1])]
             (clojure.core.typed/print-env "foo")
             (t/ann-form res (t/Vec (t/Val 1)))
             nil))
  )

(deftest reduce-test
  (is-tc-e (reduce (fn [a :- t/Int, b :- t/Int] (+ a b)) 0 [1])
           t/Int)
  ;; (All [a c] [[a c :-> (t/U (t/Reduced a) a)] a (t/Seqable c) :-> a])
  (is-tc-e (fn [reduce :- (t/All [a] [[a a :-> a] (t/NonEmptySeqable a) :-> a])]
             ;:- t/Int
             (reduce (fn [a b] (+ a b)) [1])))
  (is-tc-e (reduce (fn [a b] (+ a b)) [1]))
  (is-tc-e (reduce (fn [a b] (+ a b)) [1]) Long)
  (is-tc-e (reduce (fn [a b]
                     (reduce + a b))
                   1 [[1]]))
  (is-tc-err (reduce (fn [a b] (+ a b)) [1]) (t/Val 1))
  (is-tc-e (reduce (fn [a b] (+ a (if b 1 2))) 1 [true]))
  (is-tc-err (reduce (fn [a b] a) (reduced 1) nil) t/Int)
  (is-tc-e (reduce (fn [a b] a) (reduced 1) nil) (t/Reduced t/Int))
  #_;;FIXME just like the previous case except adds Long to the result type
  (is-tc-e (let [res (reduce (fn [a b] a) (reduced 1) nil)]
             (t/ann-form res (t/Reduced t/Int))))
  )

(deftest comp-test
  (is-tc-e (fn [comp :- (t/All [x y z] [[y :-> z] [x :-> y] :-> [x :-> z]])]
             (comp (fn [y] y)
                   (fn [x] x))))
  (is-tc-e (fn [comp :- (t/All [x y z] [[y :-> z] [x :-> y] :-> [x :-> z]])]
             (let [f (comp (fn [y] y)
                           (fn [x] x))]
               (f 1))))
  (is-tc-e (fn [comp :- (t/All [x y z] [[y :-> z] [x :-> y] :-> [x :-> z]])]
             :- (t/Val 1)
             (let [f (comp (fn [y] y)
                           (fn [x] x))]
               (f 1))))
  (is-tc-err (fn [comp :- (t/All [x y z] [[y :-> z] [x :-> y] :-> [x :-> z]])]
               :- (t/Val 0)
               (let [f (comp (fn [y] y)
                             (fn [x] x))]
                 (f 1))))
  (is-tc-e (fn [comp :- (t/All [x y z] [[y :-> z] [x :-> y] :-> [x :-> z]])
                f :- (t/Transducer t/Int t/Bool)
                g :- (t/Transducer t/Bool t/Int)]
             (comp f g)))
  (is-tc-e (fn [comp :- (t/All [x y z] [[y :-> z] [x :-> y] :-> [x :-> z]])
                f :- (t/Transducer t/Any t/Any)
                g :- (t/Transducer t/Any t/Any)]
             (comp f g)))
  (is-tc-e (fn* [comp f g] (comp f g))
           [(t/All [x y z] [[y :-> z] [x :-> y] :-> [x :-> z]])
            (t/Transducer t/Any t/Any)
            (t/Transducer t/Any t/Any)
            :-> t/Infer])
  #_;;FIXME
  (is-tc-e (comp (t/ann-form (map #(do %))
                             (t/Transducer t/Nothing t/Any))
                 (t/ann-form (map #(do %))
                             (t/Transducer t/Nothing t/Any))))
  #_;;FIXME
  (is-tc-e (comp (t/ann-form (map identity)
                             (t/Transducer t/Nothing t/Any))
                 (t/ann-form (map identity)
                             (t/Transducer t/Nothing t/Any))))
  (is-tc-e (comp (fn [a :- t/Any])))
  #_;;FIXME
  ;; WIP demote-check-free with invariant dotted variable
  (is-tc-e (fn [comp :- (t/All [x y :..] [[y :.. y :-> x] :-> [y :.. y :-> x]])]
             ;; comp :- (t/All [x y :..] [[y :.. y :-> x] :-> [y :.. y :-> x]])
             ;; comp :- (t/All [x y :..] [[Nothing :.. :? :-> ?] :-> [y :.. y :-> x]])
             (comp (fn [a]))))
  (is-tc-e [] '[t/Any :*])
  (is-tc-err (fn []) [t/Any :* :-> t/Any])
  (is-tc-e (fn []) (t/U [:-> nil]
                        [t/Any :-> nil]
                        [t/Any t/Any :-> nil]))
  (is-tc-e (let [f (t/ann-form (fn [])
                               (t/U [:-> t/Infer]
                                    [t/Any :-> nil]
                                    [t/Any t/Any :-> nil]))]
             (t/ann-form f
                         (t/U [:-> nil]
                              [t/Any :-> nil]
                              [t/Any t/Any :-> nil]))))
  (is-tc-err (let [f (t/ann-form (fn [])
                                 (t/U [:-> t/Infer]
                                      [t/Any :-> nil]
                                      [t/Any t/Any :-> nil]))]
               (t/ann-form f
                           (t/U [:-> true]
                                [t/Any :-> nil]
                                [t/Any t/Any :-> nil]))))
  (is-tc-err (fn []) (t/U [:-> true]
                          [t/Any :-> true]
                          [t/Any t/Any :-> true]))
  (is-tc-err (fn []) [t/Nothing :* :-> t/Any])
  (is (r/HSequential? (parse-clj `(t/HSequential [t/Nothing] :repeat true))))
  (is-tc-e (fn [& _]) [(t/HSequential [t/Nothing] :repeat true) <* :-> t/Any])
  #_;;FIXME
  (is-tc-e (fn [comp :- (t/All [x y :..] [[y :.. y :-> x] :-> [y :.. y :-> x]])]
             (comp identity)))
  (is-tc-e (fn [comp :- (t/All [x y :..] [[y :.. y :-> x] :-> [y :.. y :-> x]])]
             :- [t/Any :-> t/Any]
             (comp (fn [a]))))
  (is-tc-e (fn [comp :- (t/All [x y :..] [[y :.. y :-> x] :-> [y :.. y :-> x]])]
             :- [t/Any :-> t/Any]
             (comp identity)))
  #_;;FIXME
  (is-tc-e (comp (fn [a])))
  #_;;FIXME
  (is-tc-e (comp identity))
  #_
  (is-tc-e (comp (map identity)))
  #_;;FIXME
  ;; needs better support for dotted types in prepping expected types for deferred args
  (is-tc-e (comp (map #(do %))
                 (map #(do %))))
  #_;;FIXME
  (is-tc-err (comp (map #(do %))
                   (map #(do %)))
             (t/Transducer t/Nothing t/Nothing))
  #_;;FIXME
  (is-tc-err (comp (map identity)
                   (map identity))
             (t/Transducer t/Nothing t/Nothing))
  (is-tc-err (comp (t/ann-form (map #(do %))
                               (t/Transducer t/Any t/Any))
                   (t/ann-form (map #(do %))
                               (t/Transducer t/Any t/Any)))
             (t/Transducer t/Nothing t/Nothing))
  #_;TODO
  (is-tc-e (comp (t/ann-form (map #(do %))
                             (t/Transducer t/Any t/Any))
                 (t/ann-form (map #(do %))
                             (t/Transducer t/Any t/Any)))
           (t/Transducer t/Any t/Any))
  #_;TODO
  (is-tc-e (into [] (comp (t/ann-form (map #(do %))
                                      (t/Transducer t/Any t/Any))
                          (t/ann-form (map #(do %))
                                      (t/Transducer t/Any t/Any)))
                 [1]))
  #_;TODO
  (is-tc-e (into [] (comp (map #(do %))
                          (map #(do %)))
                 [1]))
  #_;TODO
  (is-tc-e (comp (map #(do %))
                 (map #(do %)))
           (t/Transducer '1 '1))
  #_;TODO
  (is-tc-e (comp (fn [y] y)
                 (fn [x y] y))))

(deftest update-test
  (is-tc-err #(update {} :a inc))
  (is-tc-e (update {:a 1} :a inc))
  (is-tc-err (fn [x y]
               (update x y inc)
               nil)
             (t/All [x y] [x y :-> nil])))

(deftest swap!-test
  (is-tc-e (fn [a :- (t/Atom t/Int)]
             (swap! a inc)))
  (is-tc-err (fn [a :- (t/Atom (t/Nilable t/Int))]
               (swap! a inc)))
  (is-tc-err (fn [a :- (t/Atom (t/Nilable t/Int))
                  swap! :- (t/All [x] [(t/Atom x) [x :-> x] :-> x])
                  inc :- [t/Int :-> t/Int]]
               (swap! a inc)))
  (is-tc-err (fn [a :- [(t/Nilable t/Int) :-> (t/Nilable t/Int)]
                  swap! :- (t/All [x] [[x :-> x] [x :-> x] :-> x])
                  inc :- [t/Int :-> t/Int]]
               (swap! a inc)))
  (is-tc-e (fn [a :- [(t/Nilable t/Int) :-> t/Any]
                swap! :- (t/All [x] [[x :-> t/Any] [x :-> x] :-> x])
                inc :- [t/Int :-> t/Int]]
             (swap! a inc)))
  (is-tc-err (fn [a :- (t/Nilable t/Int)
                  swap! :- (t/All [x] [x [x :-> x] :-> x])
                  inc :- [t/Int :-> t/Int]]
               (swap! a inc)))
  (is-tc-err (fn [a :- (t/Atom (t/Nilable t/Int))]
               (swap! a #(inc %))))
  (is-tc-e (fn [a :- (t/Atom t/Int)]
             (swap! a (fn [a] (inc a)))))
  (is-tc-err (fn [a :- (t/Atom t/Int)]
               (swap! a (fn [_] (t/ann-form a t/Bool)
                          1))))
  ;;TODO
  ;; expected: t/Int
  ;; actual: nil
  ;; in: a
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE",
              :column 14,
              :file "symbolic_closures.clj"},
             :form (swap! a (fn [a] (inc a))),
             :data
             {:fn-type (t/All [x b :..] [(t/Atom x) [x b :.. b :-> x] b :.. b :-> x]),
              :args-results [{:type (Atom (t/Nilable t/Int)), :proposition-set {:then tt, :else ff}, :object {:id a__#0}}
                             {:type (t/I [t/Nothing :-> Long] Fn),
                              :proposition-set {:then tt, :else ff}}],
              :expected-result {:type t/Infer}},
             :message
             "Polymorphic function swap! could not be applied to arguments:\nPolymorphic Variables:\n\tx\n\tb :..\n\nDomains:\n\t(t/Atom x) [x b :.. b :-> x] b :.. b\n\nArguments:\n\t(Atom (t/Nilable t/Int)) (t/I [t/Nothing :-> Long] Fn)\n\nRanges:\n\tx\n\n"}]}
         (is-tc-err-messages
           (fn [a :- (t/Atom (t/Nilable t/Int))]
             (swap! a (fn [a] (inc a)))))))
  (is-tc-e
    (fn [a :- (t/Atom t/Int)]
      (swap! a (fn [a b c] (+ a b c)) 2 3)))
  ;;TODO
  ;; expected: t/Int
  ;; actual: nil
  ;; in: a
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE",
              :column 14,
              :file "symbolic_closures.clj"},
             :form (swap! a (fn [a b c] (+ a b c)) 2 3),
             :data
             {:fn-type
              (t/All [x b :..] [(t/Atom x) [x b :.. b :-> x] b :.. b :-> x]),
              :args-results
              [{:type (Atom (t/Nilable t/Int)),
                :proposition-set {:then tt, :else ff},
                :object {:id a__#0}}
               {:type (t/I [t/Nothing t/Nothing t/Nothing :-> Long] Fn),
                :proposition-set {:then tt, :else ff}}
               {:type (t/Val 2), :proposition-set {:then tt, :else ff}}
               {:type (t/Val 3), :proposition-set {:then tt, :else ff}}],
              :expected-result {:type t/Infer}},
             :message
             "Polymorphic function swap! could not be applied to arguments:\nPolymorphic Variables:\n\tx\n\tb :..\n\nDomains:\n\t(t/Atom x) [x b :.. b :-> x] b :.. b\n\nArguments:\n\t(Atom (t/Nilable t/Int)) (t/I [t/Nothing t/Nothing t/Nothing :-> Long] Fn) (t/Val 2) (t/Val 3)\n\nRanges:\n\tx\n\n"}]}
         (is-tc-err-messages
           (fn [a :- (t/Atom (t/Nilable t/Int))]
             (swap! a (fn [a b c] (+ a b c)) 2 3)))))
  ;;TODO
  ;; expected: t/Int
  ;; actual: nil
  ;; in: b
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE",
              :column 14,
              :file "symbolic_closures.clj"},
             :form (swap! a (fn [a b c] (+ a b c)) nil 3),
             :data
             {:fn-type
              (t/All [x b :..] [(t/Atom x) [x b :.. b :-> x] b :.. b :-> x]),
              :args-results
              [{:type (Atom t/Int),
                :proposition-set {:then tt, :else ff},
                :object {:id a__#0}}
               {:type (t/I [t/Nothing t/Nothing t/Nothing :-> Long] Fn),
                :proposition-set {:then tt, :else ff}}
               {:type nil, :proposition-set {:then ff, :else tt}}
               {:type (t/Val 3), :proposition-set {:then tt, :else ff}}],
              :expected-result {:type t/Infer}},
             :message
             "Polymorphic function swap! could not be applied to arguments:\nPolymorphic Variables:\n\tx\n\tb :..\n\nDomains:\n\t(t/Atom x) [x b :.. b :-> x] b :.. b\n\nArguments:\n\t(Atom t/Int) (t/I [t/Nothing t/Nothing t/Nothing :-> Long] Fn) nil (t/Val 3)\n\nRanges:\n\tx\n\n"}]}
         (is-tc-err-messages
           (fn [a :- (t/Atom t/Int)]
             (swap! a (fn [a b c] (+ a b c)) nil 3))))))

(deftest keyword-functions-test
  (is-tc-e (map #(:a %) [{:a 1}])
           (t/Seq t/Int))
  (is-tc-err (map #(:b %) [{:a 1}])
             (t/Seq t/Int))
  (is-tc-e (map (t/ann-form :a (t/All [x] ['{:a x} :-> x])) [{:a 1}])
           (t/Seq t/Int))
  (is-tc-e (map :a [{:a 1}])
           (t/Seq t/Int))
  (is-tc-err (map :a [{:a 1}])
             (t/Seq t/Bool))
  (is-tc-err (map :b [{:a 1}])
             (t/Seq t/Int)))

(deftest error-msgs-test
  ;; Before
  ;; =====
  ;; Type Error (clojure/core/typed/test/symbolic_closures.clj:741:23)
  ;; Function inc could not be applied to arguments:
  ;; 
  ;; 
  ;; Domains:
  ;;         t/Num
  ;; 
  ;; Arguments:
  ;;         nil
  ;; 
  ;; Ranges:
  ;;         t/Num
  ;; 
  ;; 
  ;; 
  ;; 
  ;; in:
  ;; (inc nil)
  ;;
  ;;TODO
  ;; Type Error (clojure/core/typed/test/symbolic_closures.clj:741:23)
  ;; expected: Num
  ;; actual: nil
  ;; in: nil
  ;; Type Error (clojure/core/typed/test/symbolic_closures.clj:741:23)
  ;; expected: Num
  ;; actual: nil
  ;; in: (inc nil)
  ;;          ^^^
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE", :column 31, :file "symbolic_closures.clj"},
             :form (inc nil),
             :data
             {:fn-type
              (t/IFn
                [Long :-> Long]
                [Double :-> Double]
                [t/AnyInteger :-> t/AnyInteger]
                [t/Num :-> t/Num]),
              :args-results [{:type nil, :proposition-set {:then ff, :else tt}}],
              :expected-result {:type t/Infer}},
             :message
             "Function inc could not be applied to arguments:\n\n\nDomains:\n\tt/Num\n\nArguments:\n\tnil\n\nRanges:\n\tt/Num\n\n"}]}
         (is-tc-err-messages #(inc nil))))
  ;;TODO
  ;; expected: [nil -> t/Any]
  ;; actual:   [Num -> Num]
  ;; in: inc
  ;;OR
  ;; expected: Num
  ;; actual:   nil
  ;; in: nil
  ;; Cannot pass nil:
  ;;   (map inc [nil])
  ;;             ^^^
  ;; to function inc:
  ;;   (map inc [nil])
  ;;        ^^^
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE",
              :column 30,
              :file "symbolic_closures.clj"},
             :form (map inc [nil]),
             :data
             {:fn-type
              (t/All [c a b :..] (t/IFn [[a :-> c] :-> (t/Transducer a c)]
                                        [[a b :.. b :-> c] (t/NonEmptySeqable a) (t/NonEmptySeqable b) :.. b :-> (t/NonEmptyASeq c)]
                                        [[a b :.. b :-> c] (t/Seqable a) (t/Seqable b) :.. b :-> (t/ASeq c)])),
              :args-results [{:type (t/IFn [Long :-> Long] [Double :-> Double] [t/AnyInteger :-> t/AnyInteger] [t/Num :-> t/Num])}
                             {:type (t/HVec [nil] :proposition-sets [{:then ff, :else tt}]), :proposition-set {:then tt, :else ff}}]},
             :message
             "Polymorphic function map could not be applied to arguments:\nPolymorphic Variables:\n\tc\n\ta\n\tb :..\n\nDomains:\n\t[a b :.. b :-> c] (t/NonEmptySeqable a) (t/NonEmptySeqable b) :.. b\n\t[a b :.. b :-> c] (t/Seqable a) (t/Seqable b) :.. b\n\nArguments:\n\t(t/IFn [Long :-> Long] [Double :-> Double] [t/AnyInteger :-> t/AnyInteger] [t/Num :-> t/Num]) (t/HVec [nil] :proposition-sets [{:then ff, :else tt}])\n\nRanges:\n\t(t/NonEmptyASeq c)\n\t(t/ASeq c)\n\n"}]}
         (is-tc-err-messages (map inc [nil]))))
  ;;TODO
  ;; expected: (t/Seqable t/Any)
  ;; actual:   (Val 1)
  ;; in: 1
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE",
              :column 31,
              :file "symbolic_closures.clj"},
             :form (reduce (fn [a v]) {} 1),
             :data
             {:fn-type
              (t/All [a c] (t/IFn [[a a :-> (t/U a (Reduced a))] (t/NonEmptySeqable a) :-> a]
                                  [(t/IFn [a a :-> (t/U a (Reduced a))] [:-> a]) (t/Seqable a) :-> a]
                                  [[a c :-> (t/U a (Reduced a))] a (t/Seqable c) :-> a])),
              :args-results [{:type (t/I [t/Nothing t/Nothing :-> nil :filters {:then ff, :else tt}] Fn), :proposition-set {:then tt, :else ff}}
                             {:type (t/HMap :complete? true), :proposition-set {:then tt, :else ff}}
                             {:type (t/Val 1), :proposition-set {:then tt, :else ff}}],
              :expected-result {:type t/Infer}},
             :message
             "Polymorphic function reduce could not be applied to arguments:\nPolymorphic Variables:\n\ta\n\tc\n\nDomains:\n\t[a c :-> (t/U a (Reduced a))] a (t/Seqable c)\n\nArguments:\n\t(t/I [t/Nothing t/Nothing :-> nil :filters {:then ff, :else tt}] Fn) (t/HMap :complete? true) (t/Val 1)\n\nRanges:\n\ta\n\n"}]}
         (is-tc-err-messages #(reduce (fn [a v]) {} 1))))
  (is (thrown? IllegalArgumentException
               (eval '(reduce (fn [a v]) {} 1))))
  ;;TODO return TCError if symbolic closure fails to check with most specific args
  ;; expected: t/Num
  ;; actual:   nil
  ;; in: nil
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE", :column 41, :file "symbolic_closures.clj"},
             :form (+ a v nil),
             :data
             {:fn-type
              (t/IFn [Long :* :-> Long] [Double Double :* :-> Double] [t/AnyInteger :* :-> t/AnyInteger] [t/Num :* :-> t/Num]),
              :args-results [{:type t/Nothing, :proposition-set {:then tt, :else ff}, :object {:id a__#0}}
                             {:type t/Nothing, :proposition-set {:then tt, :else ff}, :object {:id v__#0}}
                             {:type nil, :proposition-set {:then ff, :else tt}}],
              :expected-result {:type t/Infer}},
             :message
             "Function + could not be applied to arguments:\n\n\nDomains:\n\tLong :*\n\tDouble Double :*\n\tt/AnyInteger :*\n\tt/Num :*\n\nArguments:\n\tt/Nothing t/Nothing nil\n\nRanges:\n\tLong\n\tDouble\n\tt/AnyInteger\n\tt/Num\n\n"}
            {:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE", :column 31, :file "symbolic_closures.clj"},
             :form (reduce (fn [a v] (+ a v nil)) 1 [1]),
             :data
             {:fn-type
              (t/All [a c] (t/IFn [[a a :-> (t/U a (Reduced a))] (t/NonEmptySeqable a) :-> a] [(t/IFn [a a :-> (t/U a (Reduced a))] [:-> a]) (t/Seqable a) :-> a] [[a c :-> (t/U a (Reduced a))] a (t/Seqable c) :-> a])),
              :args-results [{:type (t/I [t/Nothing t/Nothing :-> t/Infer] Fn), :proposition-set {:then tt, :else ff}}
                             {:type (t/Val 1), :proposition-set {:then tt, :else ff}}
                             {:type (t/HVec [(t/Val 1)] :proposition-sets [{:then tt, :else ff}]),
                              :proposition-set {:then tt, :else ff}}],
              :expected-result {:type t/Infer}},
             :message
             "Polymorphic function reduce could not be applied to arguments:\nPolymorphic Variables:\n\ta\n\tc\n\nDomains:\n\t[a c :-> (t/U a (Reduced a))] a (t/Seqable c)\n\nArguments:\n\t(t/I [t/Nothing t/Nothing :-> t/Infer] Fn) (t/Val 1) (t/HVec [(t/Val 1)] :proposition-sets [{:then tt, :else ff}])\n\nRanges:\n\ta\n\n"}]}
         (is-tc-err-messages #(reduce (fn [a v]
                                        (+ a v nil))
                                      1 [1]))))
  (is (= '{:type-errors
           [{:type-error :typed.clojure/type-mismatch-error,
             :env
             {:line "REMOVED_LINE", :column 30, :file "symbolic_closures.clj"},
             :form (inc 1),
             :data {:expected-type nil, :actual-type Long},
             :message "Type mismatch:\n\nExpected: \tnil\n\nActual: \tLong"}]}
         (is-tc-err-messages (inc 1) nil)))
  ;;TODO
  ;; expected: nil
  ;; actual: (Val 1)
  ;; in: 1
  (is (= '{:type-errors
           [{:type-error :typed.clojure/app-type-error,
             :env
             {:line "REMOVED_LINE",
              :column 30,
              :file "symbolic_closures.clj"},
             :form (identity 1),
             :data
             {:fn-type
              (t/All [x] [x :-> x :filters {:then (! (t/U nil false) 0), :else (is (t/U nil false) 0)} :object {:id 0}]),
              :args-results
              [{:type (t/Val 1), :proposition-set {:then tt, :else ff}}],
              :expected-result {:type nil}},
             :message
             "Polymorphic function identity could not be applied to arguments:\nPolymorphic Variables:\n\tx\n\nDomains:\n\tx\n\nArguments:\n\t(t/Val 1)\n\nRanges:\n\tx :filters {:then (! (t/U nil false) 0), :else (is (t/U nil false) 0)} :object {:id 0}\n\nwith expected type:\n\tnil\n\n"}]}
         (is-tc-err-messages (identity 1) nil))))
