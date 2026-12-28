(ns ^:typed.clojure typed-test.clj.checker.test-utils
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clj.checker.test-utils :refer :all]))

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
