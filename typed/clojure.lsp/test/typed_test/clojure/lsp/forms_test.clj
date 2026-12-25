(ns typed-test.clojure.lsp.forms-test
  (:require [clojure.test :refer [deftest is testing]]
            [typed.clojure.lsp.forms :as forms]))

(def ^:private doc
  "(ns foo.bar)\n(defn good [x] x)\n\n(defn bad\n  [x]\n  (inc x))\n")

(deftest apply-change-replaces-a-range
  (testing "an insertion at a position"
    (is (= "ab\nXcd" (forms/apply-change "ab\ncd"
                                         {:range {:start {:line 1 :character 0} :end {:line 1 :character 0}}
                                          :text "X"}))))
  (testing "a replacement spanning lines"
    (is (= "a-d" (forms/apply-change "ab\ncd"
                                     {:range {:start {:line 0 :character 1} :end {:line 1 :character 1}}
                                      :text "-"}))))
  (testing "an event without a range replaces everything"
    (is (= "new" (forms/apply-change "old text" {:text "new"})))))

(deftest read-top-level-forms-records-lines-and-namespaces
  (let [{:keys [forms error]} (forms/read-top-level-forms doc)]
    (is (nil? error))
    (is (= [['ns 'foo.bar]] (map #(take 2 (:form %)) (take 1 forms))))
    (is (= [[1 1] [2 2] [4 6]] (map (juxt :start-line :end-line) forms)))
    (is (= [nil 'foo.bar 'foo.bar] (map :ns forms)))))

(deftest read-error-keeps-forms-before-it
  (let [{:keys [forms error]} (forms/read-top-level-forms "(defn ok [] 1)\n(defn broken [")]
    (is (some? error))
    (is (= 1 (count forms)))))

(deftest forms-touching-finds-the-form-on-a-line
  (let [{:keys [forms]} (forms/read-top-level-forms doc)]
    (is (= ['bad] (map #(second (:form %)) (forms/forms-touching forms 5 5))))
    (testing "a blank line between forms touches nothing"
      (is (empty? (forms/forms-touching forms 3 3))))
    (testing "the ns form is never touched"
      (is (empty? (forms/forms-touching forms 1 1))))))

(deftest form-key-identifies-defs-by-name
  (let [{:keys [forms]} (forms/read-top-level-forms doc)]
    (is (= '[defn bad] (forms/form-key (last forms))))
    (is (= [:line 2] (forms/form-key {:form '(foo) :start-line 2})))))
