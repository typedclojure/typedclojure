;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.checker.checker-envs
  "Platform-independent tests for the checker state modules: the constructor,
  field and method override envs, the method param and return nilable envs,
  and the multimethod dispatch env. The same assertions run on the JVM and
  under Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            ;; registers the default fold cases that type construction falls back to
            [typed.cljc.checker.type-ctors]
            [typed.cljc.runtime.env :as env]
            [typed.cljc.checker.test-utils :as tu]
            [typed.clj.checker.ctor-override-env :as ctor]
            [typed.clj.checker.field-override-env :as field]
            [typed.clj.checker.method-override-env :as meth]
            [typed.clj.checker.method-param-nilables :as nparam]
            [typed.clj.checker.method-return-nilables :as nret]
            [typed.clj.checker.mm-env :as mm]
            [typed.cljc.checker.type-rep :as r]))

(deftest constructor-override-env-test
  (testing "reset replaces the env and get looks up a constructor"
    (let [opts (tu/fresh-opts)
          c (::env/checker opts)]
      (ctor/reset-constructor-override-env! c {'a/B r/-any})
      (is (= {'a/B r/-any} (ctor/constructor-override-env c)))
      (is (= r/-any (ctor/get-constructor-override c 'a/B opts)))
      (is (nil? (ctor/get-constructor-override c 'a/Missing opts)))))
  (testing "merge adds to the existing env"
    (let [opts (tu/fresh-opts)
          c (::env/checker opts)]
      (ctor/reset-constructor-override-env! c {'a/B r/-any})
      (ctor/merge-constructor-override-env! c {'a/C r/-nil})
      (is (= {'a/B r/-any 'a/C r/-nil} (ctor/constructor-override-env c))))))

(deftest field-override-env-test
  (testing "reset and get a field override"
    (let [opts (tu/fresh-opts)
          c (::env/checker opts)]
      (field/reset-field-override-env! c {'a/f r/-any})
      (is (= r/-any (field/get-field-override c 'a/f opts)))
      (is (nil? (field/get-field-override c 'a/other opts))))))

(deftest method-override-env-test
  (testing "reset and merge update the method override env"
    (let [c (::env/checker (tu/fresh-opts))]
      (meth/reset-method-override-env! c {'a/m nil})
      (meth/merge-method-override-env! c {'a/n nil})
      (is (= {'a/m nil 'a/n nil} (meth/method-override-env c))))))

(deftest nilable-param-test
  (testing "an :all nilable param set makes every param nilable"
    (let [opts (tu/fresh-opts)
          c (::env/checker opts)]
      (nparam/reset-method-nilable-param-env! c {'a/f #{:all}})
      (is (true? (nparam/nilable-param? 'a/f 1 0 opts)))))
  (testing "a symbol without nilable params is not nilable"
    (let [opts (tu/fresh-opts)]
      (is (false? (nparam/nilable-param? 'a/none 1 0 opts))))))

(deftest nonnilable-method-return-test
  (testing "arities in the non-nilable set are non-nilable returns"
    (let [opts (tu/fresh-opts)
          c (::env/checker opts)]
      (nret/reset-nonnilable-method-return-env! c {'a/f #{1}})
      (is (true? (nret/nonnilable-return? 'a/f 1 opts)))
      (is (false? (nret/nonnilable-return? 'a/f 2 opts)))
      (is (false? (nret/nonnilable-return? 'a/none 1 opts))))))

(deftest multimethod-dispatch-env-test
  (testing "reset clears the dispatch env"
    (let [c (env/init-checker)]
      (mm/reset-mm-dispatch-env! c)
      (is (= {} (mm/multimethod-dispatch-env c))))))
