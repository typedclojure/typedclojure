;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.scittle.resolve
  "Tests for typed.scittle.runtime.resolve (type symbol resolution under Scittle).
  Scittle only: the namespace is loaded only when checking Scittle."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.scittle :as t]
            [typed.scittle.runtime :as rt]
            [typed.scittle.runtime.resolve :as resolve]))

(def ^:private this-ns (ns-name *ns*))

(defn- in-this-ns
  "Options that resolve in this namespace, which has the aliases required above."
  []
  {:typed.clj.checker.parse-unparse/parse-type-in-ns this-ns})

(deftest resolve-builtin-test
  (testing "an unqualified built-in name is canonicalised to its typed.clojure name"
    (is (= 'typed.clojure/Any (resolve/resolve-type-scittle-sym 'Any (in-this-ns))))
    (is (= 'typed.clojure/U (resolve/resolve-type-scittle-sym 'U (in-this-ns)))))
  (testing "an unqualified name that is not referred is kept as written"
    (is (= 'Foo (resolve/resolve-type-scittle-sym 'Foo (in-this-ns)))))
  (testing "a qualified name whose namespace is not an alias is kept as written"
    (is (= 'other.ns/Foo (resolve/resolve-type-scittle-sym 'other.ns/Foo (in-this-ns))))))

(deftest resolve-alias-test
  (testing "an alias of typed.scittle becomes typed.clojure"
    (is (= 'typed.clojure/U (resolve/resolve-type-scittle-sym 't/U (in-this-ns)))))
  (testing "an alias of another namespace is qualified with that namespace"
    (is (= 'typed.scittle.runtime/annotation
           (resolve/resolve-type-scittle-sym 'rt/annotation (in-this-ns))))))

(deftest scittle-type-symbol-test
  (testing "an atomic Scittle type is :Atomic"
    (is (= {:op :Atomic :name 'Long :form 'Long}
           (resolve/scittle-type-symbol 'Long (in-this-ns)))))
  (testing "a registered Scittle type alias is :Name"
    (rt/register-alias! 'typed.scittle.runtime/resolve-test-alias 'Long)
    (is (= {:op :Name :name 'typed.scittle.runtime/resolve-test-alias
            :form 'typed.scittle.runtime/resolve-test-alias}
           (resolve/scittle-type-symbol 'typed.scittle.runtime/resolve-test-alias (in-this-ns))))))
