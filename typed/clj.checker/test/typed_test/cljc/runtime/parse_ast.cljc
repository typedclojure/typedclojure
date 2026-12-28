;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed-test.cljc.runtime.parse-ast
  "Platform-independent tests for clojure.core.typed.parse-ast. The same
  assertions run on the JVM and under Scittle. Parsing type symbols needs the
  namespace-based resolution of the Clojure checker, so only the syntax that
  needs no resolution is tested here."
  (:require #?(:scittle [scittle.testing :refer [deftest is testing]]
               :default [clojure.test :refer [deftest is testing]])
            [typed.cljc.checker.test-utils :as tu]
            [clojure.core.typed.parse-ast :as pa]
            #?(:scittle [typed.scittle :as t])
            #?(:scittle [typed.scittle.runtime :as rt])))

(deftest parse-singleton-test
  (testing "nil, true and false are singleton types"
    (is (= {:op :singleton :val nil :form nil} (pa/parse nil (tu/fresh-opts))))
    (is (= {:op :singleton :val true :form true} (pa/parse true (tu/fresh-opts))))
    (is (= {:op :singleton :val false :form false} (pa/parse false (tu/fresh-opts))))))

(deftest with-frees-test
  (testing "with-frees adds the free variables to the tvar scope"
    (let [opts (pa/with-frees (tu/fresh-opts) {'a :a-free})]
      (is (= {'a :a-free} (get opts ::pa/tvar-scope)))))
  (testing "with-dfrees adds the dotted free variables to the dotted scope"
    (let [opts (pa/with-dfrees (tu/fresh-opts) {'b :b-free})]
      (is (= {'b :b-free} (get opts ::pa/dotted-scope))))))

(def ^:private this-ns (ns-name *ns*))

(defn- in-this-ns
  "Options that parse in this namespace, which has the aliases required above."
  []
  (assoc (tu/fresh-opts) :typed.clj.checker.parse-unparse/parse-type-in-ns this-ns))

#?(:scittle
   (deftest parse-scittle-symbol-test
     (testing "an atomic Scittle type parses to :Atomic"
       (is (= {:op :Atomic :name 'Long :form 'Long} (pa/parse 'Long (in-this-ns)))))
     (testing "Any parses to the Any type"
       (is (= :Any (:op (pa/parse 'Any (in-this-ns))))))
     (testing "a namespace-qualified built-in with a typed alias parses to its constructor"
       (is (= :U (:op (pa/parse '(t/U Long String) (in-this-ns))))))
     (testing "a registered Scittle type alias parses to :Name"
       (rt/register-alias! 'typed.scittle.runtime/parse-ast-test-alias 'Long)
       (is (= {:op :Name :name 'typed.scittle.runtime/parse-ast-test-alias
               :form 'rt/parse-ast-test-alias}
              (pa/parse 'rt/parse-ast-test-alias (in-this-ns)))))))
