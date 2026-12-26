(ns typed-example.bad-call-test
  (:require [typed.clojure :as t]
            [clojure.core.typed.errors :as err]
            [clojure.test :refer [deftest is]]))

;; bad_call.clj contains one deliberate type error, so type checking must fail.
(deftest bad-call-is-a-type-error
  (is (err/top-level-error-thrown? (t/check-ns-clj 'typed-example.bad-call))))
