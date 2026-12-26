(ns clojure.core.typed.test.internal-error-assert-macro
  "Macro and defuspecial rule that fail with an assertion, used by internal error tests.
  Intentionally not ^:typed.clojure."
  (:require [typed.clj.checker.check.unanalyzed :refer [install-defuspecial]]
            [typed.cljc.checker.check.unanalyzed :refer [defuspecial]]))

(defmacro disrupt [& args]
  `(do ~@args))

(defuspecial defuspecial__disrupt
  "defuspecial implementation for disrupt, fails with an assertion, which is not a type error"
  [expr expected opts]
  (throw (AssertionError. "Assert failed: disruptive assertion in defuspecial")))

(install-defuspecial 'clojure.core.typed.test.internal-error-assert-macro/disrupt
                     'clojure.core.typed.test.internal-error-assert-macro/defuspecial__disrupt)
