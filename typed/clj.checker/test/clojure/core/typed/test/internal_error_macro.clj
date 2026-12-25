(ns ^:typed.clojure clojure.core.typed.test.internal-error-macro
  "Macro and defuspecial rule used by internal error tests. Intentionally not ^:typed.clojure."
  (:require [clojure.core.typed.errors :as err]
            [clojure.core.typed.util-vars :as uvs]
            [typed.clj.checker.check.unanalyzed :refer [install-defuspecial]]
            [typed.cljc.checker.check.unanalyzed :refer [defuspecial]]))

(defmacro boom [& args]
  `(do ~@args))

(defuspecial defuspecial__boom
  "defuspecial implementation for boom, reports an internal error mentioning the current namespace"
  [expr expected opts]
  (err/int-error (str "boom in " (:ns (::uvs/current-env opts))) opts))

(install-defuspecial 'clojure.core.typed.test.internal-error-macro/boom
                     'clojure.core.typed.test.internal-error-macro/defuspecial__boom)
