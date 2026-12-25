(ns ^:typed.clojure clojure.core.typed.test.internal-error-assert
  (:require [clojure.core.typed :as t]
            [clojure.core.typed.test.internal-error-assert-macro :refer [disrupt]]))

(disrupt :a)
(t/ann-form :a Long)
