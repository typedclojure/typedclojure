(ns ^:typed.clojure clojure.core.typed.test.internal-error-other
  (:require [clojure.core.typed.test.internal-error-macro :refer [boom]]))

(boom :c)
