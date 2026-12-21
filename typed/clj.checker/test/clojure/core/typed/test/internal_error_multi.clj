(ns ^:typed.clojure clojure.core.typed.test.internal-error-multi
  (:require [clojure.core.typed.test.internal-error-macro :refer [boom]]))

(boom :a)
(boom :b)
