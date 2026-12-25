(ns typed.clojure.lsp.path
  "Which directories to type check: the classpath entries that are directories."
  (:require [clojure.string :as str])
  (:import [java.io File]))

(defn classpath-dirs
  "Canonical paths of every directory on the JVM classpath."
  []
  (->> (str/split (System/getProperty "java.class.path")
                  (re-pattern (java.util.regex.Pattern/quote File/pathSeparator)))
       (map #(File. ^String %))
       (filter #(.isDirectory ^File %))
       (map #(.getCanonicalPath ^File %))
       distinct))
