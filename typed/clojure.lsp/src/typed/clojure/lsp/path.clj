;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clojure.lsp.path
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
