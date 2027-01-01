;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc typed.clj.checker.reflect-utils
  (:require #?(:clj [clojure.reflect :as reflect])
            [clojure.string :as str])
  #?(:clj (:import (clojure.lang RT))))

#?(:scittle (defn- class? [_] (throw (ex-info "class? is not supported under Scittle" {}))))
#?(:cljs nil :default (do
(defn reflect
  [obj & options]
  (apply reflect/type-reflect (if (class? obj) obj (class obj))
         :reflector
         #?(:cljr (reflect/->ClrReflector)
            :default (reflect/->JavaReflector (RT/baseLoader)))
         options))

(defn reflect-friendly-sym [cls]
  (-> (reflect/typename cls)
      (str/replace "[]" "<>")
      symbol))

(defn pprint-reflection-sym [cls]
  (-> (reflect/typename cls)
      (str/replace "<>" "[]")
      symbol))
))
