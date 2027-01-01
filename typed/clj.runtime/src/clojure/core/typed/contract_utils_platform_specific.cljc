;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc clojure.core.typed.contract-utils-platform-specific
  (:require [clojure.core.typed.contract-utils :as con]))

;; Scittle has no exported name for its namespace class (sci.lang.Namespace is
;; minified in the bundle), so take it from the current namespace object.
#?(:scittle (def ^:private namespace-type (type *ns*)))

(defn namespace? [ns]
  (instance? #?(:scittle namespace-type :default clojure.lang.Namespace) ns))

(defn array-map-c? [ks-c? vs-c?]
  (every-pred #(instance? #?(:scittle cljs.core/PersistentArrayMap :default clojure.lang.PersistentArrayMap) %)
              (con/every-c? (con/hvector-c? ks-c? vs-c?))))

(defn atom? [v]
  #?(:scittle (satisfies? cljs.core/IAtom v)
     :default (instance? clojure.lang.IAtom2 v)))
