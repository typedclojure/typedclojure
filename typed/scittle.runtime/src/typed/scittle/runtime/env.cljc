;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.runtime.env
  "The Scittle counterpart of typed.cljs.runtime.env: the checker state atom
  and the opts map that identifies the ClojureScript-like implementation.
  Scittle code is checked with the same impl keyword as ClojureScript.
  Requires typed.cljc.runtime.env from typed/clj.runtime to be loaded first."
  (:require [typed.cljc.runtime.env :as env]))

(defn empty-scittle-checker []
  (env/empty-checker))

(defonce scittle-checker-atom (env/init-checker (empty-scittle-checker)))

(defn clear-scittle-checker! []
  (reset! scittle-checker-atom (empty-scittle-checker)))

;; Key in the checker state for the annotations. Typed.clojure keeps the
;; parsed types under clojure.core.typed.current-impl keys instead.
(def annotations-kw ::annotations)

;; Key in the checker state for the type aliases, from defalias.
(def aliases-kw ::aliases)

;; The namespace each alias and protocol was written in, and the protocols.
;; Their syntax is parsed in that namespace, where the aliases it uses are defined.
(def alias-ns-kw ::alias-ns)
(def protocols-kw ::protocols)
(def datatypes-kw ::datatypes)

(let [-opts {::env/checker scittle-checker-atom
             :clojure.core.typed.current-impl/current-impl :clojure.core.typed.current-impl/clojurescript}]
  (defn scittle-opts [] -opts))
