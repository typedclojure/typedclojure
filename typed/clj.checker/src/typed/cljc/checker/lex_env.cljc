;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc typed.cljc.checker.lex-env
  (:require #?(:scittle [typed.scittle :as t] :default [typed.clojure :as t])
            [clojure.core.typed.contract-utils :as con]
            [clojure.core.typed.errors :as err]
            [clojure.core.typed.util-vars :as vs]
            [typed.clj.checker.path-type :as path-type]
            [typed.cljc.checker.proposition-rep :as fr]
            [typed.cljc.checker.object-rep :as obj]
            [typed.cljc.checker.path-rep :as pr]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.checker.utils :as u]))

(t/defalias LexEnv (t/Map t/Sym r/Type))
(t/defalias PropSet (t/Set fr/Proposition))
(t/defalias AliasEnv (t/Map t/Sym obj/RObject))

(def lex-env? (con/hash-c? con/local-sym? r/Type?))
(def prop-set? (con/set-c? fr/Proposition?))
(def alias-env? (con/hash-c? con/local-sym? obj/RObject?))

(u/def-type PropEnv [l :- LexEnv
                     props :- PropSet
                     aliases :- AliasEnv]
  "A lexical environment l, props is a set of known propositions"
  [(lex-env? l)
   (prop-set? props)
   (alias-env? aliases)])

(defn -PropEnv 
  ([] (-PropEnv {} #{} {}))
  ([l props]
   (-PropEnv l props {}))
  ([l props aliases]
   (PropEnv-maker
     l 
     (set props)
     aliases)))

(defn init-lexical-env []
  (-PropEnv))

(defn lexical-env [{::vs/keys [lexical-env] :as opts}]
  (assert (PropEnv? lexical-env) (vec (keys opts)))
  lexical-env)

(defn lookup-alias
  ([sym opts] (lookup-alias sym nil opts))
  ([sym {:keys [env]} opts]
   {:pre [(con/local-sym? sym)
          ((some-fn nil? PropEnv?) env)]
    :post [(obj/RObject? %)]}
   (or (get-in (or env (lexical-env opts)) [:aliases sym])
       (obj/-id-path sym))))

(defn lookup-local [sym opts]
  {:pre [(con/local-sym? sym)]
   :post [((some-fn nil? r/Type?) %)]}
  (let [; see if sym is an alias for an object
        ; if not (-id-path sym) is returned
        obj (lookup-alias sym opts)
        [alias-path alias-id] (cond
                                (obj/Path? obj) [(:path obj) (:id obj)]
                                (obj/EmptyObject? obj) [nil sym]
                                (obj/Lexical? obj) [nil obj]  ;; Lexical objects are direct references
                                :else (err/int-error (str "what is this? " (pr-str obj)) opts))
        _ (assert (pr/path-elems? alias-path))
        _ (assert (fr/name-ref? alias-id))
        lt (get-in (lexical-env opts) [:l alias-id])]
    ;(prn "lex-env" (lexical-env opts))
    (when lt
      #?(:clj (path-type/path-type lt alias-path opts)
         :scittle (if (empty? alias-path)
                    lt
                    (err/int-error "Path types are not supported under Scittle" opts))))))

(defn merge-locals [env new]
  {:pre [(PropEnv? env)]
   :post [(PropEnv? %)]}
  (update-PropEnv env [:l into new]))

(defn with-locals [opts locals]
  (assoc opts ::vs/lexical-env (merge-locals (lexical-env opts) locals)))

; take an environment and (depending on the new object given) either record
; and alias to an existing local or extend the type env directly.
(defn extend-env [env id t o opts]
  {:pre [(PropEnv? env)
         (con/local-sym? id)
         (r/Type? t)
         (obj/RObject? o)]
   :post [(PropEnv? %)]}
  (cond
    ; no aliasing to add
    (obj/EmptyObject? o)
    (-> env
        (assoc-in [:l id] t))

    (obj/Path? o)
    (-> env
        (assoc-in [:aliases id] o)
        ; if we have an empty path, add a "normal" entry to our
        ; type environment. Not sure why this is needed, Andrew K added
        ; it to TR because tests were failing.
        (cond-> (empty? (:path o)) (assoc-in [:l (:id o)] t)))
    
    (obj/Lexical? o)
    (-> env
        (assoc-in [:aliases id] o))
    
    :else (err/int-error (str "what is this? " (pr-str o)) opts)))
