;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure ^:no-doc clojure.core.typed.coerce-utils
  (:require #?(:scittle [typed.scittle :as t] :default [typed.clojure :as t])
            [clojure.string :as str]
            #?@(:scittle [] :cljr [[clojure.clr.io]] :default [[clojure.java.io :as io]])
            #?@(:scittle [] :default [[clojure.core.typed.current-impl :as impl]]))
  #?@(:scittle [] :default [(:import (clojure.lang RT Var))]))

#?(:scittle (defn- class? [_] (throw (ex-info "class? is not supported under Scittle" {}))))
#?(:scittle nil :default (t/ann symbol->Class [t/Sym -> #?(:cljr Type :default Class)]))
#?(:scittle nil :default (defn symbol->Class 
  "Returns the Class represented by the symbol. Works for
  primitives (eg. byte, int). Does not further resolve the symbol."
  [sym]
  {:pre [(symbol? sym)]
   :post [(class? %)]}
  (case sym
    #?@(:cljr []
        :default [
    byte Byte/TYPE
    short Short/TYPE
    int Integer/TYPE
    long Long/TYPE
    float Float/TYPE
    double Double/TYPE
    boolean Boolean/TYPE
    char Character/TYPE
        ])
    #?@(:cljr [
    byte Byte
    sbyte SByte
    short Int16
    ushort UInt16
    int Int32
    uint UInt32
    long Int64
    ulong UInt64
    float Single
    double Double
    decimal Decimal
    boolean Boolean
    char Char
    ])
    (RT/classForName (str sym)))))

#?(:scittle nil :default (t/ann Class->symbol [#?(:cljr Type :default Class) -> t/Sym]))
#?(:scittle nil :default (defn Class->symbol [^#?(:cljr Type :default Class) cls]
  #_{:pre [(class? cls)]
     :post [(symbol? %)]}
  (symbol (#?(:cljr .FullName :default .getName) cls))))

;; Scittle has no Class objects, so these throw when the checker needs one.
#?(:scittle (defn symbol->Class [_]
  (throw (ex-info "symbol->Class is not supported under Scittle" {}))))
#?(:scittle (defn Class->symbol [_]
  (throw (ex-info "Class->symbol is not supported under Scittle" {}))))

(t/ann var->symbol [t/AnyVar -> t/Sym])
(defn var->symbol [^Var var]
  {:pre [(var? var)]
   :post [(symbol? %)
          (namespace %)]}
  (symbol var))

(t/ann kw->symbol [t/Kw -> t/Sym])
(defn kw->symbol [kw]
  {:pre [(keyword? kw)]
   :post [(symbol? %)]}
  (symbol kw))

#?(:scittle nil :default (t/ann ns->file [t/Sym t/Any -> t/Str]))
#?(:scittle nil :default (defn ns->file [nsym opts]
  {:pre [(symbol? nsym)]
   :post [(string? %)]}
  ;copied basic approach from tools.emitter.jvm
  (let [res (munge nsym)
        f (str/replace (str res) #"\." "/")
        p (or (some (fn [ex]
                      (let [p (str f ex)]
                        ;;FIXME how to check if file exists on "classpath" in CLR?
                        (when #?(:cljr (throw (ex-info "how to check if file exists on classpath in CLR?"
                                                       {}))
                                 :default (io/resource p))
                          p)))
                    (impl/impl-case opts
                      :clojure [#?(:cljr ".cljr") ".clj"]
                      :cljs [".cljs"]))
              (str f ".cljc"))]
    (cond-> p
      (str/starts-with? p "/") (subs 1)))))

;; no equivalent of io/resource for CLR 
#?(:cljr nil :scittle nil :default (do
(t/ann ns->URL [t/Sym t/Any -> (t/Nilable java.net.URL)])

(defn ns->URL ^java.net.URL [nsym opts]
  {:pre [(symbol? nsym)]
   :post [((some-fn #(instance? java.net.URL %)
                    nil?) 
           %)]}
  (let [p (ns->file nsym opts)]
    (io/resource p)))
))

(t/ann sym->kw [t/Sym -> t/Kw])
(defn sym->kw [sym]
  {:pre [(symbol? sym)]
   :post [(keyword? %)]}
  (keyword sym))
