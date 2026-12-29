;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker.base-env
  "The base environment for checking Scittle code. The annotations under typed.scittle
  (typed.ann.clojure, for example) register type aliases and protocols in the Scittle
  state (see typed.scittle.runtime). populate! declares them in a checker's name and
  protocol envs, so that the types they name can be resolved when a form is checked.
  Each is parsed in the namespace it was written in, when it is first used."
  (:require [clojure.core.typed.current-impl :as impl]
            [typed.cljc.checker.free-ops :as free]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.runtime.env :as env]
            [typed.cljc.runtime.env-utils :as env-utils]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.scittle.runtime.env :as scittle-env]))

(defn- scittle-state []
  (env/deref-checker scittle-env/scittle-checker-atom))

(defn- declare-alias!
  "Declares the alias qsym for the type syntax syn, written in ns-sym. An alias that refers
  back to itself through other aliases and protocols, as the base annotations do (Seqable
  and ISeqable, for example), refers to the alias by name where the cycle returns to it.
  The name is resolved when the type is used."
  [checker qsym syn ns-sym opts]
  (let [parsing? (volatile! false)]
    (impl/add-tc-type-name
      checker
      qsym
      (env-utils/delay-type*
        (fn []
          (if @parsing?
            (c/-name qsym)
            (do (vreset! parsing? true)
                (try
                  (prs/parse-type syn (assoc opts ::prs/parse-type-in-ns ns-sym))
                  (finally (vreset! parsing? false))))))))))

(defn- declare-protocol!
  "Declares the protocol qsym, with the binder syntax and method type syntaxes mths, as
  clojure.core.typed/ann-protocol does for Clojure. The methods refer to the protocol
  itself, so its name is declared before its methods are parsed."
  [checker qsym binder mths ns-sym opts]
  (let [opts (assoc opts ::prs/parse-type-in-ns ns-sym)
        _ (impl/declare-protocol* checker qsym)
        parsed-binder (when binder
                        (env-utils/delay-type*
                          (fn [] (prs/parse-free-binder-with-variance binder opts))))
        force-binder (fn [] (when parsed-binder (env-utils/force-type parsed-binder opts)))
        fs (when parsed-binder
             (env-utils/delay-type* (fn [] (map (comp r/make-F :fname) (force-binder)))))
        bnds (when parsed-binder
               (env-utils/delay-type* (fn [] (map :bnd (force-binder)))))
        ms (into {}
                 (map (fn [[mname syn]]
                        [mname
                         (env-utils/delay-type*
                           (fn []
                             (let [opts (-> opts
                                            (free/with-bounded-frees
                                              (mapv :name (env-utils/force-type fs opts))
                                              (env-utils/force-type bnds opts)))]
                               (prs/parse-type syn opts))))]))
                 mths)
        t (env-utils/delay-type*
            (fn []
              (c/Protocol* (map :name (env-utils/force-type fs opts))
                           (map :variance (force-binder))
                           (env-utils/force-type fs opts)
                           qsym
                           (c/Protocol-var->on-class qsym)
                           (into {} (map (fn [[k v]] [k (env-utils/force-type v opts)])) ms)
                           (map :bnd (force-binder))
                           opts)))]
    (impl/add-protocol checker qsym t)))

(defn- declare-datatype!
  "Declares the datatype qsym with the binder syntax `binder`, as ann-datatype does for
  Clojure, with no fields."
  [checker qsym binder ns-sym opts]
  (let [opts (assoc opts ::prs/parse-type-in-ns ns-sym)
        parsed-binder (when binder
                        (env-utils/delay-type*
                          (fn [] (prs/parse-free-binder-with-variance binder opts))))
        force-binder (fn [] (when parsed-binder (env-utils/force-type parsed-binder opts)))
        fs (fn [] (map (comp r/make-F :fname) (force-binder)))
        t (env-utils/delay-type*
            (fn []
              (c/DataType* (map :name (fs))
                           (map :variance (force-binder))
                           (fs)
                           qsym
                           (map :bnd (force-binder))
                           {}
                           false
                           opts)))]
    (impl/add-datatype checker qsym t opts)))

(def base-ns
  "The namespace whose annotations make up the Scittle base environment."
  'typed.ann.clojure)

(defn populate!
  "Declares the base environment in the checker of opts: the aliases, protocols and
  datatypes that the base annotations register under Scittle. Declarations from other
  namespaces, such as the checker's own, are not part of it."
  [opts]
  (let [checker (::env/checker opts)
        st (scittle-state)
        base? (fn [m qsym] (= base-ns (get-in st [m qsym])))]
    (doseq [[qsym syn] (get st scittle-env/aliases-kw {})
            :when (base? scittle-env/alias-ns-kw qsym)]
      (declare-alias! checker qsym syn base-ns opts))
    (doseq [[qsym {:keys [binder methods]}] (get st scittle-env/protocols-kw {})
            :when (= base-ns (:ns (get-in st [scittle-env/protocols-kw qsym])))]
      (declare-protocol! checker qsym binder methods base-ns opts))
    (doseq [[qsym {:keys [ns binder]}] (get st scittle-env/datatypes-kw {})
            :when (= base-ns ns)]
      (declare-datatype! checker qsym binder base-ns opts))
    opts))
