;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle.checker
  "A type checker for Scittle forms, built on the platform-neutral type
  representation, constructors, subtyping and parser of typed.clj.checker.

  Supported forms are the non-interop special forms: constants, vectors,
  annotated vars, let bindings, locals, do and if. Other forms are reported as
  errors.

  Types are the type representations of typed.cljc.checker.type-rep. Use
  unparse to print them.

  check-form returns {:type T}, the type of the form, or {:error msg}. With an
  expected type syntax, it returns {:type T} when T is a subtype of the expected
  type, and otherwise {:type T :error msg}."
  (:require [typed.scittle.analyzer :as an]
            [typed.scittle.runtime :as rt]
            [clojure.core.typed.current-impl :as impl]
            [typed.cljc.checker.constant-type :as const]
            [typed.cljc.checker.type-ctors :as c]
            [typed.cljc.checker.type-rep :as r]
            [typed.cljc.runtime.env :as env]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.subtype :as sub]))

(defn default-opts
  "Options for a fresh checker state. The current impl is ClojureScript."
  []
  {impl/current-impl-kw impl/clojurescript
   ::env/checker (env/init-checker)
   ::prs/unparse-type-in-ns 'typed.scittle.checker})

(defn- parse-in
  "Parses the type syntax `syn`, with symbols resolved in the namespace `ns-sym`."
  [syn ns-sym opts]
  (prs/parse-type syn (assoc opts ::prs/parse-type-in-ns ns-sym)))

(defn unparse
  "The type syntax of the type `t`."
  [t opts]
  (prs/unparse-type t opts))

(defmulti infer
  "Infers the type of the analyzed node `ast`, in the lexical environment `env`
  (a map of local names to types). Dispatches on ::op, as typed.cljc.analyzer's
  nodes do. Returns a type."
  (fn [ast _env _opts] (:typed.cljc.analyzer/op ast)))

(defmethod infer :typed.cljc.analyzer/const [{:keys [val]} _env opts]
  (const/constant-type val opts))

(defmethod infer :typed.cljc.analyzer/vector [{:keys [items]} env opts]
  (r/-hvec (mapv #(infer % env opts) items) {} opts))

(defmethod infer :typed.cljc.analyzer/var [{:keys [var]} _env opts]
  (if-some [syn (rt/annotation var)]
    (parse-in syn (symbol (namespace var)) opts)
    (throw (ex-info (str "No annotation for " var) {:var var}))))

(defmethod infer :typed.cljc.analyzer/local [{:keys [name]} env _opts]
  (if (contains? env name)
    (get env name)
    (throw (ex-info (str "No type for local " name) {:local name}))))

(defmethod infer :typed.cljc.analyzer/let [{:keys [bindings body]} env opts]
  (let [env (reduce (fn [env {:keys [name init]}]
                      (assoc env name (infer init env opts)))
                    env bindings)]
    (infer body env opts)))

(defmethod infer :typed.cljc.analyzer/do [{:keys [statements ret]} env opts]
  (doseq [s statements]
    (infer s env opts))
  (infer ret env opts))

(defn- falsy-type
  "The types of the values that are falsy."
  [opts]
  (c/Un [r/-nil r/-false (r/JSNull-maker) (r/JSUndefined-maker)] opts))

(defn- certainly-truthy?
  "True when no value of the type `t` can be falsy: each member of a union is
  disjoint from the falsy types, so it is neither a subtype of them nor a
  supertype of them."
  [t opts]
  (let [falsy (falsy-type opts)
        members (if (r/Union? t) (:types t) [t])]
    (every? (fn [m]
              (and (not (sub/subtype? m falsy opts))
                   (not (sub/subtype? falsy m opts))))
            members)))

(defmethod infer :typed.cljc.analyzer/if [{:keys [test then else]} env opts]
  (let [test-t (infer test env opts)]
    (cond
      (sub/subtype? test-t (falsy-type opts) opts) (infer else env opts)
      (certainly-truthy? test-t opts) (infer then env opts)
      :else (c/Un [(infer then env opts) (infer else env opts)] opts))))

(defmethod infer :default [{:keys [op form]} _env _opts]
  (throw (ex-info (str "No type checking for " op " in " (pr-str form)) {:op op})))

(defn- error-message [e]
  (or (ex-message e) (str e)))

(defn check-form
  "Type checks `form`. See the namespace docstring for the result."
  ([form] (check-form form nil (default-opts)))
  ([form expected] (check-form form expected (default-opts)))
  ([form expected opts]
   (try
     (let [t (infer (an/analyze form) {} opts)
           result {:type t}]
       (if (nil? expected)
         result
         (let [expected-t (parse-in expected (symbol (str *ns*)) opts)]
           (if (sub/subtype? t expected-t opts)
             result
             (assoc result :error
                    (str "Type mismatch: expected " (pr-str (unparse expected-t opts))
                         ", got " (pr-str (unparse t opts))))))))
     (catch #?(:clj Exception :cljs :default) e
       {:error (error-message e)}))))
