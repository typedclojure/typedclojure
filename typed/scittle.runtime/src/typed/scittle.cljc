;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns typed.scittle
  "The Scittle counterpart of typed.clojure: the namespace user code requires
  to write type annotations. It re-exports the runtime macros, so that
  `(:require [typed.scittle :as t])` then `(t/ann foo Long)` works under Scittle.
  As parity with typed.clojure grows, more macros go here, and typed.clojure
  can later dispatch to this namespace for Scittle with a reader conditional.")

(defmacro ann
  "Annotates `varsym` with the type `type`, at runtime. An unqualified `varsym` is
  qualified in the current namespace. `type` is not evaluated. Expands to a call
  of the function typed.scittle.runtime/ann."
  [varsym type]
  (let [qsym (if (qualified-symbol? varsym)
               varsym
               (symbol (str (ns-name *ns*)) (name varsym)))]
    `((requiring-resolve 'typed.scittle.runtime/ann) '~qsym '~type)))
