;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^:typed.clojure typed.clojure.lsp
  "Typed Clojure language server, run inside an already-running JVM.

  The editor starts the project's .typedclojure-lsp/start script, which runs the
  :typedclojure-lsp bb task. That task asks the project's nREPL to evaluate
  (typed.clojure.lsp/start! in out), where in and out are streams on a loopback socket that the task
  relays to and from the editor's stdio. Nothing else may be written to the LSP output,
  so logs go to stderr."
  (:require [typed.clojure :as t]
            [typed.clojure.lsp.server :as server])
  (:import [java.io BufferedReader BufferedWriter]))

(t/ann start! (t/IFn [:-> nil] [java.io.Reader java.io.Writer :-> nil]))
(defn start!
  "Serves one LSP client until it sends exit or closes its input. Blocks while serving.
  With no arguments, uses *in* and *out*, which is how the REPL session carries the
  transport. Returns nil."
  ([] (start! *in* *out*))
  ([in out]
   (server/serve! (BufferedReader. in) (BufferedWriter. out) {})
   nil))
