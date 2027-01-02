#!/usr/bin/env bb
;; The nREPL server behind script/scittle-repl. It is the official Scittle nREPL setup
;; (doc/nrepl in https://github.com/babashka/scittle): sci.nrepl's browser server. Editors
;; connect to the nREPL port; the evaluations are forwarded over a websocket to the page
;; that script/scittle-repl writes, which runs Scittle in a browser.
;;
;; Usage: bb script/scittle-nrepl-server.clj <nrepl-port> <websocket-port>
;; Run from the repository root, so bb.edn supplies sci.nrepl.

(ns scittle-nrepl-server
  (:require [sci.nrepl.browser-server :as bp]))

(defn -main [nrepl-port websocket-port]
  (bp/start! {:nrepl-port (parse-long nrepl-port)
              :websocket-port (parse-long websocket-port)})
  ;; start! returns once the servers are up; keep the process alive.
  @(promise))

(when (= *file* (System/getProperty "babashka.file")) (apply -main *command-line-args*))
