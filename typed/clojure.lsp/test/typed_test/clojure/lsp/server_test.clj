(ns ^:typed.clojure typed-test.clojure.lsp.server-test
  (:require [clojure.java.io :as io]
            [typed.clojure :as t]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure.lsp :as lsp]
            [typed.clojure.lsp.protocol :as protocol]
            [typed.clojure.lsp.runner :as runner]
            [typed.clojure.lsp.server :as server])
  (:import [java.io StringReader StringWriter]))

(t/ann frame [t/Any :-> t/Str])
(defn- frame [msg]
  (let [w (StringWriter.)]
    (protocol/write-message w msg)
    (str w)))

(t/ann run-session [(t/Seqable t/Any) (t/Map t/Keyword t/Any) :-> (t/Vec (t/Map t/Keyword t/Any))])
(defn- run-session
  "Feeds messages to a server and returns the messages it wrote back, in order."
  [msgs opts]
  (let [out (StringWriter.)]
    (server/serve! (StringReader. (apply str (map frame msgs))) out opts)
    (loop [acc []
           in (StringReader. (str out))]
      (if-let [m (protocol/read-message in)]
        (recur (conj acc m) in)
        acc))))

(t/ann root t/Str)
(def ^:private root "/home/someone/proj")
(t/ann file-path t/Str)
(def ^:private file-path (str root "/src/foo.clj"))

(def ^:private initialize
  {:jsonrpc "2.0" :id 1 :method "initialize"
   :params {:rootUri (str "file://" root) :capabilities {}}})

(defn- stub-checker
  "A check-file stand-in that records the paths it was given and returns canned results."
  [result]
  (let [calls (atom (t/ann-form [] (t/Vec t/Any)))]
    {:calls calls
     :check-file (fn [path] (swap! calls conj path) result)}))

(deftest initialize-reports-capabilities
  (let [msgs [initialize {:jsonrpc "2.0" :id 2 :method "shutdown"} {:jsonrpc "2.0" :method "exit"}]
        [init-resp shutdown-resp] (run-session msgs {:check-file (fn [_] {:result :ok})})]
    (is (= 1 (:id init-resp)))
    (is (= "typedclojure" (get-in init-resp [:result :serverInfo :name])))
    (is (true? (get-in init-resp [:result :capabilities :textDocumentSync :openClose])))
    (is (= {:jsonrpc "2.0" :id 2 :result nil} shutdown-resp))))

(deftest unknown-request-gets-method-not-found
  (let [[_ resp] (run-session [initialize
                               {:jsonrpc "2.0" :id 7 :method "textDocument/hover" :params {}}
                               {:jsonrpc "2.0" :method "exit"}]
                              {:check-file (fn [_] {:result :ok})})]
    (is (= 7 (:id resp)))
    (is (= -32601 (get-in resp [:error :code])))))

(deftest did-open-publishes-type-errors-per-file
  (let [err {:message "Type mismatch"
             :form '(inc :a)
             :type-error :some
             :env {:line 3 :column 5 :file file-path}}
        {:keys [check-file calls]} (stub-checker {:result :type-errors :type-errors [err]})
        msgs (run-session [initialize
                           {:jsonrpc "2.0" :method "textDocument/didOpen"
                            :params {:textDocument {:uri (str "file://" file-path) :text ""}}}
                           {:jsonrpc "2.0" :method "exit"}]
                          {:check-file check-file})
        [diag] (t/tc-ignore (filter #(= "textDocument/publishDiagnostics" (:method %)) msgs))]
    (testing "the checker ran only on the opened file"
      (is (= [file-path] @calls)))
    (testing "diagnostics use a file URI and 0-indexed positions"
      (is (= (str "file://" file-path) (get-in diag [:params :uri])))
      (let [d (first (get-in diag [:params :diagnostics]))]
        (is (= "Type mismatch" (:message d)))
        (is (= {:start {:line 2 :character 4} :end {:line 2 :character (+ 4 (count "(inc :a)"))}}
               (:range d)))))))

(deftest clean-run-clears_previous_diagnostics
  (let [uri (str "file://" file-path)
        err {:message "x" :form 'a :type-error :t :env {:line 1 :column 1 :file file-path}}
        results (atom [{:result :type-errors :type-errors [err]} {:result :ok}])
        msgs (run-session [initialize
                           {:jsonrpc "2.0" :method "textDocument/didSave"
                            :params {:textDocument {:uri uri}}}
                           {:jsonrpc "2.0" :method "textDocument/didSave"
                            :params {:textDocument {:uri uri}}}
                           {:jsonrpc "2.0" :method "exit"}]
                          {:check-file (fn [_] (let [r @results] (swap! results rest) (first r)))})
        published (filter #(= "textDocument/publishDiagnostics" (:method %)) msgs)]
    (is (= [1 0] (map #(count (get-in % [:params :diagnostics])) published))
        "first save reports one error, second save clears it")
    (is (= [uri uri] (map #(get-in % [:params :uri]) published)))))

(deftest real-checker-smoke
  ;; Runs typed.clojure for real on one file with a type error. The bad-call namespace is
  ;; a static file in test-resources, which is on the test classpath.
  (let [rel  "typed_test/clojure/lsp/bad_call.clj"
        path (.getPath (io/resource rel))
        {:keys [result type-errors] :as res} (t/tc-ignore (runner/check-file path))]
    (is (= :type-errors result) (str "got " (pr-str (dissoc res :exception))))
    (is (seq type-errors))
    (is (str/ends-with? (get-in (first type-errors) [:env :file] "") rel))))

(deftest entry-point-start-serves-given-streams
  (let [out (StringWriter.)]
    (is (nil? (lsp/start! (StringReader. (frame {:jsonrpc "2.0" :method "exit"}))
                          out)))))
