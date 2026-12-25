(ns typed-test.lsp.server-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typed.lsp :as lsp]
            [typed.lsp.protocol :as protocol]
            [typed.lsp.runner :as runner]
            [typed.lsp.server :as server])
  (:import [java.io StringReader StringWriter]))

(defn- frame [msg]
  (let [w (StringWriter.)]
    (protocol/write-message w msg)
    (str w)))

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

(def ^:private root "/home/someone/proj")
(def ^:private file-path (str root "/src/foo.clj"))

(def ^:private initialize
  {:jsonrpc "2.0" :id 1 :method "initialize"
   :params {:rootUri (str "file://" root) :capabilities {}}})

(defn- stub-checker
  "A check-dirs stand-in that records the dirs it was given and returns canned results."
  [result]
  (let [calls (atom [])]
    {:calls calls
     :check-dirs (fn [dirs] (swap! calls conj dirs) result)}))

(deftest initialize-reports-capabilities
  (let [msgs [initialize {:jsonrpc "2.0" :id 2 :method "shutdown"} {:jsonrpc "2.0" :method "exit"}]
        [init-resp shutdown-resp] (run-session msgs {:check-dirs (fn [_] {:result :ok})})]
    (is (= 1 (:id init-resp)))
    (is (= "typedclojure" (get-in init-resp [:result :serverInfo :name])))
    (is (true? (get-in init-resp [:result :capabilities :textDocumentSync :openClose])))
    (is (= {:jsonrpc "2.0" :id 2 :result nil} shutdown-resp))))

(deftest unknown-request-gets-method-not-found
  (let [[_ resp] (run-session [initialize
                               {:jsonrpc "2.0" :id 7 :method "textDocument/hover" :params {}}
                               {:jsonrpc "2.0" :method "exit"}]
                              {:check-dirs (fn [_] {:result :ok})})]
    (is (= 7 (:id resp)))
    (is (= -32601 (get-in resp [:error :code])))))

(deftest did-open-publishes-type-errors-per-file
  (let [err {:message "Type mismatch"
             :form '(inc :a)
             :type-error :some
             :env {:line 3 :column 5 :file file-path}}
        {:keys [check-dirs calls]} (stub-checker {:result :type-errors :type-errors [err]})
        msgs (run-session [initialize
                           {:jsonrpc "2.0" :method "textDocument/didOpen"
                            :params {:textDocument {:uri (str "file://" file-path) :text ""}}}
                           {:jsonrpc "2.0" :method "exit"}]
                          {:check-dirs check-dirs})
        [diag] (filter #(= "textDocument/publishDiagnostics" (:method %)) msgs)]
    (testing "the checker ran on classpath dirs under the root"
      (is (= 1 (count @calls)))
      (is (every? #(str/starts-with? % root) (first @calls))))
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
                          {:check-dirs (fn [_] (let [r @results] (swap! results rest) (first r)))})
        published (filter #(= "textDocument/publishDiagnostics" (:method %)) msgs)]
    (is (= [1 0] (map #(count (get-in % [:params :diagnostics])) published))
        "first save reports one error, second save clears it")
    (is (= [uri uri] (map #(get-in % [:params :uri]) published)))))

(deftest real-checker-smoke
  ;; Runs typed.clojure for real on a directory with a type error. Needs the typed.clojure
  ;; namespaces on the classpath. The directory is passed explicitly, because the server
  ;; only checks classpath directories under the project root.
  (let [dir    (.toFile (java.nio.file.Files/createTempDirectory
                         "typed-lsp-smoke" (make-array java.nio.file.attribute.FileAttribute 0)))
        ;; A fresh namespace per run: a namespace loaded by an earlier run stays loaded.
        ns-sym (str "lspsmoke_" (str/replace (str (random-uuid)) "-" "_"))
        f      (java.io.File. dir (str ns-sym ".clj"))]
    ;; The bad call sits in a function that is never invoked: a top-level bad call would
    ;; fail at load time, before the checker reports it.
    (spit f (str "(ns ^:typed.clojure " ns-sym " (:require [typed.clojure :as t]))\n"
                 "(t/ann add1 [t/Int :-> t/Int])\n"
                 "(defn add1 [x] (inc x))\n"
                 "(defn bad [] (add1 :not-an-int))\n"))
    ;; check-dir-clj finds namespaces through the classpath, so the directory must be on it.
    (add-classpath (str "file://" (.getCanonicalPath dir) "/"))
    (let [{:keys [result type-errors]} (runner/check-dirs [(.getCanonicalPath dir)])]
      (is (= :type-errors result) (str "got " (pr-str (dissoc (runner/check-dirs []) :exception))))
      (is (seq type-errors))
      (is (str/ends-with? (get-in (first type-errors) [:env :file] "") (str ns-sym ".clj"))))))

(deftest entry-point-start-serves-given-streams
  (let [out (StringWriter.)]
    (is (nil? (lsp/start! (StringReader. (frame {:jsonrpc "2.0" :method "exit"}))
                          out)))))
