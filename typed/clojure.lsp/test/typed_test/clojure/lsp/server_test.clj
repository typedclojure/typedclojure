(ns ^:typed.clojure typed-test.clojure.lsp.server-test
  (:require [clojure.java.io :as io]
            [typed.clojure :as t]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typed.clojure.lsp :as lsp]
            [typed.clojure.lsp.forms :as forms]
            [typed.clojure.lsp.protocol :as protocol]
            [typed.clojure.lsp.runner :as runner]
            [typed.clojure.lsp.server :as server])
  (:import [java.io PipedReader PipedWriter StringReader StringWriter]
           [java.util.concurrent CountDownLatch TimeUnit]))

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
    ;; The checks run in the background, so the first save's result may be superseded by the
    ;; second before it is published. Only the last publish is certain: it clears the error.
    (is (= 0 (count (get-in (last published) [:params :diagnostics])))
        "the second save clears the error")
    (is (= uri (get-in (last published) [:params :uri])))))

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

(defn- parse-messages [s]
  (loop [acc [] in (StringReader. s)]
    (if-let [m (protocol/read-message in)]
      (recur (conj acc m) in)
      acc)))

(defn- diagnostics-published
  "The diagnostics of each publishDiagnostics message, in order."
  [msgs]
  (map #(get-in % [:params :diagnostics])
       (filter #(= "textDocument/publishDiagnostics" (:method %)) msgs)))

(def ^:private edit-doc
  "(ns foo.bar)\n(defn good [x] x)\n\n(defn bad\n  [x]\n  (inc x))\n")

(defn- did-open [text]
  {:jsonrpc "2.0" :method "textDocument/didOpen"
   :params {:textDocument {:uri (str "file://" file-path) :text text}}})

(defn- did-change
  "Inserts text at the 0-based line and character."
  [line character text]
  {:jsonrpc "2.0" :method "textDocument/didChange"
   :params {:textDocument {:uri (str "file://" file-path) :version 2}
            :contentChanges [{:range {:start {:line line :character character}
                                      :end   {:line line :character character}}
                              :text text}]}})

(defn- bad-form-error
  "The error check-form reports for a (defn bad ...) form, at the form's own line."
  [form]
  {:message "Bad form" :form '(inc :a) :type-error :t
   :env {:line (:line (meta form)) :column 1}})

(deftest did-change-checks-the-edited-form-only
  (let [checked (atom [])
        check-form (fn [{:keys [form]}]
                     (swap! checked conj (second form))
                     (if (= 'bad (second form))
                       {:result :type-errors :type-errors [(bad-form-error form)]}
                       {:result :ok}))
        msgs (run-session [initialize
                           (did-open edit-doc)
                           (did-change 4 2 " ")
                           {:jsonrpc "2.0" :method "exit"}]
                          {:check-file (fn [_] {:result :ok})
                           :check-form check-form})
        [_ after-change] (diagnostics-published msgs)]
    (is (= ['bad] @checked) "only the form on the edited line is checked")
    (is (= 1 (count after-change)))
    (is (= 3 (get-in (first after-change) [:range :start :line]))
        "the diagnostic points at the 0-indexed line of the form")))

(deftest did-change-keeps-diagnostics-of-other-forms
  (let [check-form (fn [{:keys [form]}]
                     (if (= 'bad (second form))
                       {:result :type-errors :type-errors [(bad-form-error form)]}
                       {:result :ok}))
        msgs (run-session [initialize
                           (did-open edit-doc)
                           (did-change 4 2 " ")           ; bad: one error
                           (did-change 1 2 " ")           ; good: no error
                           {:jsonrpc "2.0" :method "exit"}]
                          {:check-file (fn [_] {:result :ok})
                           :check-form check-form})
        published (vec (diagnostics-published msgs))]
    (is (= 1 (count (last published)))
        "the checks may finish in either order, and the last publish still has bad's error")))

(deftest a-new-edit-cancels-the-running-check-of-the-same-form
  (let [started   (CountDownLatch. 1)
        interrupted (atom false)
        calls     (atom 0)
        check-form (fn [{:keys [form]}]
                     (let [n (swap! calls inc)]
                       (if (= 1 n)
                         ;; the first check blocks until it is cancelled
                         (do (.countDown started)
                             (try (Thread/sleep 10000)
                                  (catch InterruptedException e
                                    (reset! interrupted true)
                                    {:result :exception :exception e})))
                         {:result :type-errors :type-errors [(bad-form-error form)]})))
        out (StringWriter.)
        pw  (PipedWriter.)
        pr  (PipedReader. pw)
        send! (fn [m] (.write pw (str (frame m))) (.flush pw))
        feeder (Thread.
                 (fn []
                   (try
                     (send! initialize)
                     (send! (did-open edit-doc))
                     (send! (did-change 4 2 " "))
                     (.await started 10 TimeUnit/SECONDS)
                     (send! (did-change 4 3 " "))
                     (send! {:jsonrpc "2.0" :method "exit"})
                     (finally (.close pw)))))]
    (.start feeder)
    (server/serve! pr out {:check-file (fn [_] {:result :ok})
                           :check-form check-form})
    (.join feeder)
    (let [published (diagnostics-published (parse-messages (str out)))]
      (is @interrupted "the replaced check was interrupted")
      (is (= 1 (count (last published)))
          "the newer check's result is the last one published")
      (is (= 2 @calls)))))

(deftest real-checker-checks-one-form
  ;; The form is read from text, as the server does, so its errors point into that text.
  ;; With a pool, the checker runs subexpressions on it in parallel.
  (let [text "(ns foo.bar)\n\n(+ 1 \"oops\" (inc :a))\n"
        entry (last (:forms (forms/read-top-level-forms text)))]
    (doseq [pool [nil (java.util.concurrent.Executors/newVirtualThreadPerTaskExecutor)]]
      (let [res (t/tc-ignore (runner/check-form {:ns 'typed-test.clojure.lsp.bad-call :form (:form entry)
                                                 :check-threadpool pool}))]
        (is (= :type-errors (:result res)) (str "got " (pr-str (dissoc res :exception))))
        (is (= #{3} (set (map #(get-in % [:env :line]) (:type-errors res))))
            "the errors are at the form's line in the document")
        (when pool (.shutdown pool))))))

(deftest a-compile-error-is-reported-at-its-line
  ;; An unresolved symbol makes the checker throw, not report a type error. The compiler wraps
  ;; the cause and puts the position in :clojure.error/line. The editor must get a diagnostic
  ;; with the cause's message, on the line of the symbol.
  (let [e    (try (load-string "(ns typed-test.clojure.lsp.compile-error)\n\n(defn f [x]\n  (le x 1))\n")
                  nil
                  (catch Throwable t t))
        msgs (run-session [initialize
                           {:jsonrpc "2.0" :method "textDocument/didOpen"
                            :params {:textDocument {:uri (str "file://" file-path) :text ""}}}
                           {:jsonrpc "2.0" :method "exit"}]
                          {:check-file (fn [_] {:result :exception :exception e})})
        diags (for [m msgs
                    :when (= "textDocument/publishDiagnostics" (:method m))
                    d (get-in m [:params :diagnostics])]
                d)]
    (is (some? e) "the snippet does not compile")
    (is (some #(re-find #"Unable to resolve symbol: le" (:message %)) diags)
        (str "published: " (pr-str diags)))
    (is (some #(= 3 (get-in % [:range :start :line])) diags)
        "the diagnostic is on line 4 of the snippet, 0-indexed 3")))

(deftest a-slow-file-check-does-not-block-the-next-request
  ;; A whole-file check runs in the background, so a request sent after didOpen is answered
  ;; before the check's diagnostics are published.
  (let [msgs (run-session [initialize
                           {:jsonrpc "2.0" :method "textDocument/didOpen"
                            :params {:textDocument {:uri (str "file://" file-path) :text ""}}}
                           {:jsonrpc "2.0" :id 2 :method "shutdown"}
                           {:jsonrpc "2.0" :method "exit"}]
                          {:check-file (fn [_] (Thread/sleep 500) {:result :ok})})
        order (vec (map #(or (:method %) (:id %)) msgs))]
    (is (= [1 2 "textDocument/publishDiagnostics"] order)
        "the shutdown reply (id 2) comes before the check's diagnostics")))
