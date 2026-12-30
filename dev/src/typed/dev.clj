(ns typed.dev
  {:clojure.tools.namespace.repl/unload false}
  (:refer-clojure :exclude [requiring-resolve])
  (:require [clojure.repl :refer :all]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as test]
            [typed.clojure :as t]
            [typed.dev.helpers :as helpers]
            [typed.dev.parallel-test :as pt]
            [io.github.frenchy64.fully-satisfies.requiring-resolve :refer [requiring-resolve]]))

(defonce watchers (atom []))

(defn rin-ns [sym]
  (require sym)
  (in-ns sym))

(defn watch
  ([] (watch :checker))
  ([profile]
   (let [w ((requiring-resolve 'kaocha.watch/run)
            ((requiring-resolve 'kaocha.config/load-config)
             "tests.edn"
             (cond-> {}
               profile (assoc :profile profile))))]
     (when profile
       (println (str "Watching test profile " profile " in tests.edn")))
     (swap! watchers conj w)
     w)))

(defn stop-watchers []
  (mapv (fn [[_fut cancel-fn]]
          (cancel-fn))
        (first (reset-vals! watchers []))))

(defonce tracker (atom nil))

;;https://github.com/metosin/bat-test/blob/847b6bcaed754cfeadcc1b186e9c0eb162bc308c/src/metosin/bat_test/impl.clj
(defn load-only-loaded-ns
  [tracker]
  (update tracker :clojure.tools.namespace.track/load
          #(doall (filter (fn [nss]
                            (find-ns nss))
                          %))))

;; only refresh loaded namespaces
;;https://github.com/metosin/bat-test/blob/847b6bcaed754cfeadcc1b186e9c0eb162bc308c/src/metosin/bat_test/impl.clj
;;FIXME :clojure.tools.namespace.repl/unload is broken so this ns keeps losing its tracker
;;hack in finally clause to work around
(defn refresh []
  (let [watch-directories (filter
                            (fn [^String p]
                              ;; TODO generalize pattern, perhaps via deps.edn alias convention
                              ;; don't reload test resources
                              (not= "test-resources" (.getName (java.io.File. p))))
                            (into ((requiring-resolve 'typed.dev.merge-deps/src-paths))
                                  ((requiring-resolve 'typed.dev.merge-deps/test-paths))))
        _ (swap! tracker (fn [tracker]
                           (print (format "Scan directories: %s\n" (pr-str watch-directories)))
                           ((requiring-resolve 'clojure.tools.namespace.dir/scan-dirs)
                            (or tracker ((requiring-resolve 'clojure.tools.namespace.track/tracker)))
                            watch-directories)))
        changed-ns (:clojure.tools.namespace.track/load @tracker)]
    (swap! tracker load-only-loaded-ns)
    ;(print (format "Unload: %s\n" (pr-str (:clojure.tools.namespace.track/unload @tracker))))
    (print (format "Load: %s\n" (pr-str (:clojure.tools.namespace.track/load @tracker))))
    (swap! tracker (requiring-resolve 'clojure.tools.namespace.reload/track-reload))
    (try
      (when (:clojure.tools.namespace.reload/error @tracker)
        (print (format "Error reloading: %s\n" (name (:clojure.tools.namespace.reload/error-ns @tracker))))
        (throw (:clojure.tools.namespace.reload/error @tracker)))
      (catch java.io.FileNotFoundException e
        (print "Reseting tracker due to file not found exception, all namespaces will be reloaded next time.\n")
        (reset! tracker ((requiring-resolve 'clojure.tools.namespace.track/tracker)))
        (throw e))
      (finally
        (require 'typed.dev)))))

(defmacro d [& body]
  (require 'clj-java-decompiler.core)
  `(clj-java-decompiler.core/decompile ~@body))

;; Per-submodule test runners: (test-clj-checker), (test-clj-checker {:timeout-ms 60000}).
;; Test namespaces are the .clj/.cljc files under typed/<module>/test.
;; When yield points are compiled (-Dtyped.cljc.checker.utils.trace=true) the tests run
;; on the parallel runner, otherwise with clojure.test/run-tests.

(defn module-test-nses
  "Namespace symbols for the files under typed/<module>/test."
  [module]
  (let [root (.getCanonicalFile (io/file helpers/repo-root "typed" module "test"))
        root-path (.toPath root)]
    (->> (file-seq root)
         (filter #(.isFile ^java.io.File %))
         (filter #(re-find #"\.clj[cs]?$" (.getName ^java.io.File %)))
         (map (fn [^java.io.File f]
                (-> (str (.relativize root-path (.toPath (.getCanonicalFile f))))
                    (str/replace #"\.clj[cs]?$" "")
                    (str/replace "/" ".")
                    (str/replace "_" "-")
                    symbol)))
         distinct
         sort
         vec)))

(def ^:private module-test-skip-meta
  "Test metadata skipped when running from the repo root (as in tests.edn)."
  #{:typed/skip-from-repo-root})

(defn- run-sequential
  "Runs the test vars of `nses` one after another, skipping vars with any key in `skip`.
  Returns the summary counts."
  [nses skip]
  (let [vars     (->> nses
                      (mapcat #(vals (ns-interns %)))
                      (filter #(:test (meta %)))
                      (remove #(some (fn [k] (contains? (meta %) k)) skip))
                      (sort-by str))
        counters (ref {:test 0 :pass 0 :fail 0 :error 0})]
    (binding [test/*report-counters* counters]
      (doseq [v vars] (test/test-var v)))
    (let [s @counters]
      (printf "\nRan %d tests. %d pass, %d fail, %d error.\n"
              (:test s) (:pass s) (:fail s) (:error s))
      (flush)
      s)))

(defn run-module-tests
  "Requires and runs the tests of typed/<module>/test. Returns the summary.
  Tests marked :typed/skip-from-repo-root are not run.
  Options (parallel runner only):
    :timeout-ms  kill deadline per test (default 600000: checker tests are slow)."
  [module {:keys [timeout-ms] :or {timeout-ms 600000}}]
  (let [nses (module-test-nses module)]
    (doseq [n nses] (require n))
    (if (= "true" (System/getProperty "typed.cljc.checker.utils.trace"))
      (let [re (re-pattern (str "^(?:"
                                (str/join "|" (map #(java.util.regex.Pattern/quote (str %)) nses))
                                ")$"))]
        (pt/with-parked [summary (pt/run-tests-parallel re {:timeout-ms timeout-ms
                                                             :grace-ms 0
                                                             :skip-meta module-test-skip-meta})]
          (pt/resume-parked!)
          summary))
      (run-sequential nses module-test-skip-meta))))

(defmacro ^:private defmodule-test
  "Defines (test-<name>) running the tests of typed/<module>/test."
  [var-name module]
  `(defn ~var-name
     ~(str "Runs the tests of typed/" module "/test. See `run-module-tests`.")
     ([] (run-module-tests ~module {}))
     ([opts#] (run-module-tests ~module opts#))))

(defmodule-test test-clj-analyzer "clj.analyzer")
(defmodule-test test-cljc-analyzer "cljc.analyzer")
(defmodule-test test-clj-checker "clj.checker")
(defmodule-test test-clj-runtime "clj.runtime")
(defmodule-test test-clojure-lsp-start-nrepl "clojure.lsp.start.nrepl")
(defmodule-test test-lib-clojure "lib.clojure")
(defmodule-test test-lib-core-async "lib.core.async")
(defmodule-test test-lib-spec-alpha "lib.spec.alpha")
(defmodule-test test-malli "malli")
(defmodule-test test-scittle-analyzer "scittle.analyzer")
(defmodule-test test-scittle-checker "scittle.checker")
(defmodule-test test-scittle-runtime "scittle.runtime")
