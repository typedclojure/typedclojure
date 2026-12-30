(ns user
  (:require ;[clojure.repl :refer :all]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as test]))

(ns-unmap *ns* 'requiring-resolve)
(require '[io.github.frenchy64.fully-satisfies.requiring-resolve :refer [requiring-resolve]])

;; The loader, the parallel runner and the helpers are resolved when first used, so that
;; starting the REPL (which loads this namespace) does not load them.
(defn- repo-root [] @(requiring-resolve 'typed.dev.helpers/repo-root))

(defn rin-ns [sym]
  (require sym)
  (in-ns sym))

(defmacro d [& body]
  (require 'clj-java-decompiler.core)
  `(clj-java-decompiler.core/decompile ~@body))

;; Per-submodule test runners: (test-clj-checker), (test-clj-checker {:timeout-ms 60000}).
;; Test namespaces are the .clj/.cljc files under typed/<module>/test.
;; When yield points are compiled (-Dtyped.cljc.checker.utils.trace=true) the tests run
;; on the parallel runner, otherwise with clojure.test/run-tests.

(defn- ns-file-entries
  "[namespace-symbol File] pairs for the .clj/.cljc files under directory `root`."
  [^java.io.File root]
  (let [root (.getCanonicalFile root)
        root-path (.toPath root)]
    (->> (file-seq root)
         (filter #(.isFile ^java.io.File %))
         (filter #(re-find #"\.clj[cs]?$" (.getName ^java.io.File %)))
         ;; typedclojure_config.clj files are never loaded by typed.dev.
         (remove #(= "typedclojure_config.clj" (.getName ^java.io.File %)))
         (map (fn [^java.io.File f]
                ;; The declared namespace name: a path cannot tell `__` from `--`, so read the ns form.
                [(or (some-> ((requiring-resolve 'typed.dev.ns-loader/ns-form) f) second symbol)
                     (-> (str (.relativize root-path (.toPath (.getCanonicalFile f))))
                         (str/replace #"\.clj[cs]?$" "")
                         (str/replace "/" ".")
                         (str/replace "_" "-")
                         symbol))
                 f]))
         (sort-by first))))

(defn- ns-symbols-under
  "Namespace symbols for the .clj/.cljc files under directory `root`."
  [^java.io.File root]
  (->> (ns-file-entries root) (map first) distinct vec))

(defn- source-index
  "Map from namespace symbol to its File, for every typed/<module>/src and typed/<module>/test."
  []
  (into {}
        (for [^java.io.File module-dir (.listFiles (io/file (repo-root) "typed"))
              :when (.isDirectory module-dir)
              sub ["src" "test"]
              :let [d (io/file module-dir sub)]
              :when (.isDirectory d)
              entry (ns-file-entries d)]
          entry)))

(defn module-test-nses
  "Namespace symbols for the files under typed/<module>/test."
  [module]
  (ns-symbols-under (io/file (repo-root) "typed" module "test")))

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

;; When true, test loading and the test runner use virtual threads. Off by default.
(defonce parallel-enabled (atom false))

(defn set-parallel!
  "Turns parallel loading and test running on or off. Returns the new setting."
  [enabled?]
  (reset! parallel-enabled (boolean enabled?)))

(defn- load-test-nses
  "Requires each namespace in `nses` and returns {ns :ok or Throwable}. Loads in parallel
  (with static dependencies preseeded by the caller) only when `parallel-enabled` is true."
  [nses]
  (if @parallel-enabled
    ((requiring-resolve 'typed.dev.ns-loader/load-namespaces) nses)
    (into {} (for [n nses]
               [n (try (require n) :ok (catch Throwable t t))]))))

(defn- preseed-nses
  "Namespaces to load for `roots`: their static dependency closure when parallel loading is
  on, otherwise just the roots (sequential require loads dependencies itself)."
  [roots]
  (shuffle ((requiring-resolve 'typed.dev.ns-loader/dependency-closure) roots (source-index))))

(defn run-test-nses
  "Loads the namespace symbols in `roots` (and their dependencies, in parallel when
  `parallel-enabled` is true), then runs their tests. Returns the summary.
  Tests marked :typed/skip-from-repo-root are not run. Throws if a namespace fails to load.
  Options:
    :label       name for the error message (default \"the given namespaces\")
    :timeout-ms  kill deadline per test, parallel runner only (default 600000)."
  ([roots] (run-test-nses roots {}))
  ([roots {:keys [label timeout-ms] :or {label "the given namespaces" timeout-ms 600000}}]
   (let [failed (into {} (remove #(= :ok (val %)))
                      (load-test-nses (preseed-nses roots)))]
     (when (seq failed)
       (throw (ex-info (str "Failed to load test namespaces of " label ": " (keys failed))
                       {:failed failed})))
     (if (and @parallel-enabled
              (= "true" (System/getProperty "typed.cljc.checker.utils.trace")))
       (let [re (re-pattern (str "^(?:"
                                 (str/join "|" (map #(java.util.regex.Pattern/quote (str %)) roots))
                                 ")$"))]
         (try
           (let [summary ((requiring-resolve 'typed.dev.parallel-test/run-tests-parallel)
                          re {:timeout-ms timeout-ms
                              :grace-ms 0
                              :skip-meta module-test-skip-meta})]
             ((requiring-resolve 'typed.dev.parallel-test/resume-parked!))
             summary)
           (finally
             ((requiring-resolve 'typed.dev.parallel-test/destroy-parked!)))))
       (run-sequential roots module-test-skip-meta)))))

(defn run-module-tests
  "Requires and runs the tests of typed/<module>/test. Returns the summary.
  Options: see `run-test-nses`."
  [module {:keys [timeout-ms] :or {timeout-ms 600000}}]
  (run-test-nses (module-test-nses module)
                 {:label module :timeout-ms timeout-ms}))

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

(defn load-module-tests
  "Loads the namespaces of typed/<module>/test, and their static dependencies (in parallel
  when `parallel-enabled` is true). Does not run any tests. Returns {:loaded n, :failed {ns throwable}}."
  [module]
  (let [results (load-test-nses (preseed-nses (module-test-nses module)))]
    {:loaded (count (filter #(= :ok (val %)) results))
     :failed (into {} (remove #(= :ok (val %))) results)}))

(defn load-nses
  "Loads namespace symbol `sym` and its static dependencies (in parallel when
  `parallel-enabled` is true). Does not run tests. Returns {:loaded n, :failed {ns throwable}}."
  [sym]
  (let [results (load-test-nses (preseed-nses [sym]))]
    {:loaded (count (filter #(= :ok (val %)) results))
     :failed (into {} (remove #(= :ok (val %))) results)}))

(defmacro ^:private defmodule-load
  "Defines (<var-name>) loading the tests of typed/<module>/test, without running them."
  [var-name module]
  `(defn ~var-name
     ~(str "Loads, without running, the tests of typed/" module "/test. See `load-module-tests`.")
     [] (load-module-tests ~module)))

(defmodule-load load-clj-analyzer-tests "clj.analyzer")
(defmodule-load load-cljc-analyzer-tests "cljc.analyzer")
(defmodule-load load-clj-checker-tests "clj.checker")
(defmodule-load load-clj-runtime-tests "clj.runtime")
(defmodule-load load-clojure-lsp-start-nrepl-tests "clojure.lsp.start.nrepl")
(defmodule-load load-lib-clojure-tests "lib.clojure")
(defmodule-load load-lib-core-async-tests "lib.core.async")
(defmodule-load load-lib-spec-alpha-tests "lib.spec.alpha")
(defmodule-load load-malli-tests "malli")
(defmodule-load load-scittle-analyzer-tests "scittle.analyzer")
(defmodule-load load-scittle-checker-tests "scittle.checker")
(defmodule-load load-scittle-runtime-tests "scittle.runtime")
