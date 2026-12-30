(ns typed.dev.ns-loader
  "Loads namespaces in parallel, one virtual thread per namespace.

  Every file load goes through `clojure.core/load`, which `load-namespaces`
  intercepts with `with-redefs` for the duration of the call:
  - Project files (typed., clojure.core.typed., typed-test.) load with no limit.
  - Other files load one at a time, using a semaphore. A thread that already
    holds the permit (a file loading a file) does not take it again, so nested
    requires cannot deadlock.
  - Each file path loads at most once per call. A second thread asking for a
    file that is loading waits for it, so records and protocols are not defined
    twice. A file that failed rethrows its error to later askers.

  `with-redefs` is global, so do not run two calls at once."
  (:require [clojure.java.io]
            [clojure.string :as str])
  (:import [java.io File PushbackReader]
           [java.util.concurrent CompletableFuture ConcurrentHashMap ExecutionException Semaphore]))

(def project-prefixes
  "Namespace prefixes that may load in parallel."
  ["typed." "clojure.core.typed." "typed-test."])

(defn project-ns?
  "True if the namespace name `ns-str` belongs to this project."
  [ns-str]
  (boolean (some #(str/starts-with? ns-str %) project-prefixes)))

(defn path->ns
  "The namespace name a classpath resource path loads, e.g. \"/typed_test/a/b.clj\" -> \"typed-test.a.b\"."
  [^String path]
  (-> path
      (str/replace #"^/" "")
      (str/replace #"\.clj[cs]?$" "")
      (str/replace "/" ".")
      (str/replace "_" "-")))

(defn load-namespaces
  "Requires each namespace in `nss` on its own virtual thread. Returns a map from
  namespace symbol to :ok or the Throwable it failed with.

  Options:
    :serial-permits  how many non-project files may load at once (default 1)"
  ([nss] (load-namespaces nss {}))
  ([nss {:keys [serial-permits join-timeout-ms trace bootstrap]
         :or {serial-permits 1 join-timeout-ms 300000 bootstrap ['typed.clojure]}}]
   ;; Some namespaces install global state that others use while they are compiled, and nothing
   ;; requires that state explicitly. Load these first, sequentially, as a plain load would.
   (doseq [n bootstrap] (require n))
   (let [original  clojure.core/load
         original-require clojure.core/require
         ;; Optional trace: an atom that receives [nanos thread event path] vectors.
         ev! (fn [event path]
               (when trace
                 (swap! trace conj [(System/nanoTime) (.getName (Thread/currentThread)) event path])))
         serial    (Semaphore. (int serial-permits))
         ;; Whether this thread holds the serial permit (set while a non-project file loads).
         holding   (ThreadLocal/withInitial (fn [] false))
         ;; path -> future completed with :ok or failed with the Throwable, for single-flight loading.
         in-flight (ConcurrentHashMap.)
         ;; Diagnostics for a stuck load: thread name -> path it is loading / waiting on.
         loading   (ConcurrentHashMap.)
         awaiting  (ConcurrentHashMap.)

         run-serially
         (fn [project? f]
           (if (or project? (.get holding))
             (f)
             (do (.acquire serial)
                 (.set holding true)
                 (try (f)
                      (finally
                        (.set holding false)
                        (.release serial))))))

         ;; Waiting for another file's load. A thread holding the permit gives it up while it
         ;; waits, so the file it waits on can take it. Otherwise two loads can wait on each other.
         await-load
         (fn [^String path ^CompletableFuture fut]
           (let [me (.getName (Thread/currentThread))]
             (.put awaiting me path)
             (ev! :await-start path)
             (try
               (if (.get holding)
                 (do (.set holding false)
                     (.release serial)
                     (try (.get fut)
                          (finally
                            (.acquire serial)
                            (.set holding true))))
                 (.get fut))
               (finally (.remove awaiting me) (ev! :await-end path)))))

         intercept
         (fn [& paths]
           (doseq [^String path paths]
             (let [project? (project-ns? (path->ns path))
                   fut      (CompletableFuture.)
                   existing (.putIfAbsent in-flight path fut)]
               (if existing
                 (try (await-load path existing)
                      (catch ExecutionException e (throw (.getCause e))))
                 (let [me (.getName (Thread/currentThread))]
                   (.put loading me path)
                   (ev! :load-start path)
                   (try
                     (run-serially project? #(original path))
                     (.complete fut :ok)
                     (ev! :load-ok path)
                     (catch Throwable t
                       (.completeExceptionally fut t)
                       (ev! :load-fail path)
                       (throw t))
                     (finally (.remove loading me))))))))

         ;; Clojure's ns macro marks a namespace loaded as soon as its ns form runs, before the
         ;; rest of the file. So a require of a file that another thread is still loading would
         ;; find it "loaded" and skip the load. Wait for any in-flight file named by a require first.
         lib-path (fn [lib]
                    (str "/" (-> (str lib) (str/replace "-" "_") (str/replace "." "/"))))
         lib-names
         (fn [args]
           (mapcat (fn [spec]
                     (cond
                       (symbol? spec) [spec]
                       (and (vector? spec) (symbol? (first spec))) [(first spec)]
                       (and (seq? spec) (symbol? (first spec)))
                       (map #(symbol (str (first spec) "." %))
                            (filter symbol? (rest spec)))
                       :else []))
                   (remove keyword? args)))

         require-wrapper
         (fn [& args]
           (doseq [lib (lib-names args)]
             (when-let [fut (.get in-flight (lib-path lib))]
               (when-not (.isDone ^CompletableFuture fut)
                 (await-load (lib-path lib) fut))))
           (apply original-require args))

         results (atom {})]
     ;; The threads start inside with-redefs, so every load they make is intercepted.
     (with-redefs [clojure.core/load intercept
                   clojure.core/require require-wrapper]
       (let [threads (doall
                       (for [ns nss]
                         (.start (.name (Thread/ofVirtual) (str ns))
                                 (reify Runnable
                                   (run [_]
                                     (let [r (try (require ns) :ok
                                                  (catch Throwable t t))]
                                       (swap! results assoc ns r)))))))]
         ;; Interrupting the caller interrupts the loads, so they unwind and release the permit.
         ;; A load that does not finish within join-timeout-ms is reported with what each
         ;; thread was doing, then interrupted.
         (let [stuck (fn []
                       (filterv (fn [^Thread t] (.isAlive t)) threads))]
           (try
             (doseq [^Thread t threads]
               (.join t (long join-timeout-ms))
               (when (.isAlive t)
                 (let [alive (stuck)]
                   (doseq [^Thread t alive] (.interrupt t))
                   (doseq [^Thread t alive] (.join t 5000))
                   (throw (ex-info "Parallel load timed out"
                                   {:timeout-ms join-timeout-ms
                                    :stuck (map #(.getName ^Thread %) alive)
                                    :loading (into {} loading)
                                    :awaiting (into {} awaiting)})))))
             (catch InterruptedException e
               (doseq [^Thread t threads] (.interrupt t))
               (doseq [^Thread t threads] (.join t))
               (throw e))))))
     @results)))

(defn ns-form
  "The `ns` form at the start of file `f`, read without evaluation, or nil.
  Reader conditionals are resolved for :clj. Returns nil if the file cannot be read."
  [^File f]
  (try
    (with-open [rdr (PushbackReader. (clojure.java.io/reader f))]
      (binding [*read-eval* false]
        (let [form (read {:eof nil :read-cond :allow :features #{:clj}} rdr)]
          (when (and (seq? form) (= 'ns (first form)))
            form))))
    (catch Exception _ nil)))

(defn- libspec-names
  "Namespace symbols named by a :require or :use argument list."
  [specs]
  (keep (fn [spec]
          (cond
            (symbol? spec) spec
            (and (vector? spec) (symbol? (first spec))) (first spec)
            :else nil))
        specs))

(defn ns-deps
  "Namespace symbols that the ns form in file `f` requires or uses."
  [f]
  (when-let [form (ns-form f)]
    (->> (drop 2 form)
         (filter #(and (seq? %) (#{:require :use} (first %))))
         (mapcat #(libspec-names (rest %)))
         distinct
         vec)))

(defn dependency-closure
  "All namespace symbols reachable from `roots` through :require/:use edges, where
  `index` maps a namespace symbol to the File that defines it. Namespaces not in
  `index` (such as clojure.core and third-party libraries) are left out.
  Returns a vector with the roots first, then the rest sorted."
  [roots index]
  (loop [todo (seq roots) seen (set roots)]
    (if-let [ns (first todo)]
      (let [new (->> (some-> (get index ns) ns-deps)
                     (filter #(and (contains? index %) (not (contains? seen %)))))]
        (recur (concat (rest todo) new) (into seen new)))
      (let [all (vec seen)]
        (into (vec (distinct roots))
              (sort (remove (set roots) all)))))))
