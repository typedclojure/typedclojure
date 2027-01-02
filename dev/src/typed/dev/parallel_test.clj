(ns typed.dev.parallel-test
  "A minimal parallel runner for clojure.test tests, with parking on timeout.

  Collects every var with :test metadata in the loaded namespaces whose
  name matches `ns-regex`, then runs each one on a virtual thread. At most
  `parallelism` tests run at once (default: available processors).

  Each test runs on its own inner virtual thread. When it has not finished
  after `timeout-ms` it is one of two things:
  - :parked, if it reached a typed yield point after its deadline. The thread
    stays parked (its permit is released). `resume-parked!` continues it;
    `destroy-parked!` (also run at the start of the next run and by `with-parked`)
    makes it throw and discards its results.
  - :killed, if it has not finished within `timeout-ms + grace-ms` and is not
    parked. It is interrupted and its results are discarded.

  Yield points are enabled globally for the duration of a run.

  Each test's output is buffered and printed as a block, so output from
  concurrent tests does not interleave. Runs must not overlap.

  Namespaces must already be loaded (e.g. via `require`) before running."
  (:require [clojure.test :as t]
            [typed.clj.runtime.yield :as yield])
  (:import [java.util.concurrent Callable Executors Future Semaphore]
           [java.io StringWriter]))

(set! *warn-on-reflection* true)

;; Tests parked by the last run: [{:var :thread :buf :counts :printed}]
;; :printed is how much of :buf was already emitted when the test parked.
(defonce ^:private parked-tests (atom []))

(defn- var-name [v]
  (symbol (str (ns-name (:ns (meta v)))) (str (:name (meta v)))))

(defn test-vars
  "Sorted seq of test vars in loaded namespaces whose name matches `ns-regex`."
  [ns-regex]
  (->> (all-ns)
       (filter #(re-find ns-regex (str (ns-name %))))
       (mapcat #(vals (ns-interns %)))
       (filter #(:test (meta %)))
       (sort-by (fn [v] [(str (ns-name (:ns (meta v)))) (str (:name (meta v)))]))))

(defn- emit!
  [out print-lk ^String s]
  (locking print-lk
    (when-not (empty? s)
      (binding [*out* out] (print s) (flush)))))

(defn- run-test-killable
  "Runs test var `v` on an inner virtual thread. Returns a map with
  :outcome (:done, :parked or :killed), :buf, :counts (a ref), :thread and :var."
  [v timeout-ms grace-ms]
  (let [buf    (StringWriter.)
        counts (ref {:test 0 :pass 0 :fail 0 :error 0})
        inner  (Thread/startVirtualThread
                 (reify Runnable
                   (run [_]
                     (binding [t/*report-counters* counts
                               *out* buf
                               t/*test-out* buf]
                       (yield/run-with-label (var-name v) (fn [] (t/test-var v)))))))]
    (.join inner (long (+ timeout-ms grace-ms)))
    (let [outcome (cond
                    (not (.isAlive inner)) :done
                    (contains? (yield/parked-threads) inner) :parked
                    :else :killed)]
      (case outcome
        :killed (do (.interrupt inner)
                    (.write buf (format "KILLED after %dms: test did not finish\n"
                                        (+ timeout-ms grace-ms))))
        :parked (.write buf (format "PARKED after %dms at a yield point\n" timeout-ms))
        nil)
      {:outcome outcome :buf buf :counts counts :thread inner :var v})))

(defn destroy-parked!
  "Destroys the tests parked by the last run. Each wakes, throws, and is discarded.
  Called automatically at the start of `run-tests-parallel` and by `with-parked`."
  []
  (let [ps (first (reset-vals! parked-tests []))]
    (when (seq ps)
      (yield/destroy!)
      (doseq [{:keys [thread var]} ps]
        (.join ^Thread thread 1000)
        (println (format "DESTROYED parked test %s" (var-name var))))
      nil)))

(defn resume-parked!
  "Resumes the tests parked by the last run and waits up to `timeout-ms` (default 5000)
  for each. Returns a summary of the resumed tests, with :resumed and :killed counts.
  A resumed test still running after the wait is interrupted and reported as killed."
  ([] (resume-parked! {}))
  ([{:keys [timeout-ms] :or {timeout-ms 5000}}]
   (let [ps       (first (reset-vals! parked-tests []))
         counters (ref {:test 0 :pass 0 :fail 0 :error 0})
         killed   (atom 0)
         out      *out*
         print-lk (Object.)]
     (when (seq ps)
       (yield/enable!)
       (try
         (yield/resume!)
         (doseq [{:keys [thread buf counts printed]} ps]
           (.join ^Thread thread (long timeout-ms))
           (if (.isAlive ^Thread thread)
             (do (.interrupt ^Thread thread)
                 (swap! killed inc)
                 (.write ^StringWriter buf "KILLED after resume: still running\n"))
             (dosync (alter counters #(merge-with + % @counts))))
           (emit! out print-lk (subs (str buf) printed)))
         (finally (yield/disable!))))
     (let [summary (merge @counters
                          {:resumed (count ps) :killed @killed})]
       (assoc summary :ok? (and (zero? (:fail summary))
                                (zero? (:error summary))
                                (zero? @killed)))))))

(defn run-tests-parallel
  "Runs the tests matching `ns-regex` in parallel. Returns a summary map
  `{:test :pass :fail :error :done :parked :killed :parked-vars :ok?}`.
  Tests parked by this run are left parked for `resume-parked!`.

  Options:
    :parallelism  max tests running at once (default: available processors)
    :timeout-ms   per-test deadline and park point (default 100)
    :grace-ms     extra time a non-parking test gets before being killed (default 50)
    :skip-meta    set of metadata keys; tests carrying any of them are not run (default #{})"
  ([] (run-tests-parallel #".*test.*"))
  ([ns-regex] (run-tests-parallel ns-regex {}))
  ([ns-regex {:keys [parallelism timeout-ms grace-ms skip-meta]
              :or {parallelism (.availableProcessors (Runtime/getRuntime))
                   timeout-ms 100
                   grace-ms 50
                   skip-meta #{}}}]
   (destroy-parked!)
   (let [vars      (remove #(some (fn [k] (contains? (meta %) k)) skip-meta)
                           (test-vars ns-regex))
         sem       (Semaphore. (int parallelism))
         print-lk  (Object.)
         out       *out*
         counters  (ref {:test 0 :pass 0 :fail 0 :error 0})
         outcomes  (atom {:killed 0 :done 0 :parked 0})
         run-one
         (fn [v]
           (.acquire sem)
           (try
             (let [{:keys [outcome buf counts thread]} (run-test-killable v timeout-ms grace-ms)]
               (swap! outcomes update outcome inc)
               (case outcome
                 :done   (dosync (alter counters #(merge-with + % @counts)))
                 :parked (swap! parked-tests conj {:var v :thread thread :buf buf :counts counts
                                                     :printed (count (str buf))})
                 :killed nil)
               (emit! out print-lk (str buf)))
             (finally (.release sem)))
           nil)]
     (yield/begin-run!)
     (yield/enable!)
     (try
       (with-open [ex (Executors/newVirtualThreadPerTaskExecutor)]
         (let [futures (doall
                         (for [v vars]
                           (.submit ex ^Callable (reify Callable
                                                   (call [_] (run-one v))))))]
           (doseq [^Future f futures] (.get f))))
       (finally (yield/disable!)))
     (let [{:keys [killed parked]} @outcomes
           parked-vars (mapv (comp var-name :var) @parked-tests)
           summary (merge @counters
                          @outcomes
                          {:parked-vars parked-vars
                           :ok? (and (zero? (:fail @counters))
                                     (zero? (:error @counters))
                                     (zero? killed)
                                     (zero? parked))})]
       (binding [*out* out]
         (printf "\nParallel run: %d vars across %d threads (timeout %dms). %d tests, %d pass, %d fail, %d error, %d parked, %d killed.\n"
                 (count vars) parallelism timeout-ms (:test summary) (:pass summary)
                 (:fail summary) (:error summary) parked killed)
         (flush))
       summary))))

(defmacro with-parked
  "Binds `sym` to the summary of `run-form` (a `run-tests-parallel` call), runs body,
  then destroys any tests still parked, whether or not body throws.

  (with-parked [summary (run-tests-parallel #\"^my\\.ns\")]
    (resume-parked!))"
  [[sym run-form] & body]
  `(try
     (let [~sym ~run-form]
       ~@body)
     (finally
       (typed.dev.parallel-test/destroy-parked!))))
