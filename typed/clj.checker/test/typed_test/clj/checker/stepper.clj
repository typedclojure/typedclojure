(ns ^:typed.clojure typed-test.clj.checker.stepper
  "A stepper over the type checker, built on the yield registry.

  One step is one yield point in `check-expr`. The overseer (this test) drives a type
  check running on a virtual thread:

  - `start!` begins the check. The thread parks at its first step point, before doing
    any type checking.
  - `step!` resumes it for one step. The overseer first sends the thread a message,
    {:timeout-ms 0 :at-snapshot true}, so that its next step point parks. Then it calls
    `resume!`. The thread runs to that step point, records a snapshot there (the form,
    the expected type and the lexical type env) in its registry entry, and parks.
  - `snapshot` reads the thread's registry entry, so the overseer sees the snapshot
    without touching the thread.
  - Nothing runs between steps. A parked thread stays parked until stepped or destroyed.
  - `with-run` destroys every thread still parked when its body ends, whether or not the
    body throws.

  Yield points are global. Each test enables them for its body and disables them after,
  so this namespace is skipped by the parallel runner (`:typed/serial`).

  See notes/parking-vthreads.md for the design."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typed.clj.checker :as checker]
            [typed.clj.checker.parse-unparse :as prs]
            [typed.clj.checker.test-utils :as tu]
            [typed.clj.runtime.yield :as yield]
            [typed.clj.checker.subtype :as-alias sub]
            [typed.clj.checker.check :as-alias check])
  (:import [java.util.concurrent CancellationException]))

(set! *warn-on-reflection* true)

(def this-ns (ns-name *ns*))

(defn- clj-opts
  "The test-utils opts, with the parse and unparse namespaces set to this-ns."
  []
  (-> (tu/clj-opts)
      (assoc ::prs/parse-type-in-ns this-ns)
      (prs/with-unparse-ns this-ns)))

(def ^:private wait-ms
  "How long the overseer waits for a thread to reach its next step point or end."
  5000)

(defmacro with-run
  "Enables yield points for the body. Afterwards destroys every thread still parked,
  disables yield points and resets the registry."
  [& body]
  `(do
     (yield/begin-run!)
     (yield/enable!)
     (try
       (do ~@body)
       (finally
         (yield/destroy!)
         (yield/disable!)
         (yield/begin-run!)))))

(defmacro with-events
  "Like with-run, but enables only `events`: a set of event keywords, or :all."
  [events & body]
  `(do
     (yield/begin-run!)
     (yield/enable! ~events)
     (try
       (do ~@body)
       (finally
         (yield/destroy!)
         (yield/disable!)
         (yield/begin-run!)))))

(defn- entry-of
  "The registry entry of the stepper's thread, or nil if it has ended."
  [{:keys [^Thread thread]}]
  (let [tid (.threadId thread)]
    (some #(when (= tid (:thread-id %)) %) (yield/thread-states))))

(defn- settle!
  "Waits until the stepper's thread is parked at a step point past yield count `after`,
  or has ended, or `wait-ms` has passed. Returns :parked, :done or :timeout."
  [{:keys [^Thread thread] :as s} after]
  (let [limit (+ (System/currentTimeMillis) wait-ms)]
    (loop []
      (let [e (entry-of s)]
        (cond
          (and e (= :parked (:state e)) (> (:yields e) after)) :parked
          (not (.isAlive thread)) :done
          (> (System/currentTimeMillis) limit) :timeout
          :else (do (Thread/sleep 1) (recur)))))))

(defn start!
  "Starts type checking `form` on a virtual thread with check-form-info options `opts`
  (for example {:expected 'Long :type-provided? true}). Waits for the thread to park at
  its first step point. Returns a stepper. Its :status atom holds :parked, :done or :timeout."
  [form opts]
  (let [outcome (volatile! nil)
        thread  (Thread/startVirtualThread
                  (reify Runnable
                    (run [_]
                      (vreset! outcome
                               (try (checker/check-form-info form (assoc opts ::yield/timeout-ms 0))
                                    (catch Throwable e e))))))
        s {:thread thread :outcome outcome :status (atom nil) :id (atom nil)}]
    (reset! (:status s) (settle! s 0))
    (reset! (:id s) (:id (entry-of s)))
    s))

(defn snapshot
  "The registry's view of the stepper's thread: :state, :yields (step points reached so far)
  and :snapshot (the :form, :expected and :lexical-env recorded at the last step point).
  Nil once the thread has ended."
  [s]
  (when-let [e (entry-of s)]
    (select-keys e [:state :yields :snapshot])))

(defn step!
  "Resumes the stepper's thread for one step. The thread runs to its next step point and
  parks there. Returns the new status: :parked, :done or :timeout."
  [s]
  (let [e (entry-of s)]
    (reset! (:status s)
            (if (and e (= :parked (:state e)))
              (do (reset! (:id s) (:id e))
                  (yield/send! (:id e) {:timeout-ms 0 :at-snapshot true})
                  (yield/resume!)
                  (settle! s (:yields e)))
              :done))))

(defn run-to-end!
  "Steps `s` until its thread ends (or a step times out). Returns the snapshot at each
  step point, in order."
  [s]
  (loop [seen []]
    (if (= :parked @(:status s))
      (let [seen (conj seen (:snapshot (snapshot s)))]
        (step! s)
        (recur seen))
      seen)))

(defn outcome
  "The value check-form-info returned on the stepper's thread, or the Throwable it threw."
  [s]
  @(:outcome s))

(defn- join!
  [{:keys [^Thread thread]}]
  (.join thread (long wait-ms))
  (not (.isAlive thread)))

(defn- kind
  "The simple class name of a value, or nil."
  [x]
  (when (some? x) (.getSimpleName ^Class (class x))))

(defn log-events
  "Checks each of `forms`, each on its own stepper thread, all under one ::yield/test-id
  (merged into `opts`), with only the event keywords in `events` enabled. Every enabled
  event fired on those threads is logged to that test.
  Returns {:calls the logged events in order, :rets the :ret of each check}."
  [forms opts events]
  (let [test-id (random-uuid)
        opts    (assoc opts ::yield/test-id test-id)
        rets    (volatile! [])
        calls   (with-events events
                  (doseq [form forms]
                    (let [s (start! form opts)]
                      (run-to-end! s)
                      (when-not (= :done @(:status s))
                        (throw (ex-info "stepper did not finish"
                                        {:form form :status @(:status s)})))
                      (vswap! rets conj (:ret (outcome s)))))
                  ;; read inside with-events: its end clears the test logs
                  (yield/test-log test-id))]
    {:calls calls :rets @rets}))

(defn subtype-a-calls
  "log-events with only the subtypeA* event enabled."
  [forms opts]
  (log-events forms opts #{::sub/subtypeA*}))

(defn- summary
  "What a logged event says, without the types themselves: its event and the kinds of
  its :s and :t snapshot entries."
  [{:keys [event snapshot]}]
  [event (kind (:s snapshot)) (kind (:t snapshot))])

(defn- at-form
  "The first snapshot taken at a step point whose form is `form`."
  [snaps form]
  (some #(when (= form (:form %)) %) snaps))

(deftest ^:typed/serial stepping-agrees-with-a-sequential-check
  (let [form '(let [stepper-x 1] (+ stepper-x 2))
        sequential (:ret (checker/check-form-info form {}))]
    (with-run
      (testing "the stepped check returns what a sequential check returns"
        (let [s (start! form {})
              snaps (run-to-end! s)]
          (is (= :done @(:status s)))
          (is (join! s))
          (is (= sequential (:ret (outcome s))))
          (testing "the first step point is the whole form"
            (is (= form (:form (first snaps)))))
          (testing "later step points are sub-forms of it"
            (is (some? (at-form snaps '(+ stepper-x 2)))))
          (testing "a finished thread leaves the registry"
            (is (nil? (snapshot s)))))))))

(deftest ^:typed/serial snapshot-shows-the-lexical-type-env
  (with-run
    (let [s (start! '(let [stepper-x 1] (+ stepper-x 2)) {})
          snap (at-form (run-to-end! s) '(+ stepper-x 2))
          locals (keys (get-in snap [:lexical-env :l]))]
      (testing "the body of the let sees the local bound by the let"
        (is (some #(str/starts-with? (str %) "stepper-x") locals))))))

(defn expansion-sequence
  "Checks `form` one step at a time, with yield points enabled for the duration, and
  returns the form at each step point, in order. Throws if the check does not finish
  (the stepper timed out), so a test fails rather than asserting a partial sequence."
  ([form] (expansion-sequence form {}))
  ([form opts]
   (with-run
     (let [s (start! form opts)
           snaps (run-to-end! s)]
       (when-not (= :done @(:status s))
         (throw (ex-info "stepper did not finish" {:form form :status @(:status s)})))
       (mapv :form snaps)))))

(deftest ^:typed/serial records-the-expansion-sequence
  (is (= [;; the macro form itself
          '(when stepper-y (+ stepper-y 1))
          ;; its expansion
          '(if stepper-y (do (+ stepper-y 1)))
          ;; checked again, as the same expansion
          '(if stepper-y (do (+ stepper-y 1)))
          ;; then the local is checked twice, once per check-expr entry
          'stepper-y
          'stepper-y]
         (expansion-sequence '(when stepper-y (+ stepper-y 1))))))

(deftest ^:typed/serial snapshot-shows-the-expected-type
  (with-run
    (let [s (start! '(+ 1 2) {:expected 'Long :type-provided? true})
          top (first (run-to-end! s))]
      (testing "the expected type of the whole form is the one the overseer passed"
        (is (= '(+ 1 2) (:form top)))
        (is (= 'Long (prs/unparse-type (:t (:expected top)) (clj-opts))))))))

(deftest ^:typed/serial parked-thread-does-not-run-until-stepped
  (with-run
    (let [s (start! '(+ 1 2) {})
          before (snapshot s)]
      (Thread/sleep 100)
      (testing "nothing happens between steps"
        (is (= :parked @(:status s)))
        (is (= before (snapshot s))))
      (testing "one step moves the thread to its next step point"
        (is (= :parked (step! s)))
        (is (< (:yields before) (:yields (snapshot s))))))))

(deftest ^:typed/serial destroy-ends-a-parked-thread
  (with-run
    (let [s (start! '(+ 1 2) {})]
      (is (= :parked @(:status s)))
      (yield/destroy!)
      (is (join! s))
      (testing "the thread ends with a cancellation, not a result"
        (is (instance? CancellationException (outcome s))))
      (testing "its registry entry is gone"
        (is (nil? (entry-of s)))))))

(deftest ^:typed/serial subtype-a-calls-are-recorded-in-the-registry
  (let [form '(let [stepper-z 1] stepper-z)
        opts {:expected 'Long :type-provided? true}
        sequential (:ret (checker/check-form-info form opts))
        {:keys [calls rets]} (subtype-a-calls [form] opts)]
    (testing "each subtypeA* call is logged, with its types as the snapshot"
      (is (seq calls))
      (is (every? #(= ::sub/subtypeA* (:event %)) calls))
      (is (every? #(and (contains? (:snapshot %) :s) (contains? (:snapshot %) :t)) calls)))
    (testing "the yield point does not change the result"
      (is (= [sequential] rets)))))

(deftest ^:typed/serial only-enabled-events-are-logged
  (let [form '(let [stepper-z 1] stepper-z)
        opts {:expected 'Long :type-provided? true}
        {:keys [calls]} (log-events [form] opts #{::check/check-expr})]
    (testing "check-expr events are logged"
      (is (seq calls))
      (is (every? #(= ::check/check-expr (:event %)) calls)))
    (testing "subtypeA* events, which are not enabled, are not"
      (is (not-any? #(= ::sub/subtypeA* (:event %)) calls)))))

(deftest ^:typed/serial subtype-calls-from-every-thread-reach-the-test
  (let [forms ['(let [stepper-z 1] stepper-z) '(+ 1 2) '(if true 1 2)]
        opts {:expected 'Long :type-provided? true}
        per-form (mapcat #(:calls (subtype-a-calls [%] opts)) forms)
        {:keys [calls rets]} (subtype-a-calls forms opts)]
    (testing "the calls from all threads are logged to the one test"
      (is (= (frequencies (map summary per-form)) (frequencies (map summary calls)))))
    (testing "each form still gets its own result"
      (is (= 3 (count rets))))))
