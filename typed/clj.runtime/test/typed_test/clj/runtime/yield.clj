(ns ^:typed.clojure typed-test.clj.runtime.yield
  (:require [clojure.test :refer [deftest is]]
            [typed.clj.runtime.yield :as yield]))

;; Each test makes its own instance, so no test sees another test's switch, phase or parked threads.

(defn- expired-opts
  "Opts whose deadline passed 1ms ago."
  [{:keys [with-timeout]}]
  (with-timeout {} -1))

(defn- wait-until
  "Polls `pred` for up to 5s. Returns its final value."
  [pred]
  (let [limit (+ (System/currentTimeMillis) 5000)]
    (loop []
      (if (or (pred) (> (System/currentTimeMillis) limit))
        (pred)
        (do (Thread/sleep 5) (recur))))))

(defn- run-in-vthread
  "Runs `(yield-point* opts ::test-event)` on a virtual thread. Returns [thread result-volatile].
  The result is ::pending until the thread finishes, then :ok or the Throwable."
  [yield-point* opts]
  (let [result (volatile! ::pending)
        t (Thread/startVirtualThread
            (reify Runnable
              (run [_]
                (try (yield-point* opts ::test-event)
                     (vreset! result :ok)
                     (catch Throwable e
                       (vreset! result e))))))]
    [t result]))

(deftest yield-point-is-a-macro
  (is (:macro (meta #'yield/yield-point))))

(deftest yield-point-macro-expansion-follows-trace-property
  (let [expansion (macroexpand-1 '(typed.clj.runtime.yield/yield-point {} ::test-event))]
    (if (= "true" (System/getProperty "typed.cljc.checker.utils.trace"))
      (is (= 'typed.clj.runtime.yield/yield-point* (first expansion)))
      (is (nil? expansion)))))

(deftest disabled-yield-point-is-a-noop
  (let [y (yield/make-instance)]
    (is (nil? ((:yield-point* y) (expired-opts y) ::test-event)))))

(deftest enabled-yield-point-without-deadline-does-not-throw
  (let [{:keys [enable! yield-point*]} (yield/make-instance)]
    (enable!)
    (is (nil? (yield-point* {} ::test-event)))))

(deftest expired-deadline-parks-until-resumed
  (let [{:keys [enable! resume! parked-threads yield-point*] :as y} (yield/make-instance)]
    (enable!)
    (let [[t result] (run-in-vthread yield-point* (expired-opts y))]
      (is (wait-until #(contains? (parked-threads) t)) "thread should park")
      (is (= ::pending @result) "a parked thread has not finished")
      (resume!)
      (.join ^Thread t 5000)
      (is (= :ok @result))
      (is (not (contains? (parked-threads) t)) "a resumed thread is no longer parked"))))

(deftest destroy-wakes-parked-thread-with-cancellation
  (let [{:keys [enable! destroy! parked-threads yield-point*] :as y} (yield/make-instance)]
    (enable!)
    (let [[t result] (run-in-vthread yield-point* (expired-opts y))]
      (is (wait-until #(contains? (parked-threads) t)))
      (destroy!)
      (.join ^Thread t 5000)
      (is (instance? java.util.concurrent.CancellationException @result)))))

(deftest destroyed-run-throws-even-without-deadline
  (let [{:keys [enable! destroy! yield-point*]} (yield/make-instance)]
    (enable!)
    (destroy!)
    (is (instance? java.util.concurrent.CancellationException
                   (try (yield-point* {} ::test-event) (catch Throwable e e))))))

(deftest resumed-run-ignores-expired-deadline
  (let [{:keys [enable! resume! yield-point*] :as y} (yield/make-instance)]
    (enable!)
    (resume!)
    (is (nil? (yield-point* (expired-opts y) ::test-event)))))

(deftest begin-run-clears-destroyed-phase
  ;; After begin-run!, an expired deadline parks again instead of throwing. The park runs on a
  ;; virtual thread, since parking on the test thread would never return.
  (let [{:keys [enable! destroy! begin-run! resume! parked-threads yield-point*] :as y}
        (yield/make-instance)]
    (enable!)
    (destroy!)
    (begin-run!)
    (let [[t result] (run-in-vthread yield-point* (expired-opts y))]
      (is (wait-until #(contains? (parked-threads) t)) "thread should park in the new run")
      (resume!)
      (.join ^Thread t 5000)
      (is (= :ok @result)))))

(deftest disable-stops-parking
  (let [{:keys [enable! disable! yield-point*] :as y} (yield/make-instance)]
    (enable!)
    (disable!)
    (is (nil? (yield-point* (expired-opts y) ::test-event)))))

(deftest instances-do-not-share-state
  (let [a (yield/make-instance)
        b (yield/make-instance)]
    ((:enable! a))
    (is (= :all @(get-in a [:state :enabled])))
    (is (nil? @(get-in b [:state :enabled])))
    ((:destroy! a))
    (is (= :destroyed @(get-in a [:state :phase])))
    (is (= :run @(get-in b [:state :phase])))))

(deftest start-sets-deadline-only-when-timeout-given-and-unset
  (let [{:keys [start]} (yield/make-instance)]
    (is (= {} (dissoc (start {} nil) ::yield/thread-id)))
    (is (contains? (start {} 100) ::yield/deadline))
    (is (= {::yield/deadline 5}
           (dissoc (start {::yield/deadline 5} 100) ::yield/thread-id)))))

(deftest timeout-exception-recognises-yield-exceptions
  (let [{:keys [timeout-exception?]} (yield/make-instance)]
    (is (true? (timeout-exception? (java.util.concurrent.TimeoutException.))))
    (is (true? (timeout-exception? (java.util.concurrent.CancellationException.))))
    (is (true? (timeout-exception?
                 (ex-info "wrapped" {} (java.util.concurrent.TimeoutException.)))))
    (is (false? (timeout-exception? (ex-info "other" {}))))
    (is (false? (timeout-exception? nil)))))

(deftest start-assigns-a-uuid-to-every-thread-of-execution
  (let [{:keys [start]} (yield/make-instance)
        a (start {} nil)
        b (start {} nil)]
    (is (uuid? (::yield/thread-id a)))
    (is (not= (::yield/thread-id a) (::yield/thread-id b)))
    (is (= (::yield/thread-id a) (::yield/thread-id (start a nil)))
        "start keeps an existing id")))

(deftest registry-records-running-threads-only-while-enabled
  (let [{:keys [enable! start thread-states]} (yield/make-instance)]
    (start {::yield/label "off"} nil)
    (is (empty? (thread-states)) "nothing is registered while the switch is off")
    (enable!)
    (let [opts (start {::yield/label "on"} nil)
          [entry :as states] (thread-states)]
      (is (= 1 (count states)))
      (is (= (::yield/thread-id opts) (:id entry)))
      (is (= :running (:state entry)))
      (is (= "on" (:form entry))))))

(deftest finish-forgets-the-thread
  (let [{:keys [enable! start finish thread-states]} (yield/make-instance)]
    (enable!)
    (let [opts (start {} nil)]
      (is (= 1 (count (thread-states))))
      (finish opts)
      (is (empty? (thread-states))))))

(deftest parked-thread-is-visible-and-resume-restores-running
  (let [{:keys [enable! start finish resume! thread-states parked-threads yield-point*]} (yield/make-instance)]
    (enable!)
    (let [opts (start {::yield/label "parked"} -1)
          [t result] (run-in-vthread yield-point* opts)]
      (is (wait-until #(contains? (parked-threads) t)))
      (is (= :parked (:state (first (thread-states)))) "a parked thread is reported as parked")
      (resume!)
      (.join ^Thread t 5000)
      (is (= :ok @result))
      (is (= :running (:state (first (thread-states)))) "the entry is back to running")
      (finish opts)
      (is (empty? (thread-states))))))

(deftest destroy-removes-parked-entries
  (let [{:keys [enable! start destroy! thread-states parked-threads yield-point*]} (yield/make-instance)]
    (enable!)
    (let [opts (start {::yield/label "doomed"} -1)
          [t result] (run-in-vthread yield-point* opts)]
      (is (wait-until #(contains? (parked-threads) t)))
      (is (= 1 (count (thread-states))))
      (destroy!)
      (.join ^Thread t 5000)
      (is (instance? java.util.concurrent.CancellationException @result))
      (is (empty? (thread-states)) "destroying parked threads cleans up their registry entries"))))

(deftest send-to-an-unknown-thread-is-false
  (let [{:keys [enable! send!]} (yield/make-instance)]
    (enable!)
    (is (false? (send! (random-uuid) {:timeout-ms 1})))))

(deftest receive-drains-the-mailbox
  (let [{:keys [enable! start send! receive thread-states]} (yield/make-instance)]
    (enable!)
    (let [opts (start {} nil)
          id   (::yield/thread-id opts)]
      (is (true? (send! id {:hello 1})))
      (is (true? (send! id {:hello 2})))
      (is (= 2 (:pending (first (thread-states)))))
      (is (= [{:hello 1} {:hello 2}] (receive opts)))
      (is (= [] (receive opts)) "a second receive finds nothing")
      (is (= 0 (:pending (first (thread-states))))))))

(deftest timeout-message-after-unpark-sets-the-next-deadline
  ;; The thread parks at its expired deadline. While it is parked the test sends a
  ;; 10s timeout and resumes it. It receives the message at its next yield point, so
  ;; its new deadline is in the future and it finishes without parking again.
  (let [{:keys [enable! start send! resume! parked-threads yield-point*]} (yield/make-instance)]
    (enable!)
    (let [opts (start {} -1)
          got  (volatile! [])
          t    (Thread/startVirtualThread
                 (reify Runnable
                   (run [_]
                     (dotimes [_ 2]
                       (vswap! got conj (yield-point* opts ::test-event))))))]
      (is (wait-until #(contains? (parked-threads) t)) "the thread parks at its expired deadline")
      (is (true? (send! (::yield/thread-id opts) {:timeout-ms 10000})))
      (resume!)
      (.join ^Thread t 5000)
      (is (not (.isAlive ^Thread t)) "the thread does not park again before its new deadline")
      (is (= [nil [{:timeout-ms 10000}]] @got)
          "the message is delivered at the thread's next yield point"))))

(def ^:private jdk25?
  (>= (.feature (Runtime/version)) 25))

(deftest stack-fallback-labels-with-the-enclosing-test
  (let [{:keys [enable! start thread-states]} (yield/make-instance)]
    (enable!)
    (start {} nil)
    (is (= 'typed-test.clj.runtime.yield/stack-fallback-labels-with-the-enclosing-test
           (:test (first (thread-states)))))))

(deftest label-scope-labels-started-threads
  ;; JDK 25+ only: the ScopedValue label is what `start` sees.
  (when jdk25?
    (let [{:keys [enable! start run-with-label thread-states current-label]} (yield/make-instance)]
      (enable!)
      (run-with-label 'my.ns/a-test (fn [] (start {::yield/label "f"} nil)))
      (is (= 'my.ns/a-test (:test (first (thread-states)))))
      (is (= "f" (:form (first (thread-states)))))
      (is (nil? (current-label)) "the label is gone after the scope exits"))))

(deftest label-scope-is-not-inherited-by-raw-threads
  ;; JDK 25+ only: unlike a ThreadLocal left set, a ScopedValue is not seen by threads it starts.
  (when jdk25?
    (let [{:keys [run-with-label current-label]} (yield/make-instance)
          seen (volatile! :unset)]
      (run-with-label 'my.ns/a-test
                      (fn []
                        (let [^Thread t (Thread/startVirtualThread
                                          (reify Runnable
                                            (run [_] (vreset! seen (current-label)))))]
                          (.join t 5000))))
      (is (nil? @seen)))))

(deftest label-scopes-are-per-instance
  ;; JDK 25+ only: two instances never see each other's labels.
  (when jdk25?
    (let [a (yield/make-instance)
          b (yield/make-instance)]
      ((:run-with-label a) 'my.ns/a
                           (fn []
                             (is (= 'my.ns/a ((:current-label a))))
                             (is (nil? ((:current-label b)))))))))

(deftest disabled-event-does-not-park
  (let [{:keys [enable! parked-threads yield-point*] :as y} (yield/make-instance)]
    (enable! #{:typed.clj.runtime.yield-test/other})
    (let [[t result] (run-in-vthread yield-point* (expired-opts y))]
      (.join ^Thread t 5000)
      (is (= :ok @result) "a yield point for an event that is not enabled does nothing")
      (is (not (contains? (parked-threads) t))))))

(deftest enabled-event-parks
  (let [{:keys [enable! destroy! parked-threads yield-point*] :as y} (yield/make-instance)]
    (enable! #{:typed.clj.runtime.yield-test/other ::test-event})
    (let [[t result] (run-in-vthread yield-point* (expired-opts y))]
      (is (wait-until #(contains? (parked-threads) t)) "an enabled event parks")
      (destroy!)
      (.join ^Thread t 5000)
      (is (instance? java.util.concurrent.CancellationException @result)))))
