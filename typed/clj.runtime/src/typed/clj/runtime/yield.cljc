(ns typed.clj.runtime.yield
  "Cooperative yield points for the type checker, used by the spot-check test runner.

  `make-instance` returns a map of functions over one set of state: the global
  switch, the run phase, the park latch, the set of parked threads, a registry
  of threads of execution and a label scope. The public vars in this namespace
  are the functions of a single global instance. Tests make their own instances.

  The deadline and the thread id live in the `opts` map, not in dynamic vars.
  Top-level entry points call `start`, which assigns ::thread-id (a UUID) and
  ::deadline (from ::timeout-ms). `finish` forgets the thread when it ends.
  Only code that already takes `opts` calls `yield-point`.

  Labels say which test a thread belongs to. `start` (switch on only) takes the
  test from, in order: `run-with-label` (a ScopedValue on JDK 25+, see
  `typed.clj.runtime.yield.scoped`), then a stack walk for a loaded namespace
  with :test vars. The label is {:test sym-or-nil :form ::label}.

  The registry records each thread's state (:running or :parked), label,
  Java thread id, per-thread deadline and mailbox. It is guarded by a
  ReentrantLock, so a virtual thread that contends for it parks rather than
  spins. It is only populated while the switch is on.

  Mailboxes: `send!` writes a message to a thread by id. The thread reads its
  mailbox with `receive` (or at its next yield point). A message with
  :timeout-ms sets that thread's deadline to that many milliseconds from when
  it is received, and lets the thread park again at that deadline, even after
  a resume.

  Each yield point names itself with a qualified keyword (its event). A yield point is inert
  unless its event is enabled: `(enable!)` enables every event, `(enable! #{::some/event ...})`
  enables only those. When its event is on, a yield point:
  - receives the mailbox;
  - parks the virtual thread on a latch if its deadline has passed and it may
    park (the run is :run, or a message has given it a new deadline). It stays
    parked until `resume!` (continue) or `destroy!` (throw CancellationException);
  - throws CancellationException if the run has been destroyed;
  - otherwise yields the carrier thread, so other virtual threads can run.
  A message may also carry :at-snapshot true, which limits its park to yields that pass a
  snapshot (see `yield-point`). A stepper uses this so that only its step points park.
  It returns the messages it received, or nil.

  `destroy!` removes the registry entries of parked threads.

  `yield-point` is a macro: it expands to nil unless the system property
  typed.cljc.checker.utils.trace is \"true\" when the calling code is compiled.
  Off the JVM every yield point is a no-op.")

#?(:clj
   (do
     (defn- stack-test-label
       "The outermost test var on this thread's stack, as a symbol, or nil.
       A frame counts if its class names a loaded namespace with :test vars; the
       var is the one whose :line is the greatest line not after the frame's line."
       []
       (let [frames (.walk (java.lang.StackWalker/getInstance)
                      (reify java.util.function.Function
                        (apply [_ s]
                          (vec (for [^java.lang.StackWalker$StackFrame f
                                     (iterator-seq (.iterator ^java.util.stream.Stream s))]
                                 [(.getClassName f) (.getLineNumber f)])))))
             test-var-of
             (fn [[^String cls line]]
               (let [prefix (aget (.split cls "\\$" 2) 0)
                     ns     (find-ns (symbol (.replace prefix "_" "-")))
                     tests  (when ns
                              (filter #(and (:test (meta %)) (:line (meta %)))
                                      (vals (ns-interns ns))))
                     before (filter #(<= (:line (meta %)) line) tests)]
                 (when (seq before)
                   (symbol (str (ns-name ns))
                           (str (:name (meta (apply max-key #(:line (meta %)) before))))))))]
         (last (keep test-var-of frames))))

     (defn make-instance
       "Returns a map of functions over fresh state. See the namespace docstring.

       :state holds the atoms, the parked-thread set and the registry, for inspection."
       []
       (let [enabled (atom nil)
             phase    (atom :run)
             latch    (atom (java.util.concurrent.CountDownLatch. 1))
             parked   ^java.util.Set (java.util.concurrent.ConcurrentHashMap/newKeySet)

             ;; ScopedValue labels need JDK 25+; otherwise labels come from the stack only.
             label-scope
             (if (>= (.feature (Runtime/version)) 25)
               ((requiring-resolve 'typed.clj.runtime.yield.scoped/make-label-scope))
               {:run-with-label (fn [_ f] (f))
                :current-label (fn [] nil)})
             run-with-label (:run-with-label label-scope)
             current-label  (:current-label label-scope)

             ;; Thread registry: id -> {:state :label :thread-id :since :mailbox :deadline :park-ok?}.
             ;; Guarded by a lock, not a CAS.
             registry-lock (java.util.concurrent.locks.ReentrantLock.)
             registry      ^java.util.HashMap (java.util.HashMap.)
             ;; Events logged under a ::test-id (see record-test!), kept until begin-run!.
             ;; Keyed by test, not by thread, so every thread a test starts can log to it.
             test-logs     (atom {})
             locked (fn [f]
                      (.lock registry-lock)
                      (try (f)
                           (finally (.unlock registry-lock))))

             update-entry!
             (fn [id f]
               (locked #(when-let [e (.get registry id)]
                          (.put registry id (f e))))
               nil)

             register!
             (fn [id label]
               (locked #(.putIfAbsent registry id
                                      {:state :running :label label
                                       :thread-id (.threadId (Thread/currentThread))
                                       :since (System/nanoTime)
                                       :mailbox [] :deadline nil :park-ok? false
                                       :snapshot nil :yields 0}))
               nil)

             set-state!
             (fn [id state]
               (update-entry! id #(assoc % :state state :since (System/nanoTime))))

             forget!
             (fn [id]
               (locked #(.remove registry id))
               nil)

             thread-states
             (fn []
               (locked
                 (fn []
                   (let [now (System/nanoTime)]
                     (->> (into {} registry)
                          (map (fn [[id {:keys [state label thread-id since mailbox snapshot yields]}]]
                                 {:id id :state state
                                  :test (:test label) :form (:form label)
                                  :thread-id thread-id
                                  :pending (count mailbox)
                                  :snapshot snapshot :yields yields
                                  :age-ms (quot (- now since) 1000000)}))
                          (sort-by :age-ms >)
                          vec)))))

             send!
             (fn [id msg]
               (locked #(if-let [e (.get registry id)]
                          (do (.put registry id (update e :mailbox conj msg)) true)
                          false)))

             receive
             (fn [opts]
               (if-let [id (::thread-id opts)]
                 (locked
                   (fn []
                     (if-let [e (.get registry id)]
                       (let [msgs (:mailbox e)
                             now  (System/nanoTime)
                             e'   (reduce (fn [e m]
                                            (if-let [ms (:timeout-ms m)]
                                              (assoc e :deadline (+ now (* 1000000 (long ms)))
                                                       :park-ok? true
                                                       ;; :at-snapshot restricts the park to yields
                                                       ;; that pass a snapshot (check-expr).
                                                       :park-at-snapshot? (boolean (:at-snapshot m)))
                                              e))
                                          (assoc e :mailbox [])
                                          msgs)]
                         (.put registry id e')
                         msgs)
                       [])))
                 []))

             destroyed-ex
             (fn [] (java.util.concurrent.CancellationException.
                      "typed yield point: run destroyed"))

             ;; The switch: nil (off), :all, or a set of the event keywords that are on.
             enable!
             (fn
               ([] (reset! enabled :all) nil)
               ([events] (reset! enabled (if (= :all events) :all (set events))) nil))
             disable! (fn [] (reset! enabled nil) nil)
             enabled?* (fn [] (some? @enabled))
             event-on? (fn [event]
                         (let [e @enabled]
                           (or (= :all e) (contains? e event))))

             begin-run!
             (fn []
               (reset! phase :run)
               (reset! latch (java.util.concurrent.CountDownLatch. 1))
               (.clear parked)
               (locked #(.clear registry))
               (reset! test-logs {})
               nil)

             ;; Releases the threads parked on the current latch and installs a fresh one, so
             ;; a resumed thread can park again at a later yield point (a stepper needs this).
             resume!
             (fn []
               (reset! phase :resumed)
               (.countDown ^java.util.concurrent.CountDownLatch
                           (first (reset-vals! latch (java.util.concurrent.CountDownLatch. 1))))
               nil)

             destroy!
             (fn []
               (reset! phase :destroyed)
               (locked #(.removeIf (.values registry)
                                   (reify java.util.function.Predicate
                                     (test [_ e] (= :parked (:state e))))))
               (.countDown ^java.util.concurrent.CountDownLatch @latch)
               nil)

             parked-threads (fn [] (set parked))

             park!
             (fn [id]
               ;; Capture the latch before advertising the park, so a resume! that sees this
               ;; thread in `parked` releases the latch this thread waits on.
               (let [t (Thread/currentThread)
                     l @latch]
                 (.add parked t)
                 (when id (set-state! id :parked))
                 (try
                   (.await ^java.util.concurrent.CountDownLatch l)
                   (finally
                     (.remove parked t)
                     (when id
                       ;; Woken: running again, and parking needs a fresh message.
                       (update-entry! id #(assoc % :state :running :park-ok? false
                                                   :since (System/nanoTime))))))))

             ;; Appends `event` to the log of the test `test-id` (the ::test-id opts key).
             record-test!
             (fn [test-id event]
               (swap! test-logs update test-id (fnil conj []) event)
               nil)

             ;; Records the caller's state (a fresh map each yield) and counts the yield,
             ;; so an overseer can tell that the thread has moved on since it last looked.
             record-snapshot!
             (fn [id snap]
               (update-entry! id #(assoc % :snapshot snap :yields (inc (:yields % 0)))))

             ;; A yield point for `event` (a qualified keyword naming the point). It does
             ;; nothing unless `event` is enabled. When it runs for a test (::test-id in opts),
             ;; the event and its snapshot are appended to that test's log.
             yield-point*
             (fn [opts event & [snapshot-fn]]
               (when (event-on? event)
                 (when (= :destroyed @phase) (throw (destroyed-ex)))
                 (let [id       (::thread-id opts)
                       msgs     (receive opts)
                       snap     (when snapshot-fn (snapshot-fn))
                       _        (when (and id snapshot-fn) (record-snapshot! id snap))
                       _        (when-let [test-id (::test-id opts)]
                                  (record-test! test-id {:event event :snapshot snap}))
                       e        (when id (locked #(.get registry id)))
                       deadline (or (:deadline e) (::deadline opts))]
                   (when (and deadline
                              (or (= :run @phase) (:park-ok? e))
                              (or snapshot-fn (not (:park-at-snapshot? e)))
                              (> (System/nanoTime) (long deadline)))
                     (park! id)
                     (when (= :destroyed @phase) (throw (destroyed-ex))))
                   (Thread/yield)
                   (not-empty msgs))))

             with-timeout
             (fn [opts ms]
               (assoc opts ::deadline (+ (System/nanoTime) (* 1000000 (long ms)))))

             start
             (fn [opts ms]
               (let [opts (if (and ms (not (::deadline opts)))
                            (with-timeout opts ms)
                            opts)
                     opts (if (::thread-id opts)
                            opts
                            (assoc opts ::thread-id (random-uuid)))]
                 (when @enabled
                   (register! (::thread-id opts)
                              {:test (or (current-label) (stack-test-label))
                               :form (::label opts)}))
                 opts))

             test-log (fn [test-id] (get @test-logs test-id []))

             finish
             (fn [opts]
               (when-let [id (::thread-id opts)]
                 (forget! id))
               nil)

             timeout-exception?
             (fn [e]
               (loop [e e, n 0]
                 (cond
                   (nil? e) false
                   (or (instance? java.util.concurrent.TimeoutException e)
                       (instance? java.util.concurrent.CancellationException e)) true
                   (> n 50) false
                   :else (recur (.getCause ^Throwable e) (inc n)))))]
         {:enable! enable!
          :disable! disable!
          :enabled?* enabled?*
          :event-on? event-on?
          :begin-run! begin-run!
          :resume! resume!
          :destroy! destroy!
          :parked-threads parked-threads
          :thread-states thread-states
          :send! send!
          :receive receive
          :run-with-label run-with-label
          :current-label current-label
          :with-timeout with-timeout
          :start start
          :finish finish
          :record-test! record-test!
          :test-log test-log
          :timeout-exception? timeout-exception?
          :yield-point* yield-point*
          :state {:enabled enabled :phase phase :latch latch
                  :parked parked :registry registry}}))

     (def ^:private global (make-instance))

     (defmacro ^:private defglobal
       "Defines each name as the global instance's function of the same name."
       [& names]
       `(do ~@(for [n names]
                `(def ~n (~(keyword (name n)) global)))))

     (defglobal enable! disable! enabled?* event-on? begin-run! resume! destroy!
       parked-threads thread-states send! receive run-with-label current-label
       with-timeout start finish timeout-exception? yield-point* record-test! test-log)

     (defn- yield-points-compiled?
       "Read at macroexpansion time, like the checker's trace switch."
       []
       (= "true" (System/getProperty "typed.cljc.checker.utils.trace")))

     (defmacro yield-point
       "A cooperative yield point. `opts` is the options map of the enclosing check.
       `event` is a qualified keyword naming this yield point, for example ::check-expr.
       It takes effect only when the event is enabled (see `enable!`).
       The optional `snapshot-fn` is a no-arg fn returning a map of the caller's state
       (for example the current form). It is called only when the event is enabled, and
       its result is recorded in the thread's registry entry as :snapshot.
       Expands to nil unless the system property typed.cljc.checker.utils.trace is \"true\"
       when the calling namespace is compiled."
       ([opts event]
        (assert (qualified-keyword? event) "yield-point: event must be a qualified keyword")
        (when (yield-points-compiled?)
          `(yield-point* ~opts ~event)))
       ([opts event snapshot-fn]
        (assert (qualified-keyword? event) "yield-point: event must be a qualified keyword")
        (when (yield-points-compiled?)
          `(yield-point* ~opts ~event ~snapshot-fn))))))

#?(:clj nil
   :default
   (do
     (defn with-timeout [opts _ms] opts)
     (defn start [opts _ms] opts)
     (defn timeout-exception? [_] false)
     (defmacro yield-point
       ([_opts _event] nil)
       ([_opts _event _snapshot-fn] nil))))
