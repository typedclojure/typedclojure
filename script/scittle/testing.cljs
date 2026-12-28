;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns scittle.testing
  "A small stand-in for clojure.test, for running the tests under Scittle, which
  has no clojure.test. It supports deftest, is (including thrown?), testing and
  run-tests, which is all the portable test files use. The test files require it
  through a reader conditional, so babashka and the JVM still use clojure.test.
  Used by script/scittle-test.js.")

(def ^:private registry (atom []))

(def ^:dynamic *context* [])

(def ^:private tally (atom {:pass 0 :fail 0 :error 0}))

(defn- report! [kind form msg]
  (swap! tally update kind inc)
  (println (str (if (= kind :fail) "FAIL" "ERROR")
                (when (seq *context*) (str " in " (apply str (interpose " > " *context*))))
                (when msg (str ": " msg))
                "\n  " (pr-str form))))

(defn check-form
  "Backs `is`: checks that thunk returns a truthy value."
  [form thunk msg]
  (try
    (if (thunk)
      (swap! tally update :pass inc)
      (report! :fail form msg))
    (catch :default e
      (report! :error form (str msg " threw " (or (ex-message e) (str e)))))))

(defn check-thrown
  "Backs `(is (thrown? C body))`. Any error counts: Scittle cannot compare the
  JavaScript error class with the JVM class the tests name, so the class is not compared."
  [form thunk msg]
  (try
    (thunk)
    (report! :fail form (str msg " expected an error"))
    (catch :default _
      (swap! tally update :pass inc))))

(defmacro deftest [name & body]
  `(do (defn ~name [] ~@body)
       (swap! registry conj [~(str name) ~name])))

(defmacro is
  ([form] `(is ~form nil))
  ([form msg]
   (if (and (seq? form) (= 'thrown? (first form)))
     `(check-thrown '~form (fn [] ~@(drop 2 form)) ~msg)
     `(check-form '~form (fn [] ~form) ~msg))))

(defmacro testing [s & body]
  `(binding [*context* (conj *context* ~s)] ~@body))

(defn run-tests
  "Runs every deftest, prints the failures and a summary, and returns the tally."
  [& _]
  (reset! tally {:pass 0 :fail 0 :error 0})
  (doseq [[nm f] @registry]
    (binding [*context* [nm]]
      (try (f)
           (catch :default e
             (report! :error nm (or (ex-message e) (str e)))))))
  (let [t @tally]
    (println (str "\nRan " (count @registry) " tests: "
                  (:pass t) " passed, " (:fail t) " failures, " (:error t) " errors."))
    t))
