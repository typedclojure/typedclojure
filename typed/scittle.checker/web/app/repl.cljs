(ns typed-scittle-repl
  "The browser REPL for typed.scittle. Each form is type checked with
   typed.scittle.checker, then evaluated by Scittle in the namespace the REPL
   is in. Namespaces, vars and annotations persist across submissions, as they
   do in Scittle itself. The checker is MVP: forms it cannot check are evaluated
   and shown as unchecked."
  (:require [clojure.string :as str]
            [typed.scittle.checker :as checker]
            [typed.scittle.runtime :as rt]))

(def ^:private help-text
  (str/join "\n"
    ["typed.scittle REPL. Every form is type checked, then evaluated."
     "  Enter runs a finished form; Shift-Enter adds a line. Up/Down recall history."
     "  (ann name Type)     annotate a var (Type: Long, String, (Vector Long), (U Long String), (Value 1)...)"
     "  (ns foo.bar (:require [typed.scittle.runtime :refer [ann]]))   a namespace; the REPL stays there"
     "  Checked forms show their type. Forms the checker cannot check show as unchecked."
     "  Commands: :help  :ns  :anns  :reload"]))

(def ^:private repl-ns
  "The name of the namespace the REPL evaluates in."
  (atom 'user))

(defn- split-forms
  "Splits text into its top-level chunks of source, at whitespace or a closing
   bracket that ends a form. Returns {:chunks [...]}, or {:incomplete true} when
   the text ends inside a form or string. Comment-only chunks are dropped."
  [text]
  (let [n (count text)
        emit (fn [chunks start end code?]
               (if code? (conj chunks (subs text start end)) chunks))
        ws? #(contains? #{\space \newline \tab \return \,} %)
        ;; A reader macro character directly before the space, as in '(1 2), stays with its form.
        prefix? #(contains? #{\' \` \~ \@ \^ \#} %)]
    (loop [i 0, mode :code, depth 0, start 0, code? false, chunks []]
      (if (>= i n)
        (if (or (= mode :string) (pos? depth))
          {:incomplete true}
          {:chunks (emit chunks start n code?)})
        (let [c (nth text i)]
          (case mode
            :string (cond
                      (= c \\) (recur (+ i 2) :string depth start code? chunks)
                      (= c \") (recur (inc i) :code depth start code? chunks)
                      :else (recur (inc i) :string depth start code? chunks))
            :comment (if (= c \newline)
                       (recur (inc i) :code depth start code? chunks)
                       (recur (inc i) :comment depth start code? chunks))
            (cond
              (= c \") (recur (inc i) :string depth start true chunks)
              (= c \;) (recur (inc i) :comment depth start code? chunks)
              (= c \\) (recur (+ i 2) :code depth start true chunks)
              (contains? #{\( \[ \{} c) (recur (inc i) :code (inc depth) start true chunks)
              (contains? #{\) \] \}} c)
              (let [d (max 0 (dec depth))]
                (if (zero? d)
                  (recur (inc i) :code 0 (inc i) false (emit chunks start (inc i) true))
                  (recur (inc i) :code d start true chunks)))
              (ws? c)
              (if (and (zero? depth) code? (not (prefix? (nth text (dec i)))))
                (recur (inc i) :code 0 (inc i) false (emit chunks start i true))
                (recur (inc i) :code depth start code? chunks))
              :else (recur (inc i) :code depth start true chunks))))))))

(defn- read-chunk
  "Reads the one form in chunk with Scittle's own reader. clojure.core/read-string
   in Scittle reads '(1 2) as the symbol ', so the chunk is read inside a quote
   instead: (quote '(1 2)) evaluates to the form '(1 2) as data."
  [chunk]
  (js/scittle.core.eval_string (str "(quote " chunk "\n)")))

(defn- read-forms
  "Reads every form in text. Returns {:forms [...]}, {:incomplete true} when the
   text ends inside a form, or {:error msg}."
  [text]
  (let [r (split-forms text)]
    (if (:incomplete r)
      {:incomplete true}
      (try
        {:forms (mapv read-chunk (:chunks r))}
        (catch :default e
          {:error (or (ex-message e) (str e))})))))

(defn complete?
  "True when text has no unfinished form, so Enter may submit it."
  [text]
  (not (:incomplete (read-forms text))))

(defn- check-one
  "Type checks form in the REPL's namespace. Returns a line of output."
  [form]
  (let [r (checker/check-form form)]
    (if (contains? r :type)
      {:kind :type :text (str ": " (pr-str (checker/unparse (:type r) (checker/default-opts))))}
      {:kind :unchecked :text (str "unchecked: " (:error r))})))

(defn- eval-one
  "Evaluates form in the REPL's namespace, after checking it. Returns
   {:lines [...] :ok? bool}. The namespace the form leaves behind is kept."
  [form]
  (binding [*ns* (create-ns @repl-ns)]
    (let [check (check-one form)
          printed (volatile! nil)
          out (with-out-str
                (try
                  (let [v (eval form)]
                    (vreset! printed {:value (pr-str v)}))
                  (catch :default e
                    (vreset! printed {:error (or (ex-message e) (str e))}))))]
      (reset! repl-ns (ns-name *ns*))
      (let [{:keys [value error]} @printed]
        {:lines (cond-> [check]
                  (seq out) (conj {:kind :out :text out})
                  error (conj {:kind :error :text error})
                  value (conj {:kind :value :text value}))
         :ok? (nil? error)}))))

(defn- eval-forms
  "Checks and evaluates each form in order, stopping at the first error, as a
   REPL does. Returns the output lines."
  [forms]
  (loop [forms forms, lines []]
    (if (empty? forms)
      lines
      (let [r (eval-one (first forms))
            lines (into lines (:lines r))]
        (if (:ok? r) (recur (rest forms) lines) lines)))))

(defn- show-anns []
  (let [anns (rt/annotations)]
    (if (empty? anns)
      "No annotations.\n"
      (str/join "\n" (map (fn [[k v]] (str k " : " (pr-str v))) (sort-by key anns))))))

(defn- run-command!
  "Runs a REPL command such as :ns. Returns the output lines."
  [text]
  (let [[cmd] (str/split (str/trim text) #"\s+")]
    (case cmd
      ":help" [{:kind :out :text help-text}]
      ":ns" [{:kind :out :text (str @repl-ns)}]
      ":anns" [{:kind :out :text (show-anns)}]
      ":reload" (do (js/location.reload) [])
      [{:kind :error :text (str "Unknown command " cmd ". Try :help.")}])))

(defn evaluate
  "Runs one submission. Returns the output lines."
  [text]
  (let [t (str/trim text)]
    (if (str/starts-with? t ":")
      (run-command! t)
      (let [{:keys [forms error incomplete]} (read-forms text)]
        (cond
          incomplete [{:kind :error :text "Incomplete form: the input ends inside a form."}]
          error [{:kind :error :text error}]
          :else (eval-forms forms))))))

(defn- by-id [id] (js/document.getElementById id))

(defn- add-line! [el {:keys [kind text]}]
  (let [p (js/document.createElement "pre")]
    (set! (.-className p) (name kind))
    (set! (.-textContent p) text)
    (.appendChild el p)))

(defn- add-entry! [log src lines]
  (let [entry (js/document.createElement "div")
        src-el (js/document.createElement "pre")]
    (set! (.-className entry) "entry")
    (set! (.-className src-el) "src")
    (set! (.-textContent src-el) src)
    (.appendChild entry src-el)
    (doseq [l lines] (add-line! entry l))
    (.appendChild log entry)
    (set! (.-scrollTop log) (.-scrollHeight log))))

(defn- submit! [input log history]
  (let [text (.-value input)]
    (when-not (str/blank? text)
      (swap! history conj text)
      (add-entry! log text (evaluate text))
      (set! (.-value input) ""))))

(defn- recall!
  "Moves through the history (Up when delta is -1, Down when it is 1). The
   position is nil when not recalling."
  [input history pos delta]
  (let [hs @history
        idx (if (nil? @pos) (count hs) @pos)
        new-idx (+ idx delta)]
    (cond
      (neg? new-idx) nil
      (>= new-idx (count hs)) (do (reset! pos nil)
                                  (set! (.-value input) ""))
      :else (do (reset! pos new-idx)
                (set! (.-value input) (nth hs new-idx))))))

(defn- on-keydown
  "Enter submits a finished form (otherwise it adds a line). Shift-Enter always
   adds a line. Up/Down recall earlier submissions when the input is one line."
  [input log history pos e]
  (let [single-line? (not (str/includes? (.-value input) "\n"))]
    (case (.-key e)
      "Enter" (when-not (.-shiftKey e)
                (when (complete? (.-value input))
                  (.preventDefault e)
                  (reset! pos nil)
                  (submit! input log history)))
      "ArrowUp" (when (and single-line? (seq @history))
                  (.preventDefault e)
                  (recall! input history pos -1))
      "ArrowDown" (when (and single-line? @pos)
                    (.preventDefault e)
                    (recall! input history pos 1))
      nil)))

(defn start! []
  (when-let [input (by-id "input")]
    (let [log (by-id "log")
          history (atom [])
          pos (atom nil)]
      ;; Make ann available in the user namespace, as a REPL user would expect.
      (binding [*ns* (create-ns 'user)]
        (eval '(require '[typed.scittle.runtime :refer [ann]])))
      (add-entry! log "" [{:kind :out :text help-text}])
      (.addEventListener input "keydown" (fn [e] (on-keydown input log history pos e)))
      (.focus input))))

(start!)
