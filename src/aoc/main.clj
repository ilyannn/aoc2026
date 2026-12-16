(ns aoc.main
  "Runs the puzzles: each part against its examples first, then the real input.
  Every function named part1 or part1-<suffix> runs, and they must all agree (likewise part2).
  Examples live in examples/dayNN.edn and inputs in inputs/dayNN.txt; neither is committed,
  since Advent of Code asks that puzzle text and inputs not be published.

  bb -m aoc.main run [DAY]          one day, then its deftests; the latest day without DAY
  bb -m aoc.main test               examples of every day, exits 1 on a mismatch
  bb -m aoc.main new DAY [INPUT]    new day from the template, copying INPUT if given"
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :as t]))

(def ^:private parts [:part1 :part2])

(defn- dd [day] (format "%02d" day))
(defn- source-path [day] (str "src/aoc/day" (dd day) ".clj"))
(defn- input-path [day] (str "inputs/day" (dd day) ".txt"))
(defn- examples-path [day] (str "examples/day" (dd day) ".edn"))
(defn- test-path [day] (str "test/aoc/day" (dd day) "_test.clj"))

(def ^:private examples-stub
  ";; Examples from the puzzle text, each with the answers it gives.
;; Add :part2 to an example once part 2 unlocks.
[{:input \"\"
  :part1 nil}]
")

(defn- days
  "Day numbers that have a source file, ascending."
  []
  (->> (fs/glob "src/aoc" "day*.clj")
       (keep #(some->> (re-find #"day(\d+)\.clj" (str (fs/file-name %))) second parse-long))
       sort))

(defn- normalize
  "Drops trailing newlines, and one leading newline so examples can start on their own line."
  [s]
  (-> s (str/replace #"\A\n" "") (str/replace #"\n+\z" "")))

(defn- variants
  "Every public function named part1 or part1-<suffix> (likewise part2), part1 itself first.
  Returns [[name f] ...]."
  [ns-sym part]
  (let [re (re-pattern (str "^" (name part) "(-.+)?$"))]
    (->> (ns-publics ns-sym)
         (filter (fn [[sym v]] (and (re-matches re (name sym)) (fn? @v))))
         (map (fn [[sym v]] [(name sym) @v]))
         (sort-by (fn [[n]] [(not= n (name part)) n])))))

(defn- load-day [day]
  (let [ns-sym (symbol (str "aoc.day" (dd day)))]
    (require ns-sym :reload)
    {:examples (when (fs/exists? (examples-path day)) (edn/read-string (slurp (examples-path day))))
     :fns (into {} (keep (fn [p] (some->> (seq (variants ns-sym p)) (vector p)))) parts)}))

(defn- timed [f args]
  (let [t0 (System/nanoTime)
        result (apply f args)]
    [result (/ (- (System/nanoTime) t0) 1e6)]))

(defn- run-all
  "Runs every variant on the input, and on the example's :args as a second argument
  if given. Returns [[name result ms] ...]."
  [vs input & args]
  (mapv (fn [[n f]] (into [n] (timed f (cons input args)))) vs))

(defn- agreed
  "The answer every solved variant gives, as a string (so 6 and 6N match);
  :disagree when they differ; nil when none is solved."
  [results]
  (let [answers (distinct (keep (fn [[_ r]] (some-> r str)) results))]
    (case (count answers)
      0 nil
      1 (first answers)
      :disagree)))

(defn- timings [results]
  (if (= 1 (count results))
    (format "(%.1f ms)" (nth (first results) 2))
    (str "(" (str/join " · " (for [[n r ms] results]
                               (if (nil? r) (str n " unsolved") (format "%s %.1f ms" n ms))))
         ")")))

(defn- answers [results]
  (str/join " · " (for [[n r] results :when (some? r)] (str n " → " r))))

(defn- run-examples
  "Prints each example that has an answer for part. Returns :pass, :fail or :unsolved."
  [part vs examples]
  (let [cases (keep-indexed (fn [i ex] (when (some? (get ex part)) [(inc i) ex])) examples)
        statuses (doall
                  (for [[i ex] cases]
                    (let [want (str (get ex part))
                          results (apply run-all vs (normalize (:input ex)) (when (contains? ex :args) [(:args ex)]))
                          got (agreed results)
                          label (format "  example %d  " i)]
                      (cond
                        (nil? got) (do (println (str label "· unsolved")) :unsolved)
                        (= :disagree got) (do (println (str label "✗ versions disagree: " (answers results) "; want " want)) :fail)
                        (= got want) (do (println (str label "✓ " got "  " (timings results))) :pass)
                        :else (do (println (str label "✗ got " got ", want " want)) :fail)))))]
    (when (empty? cases) (println "  example    · none with an answer"))
    (cond (some #{:fail} statuses) :fail
          (some #{:unsolved} statuses) :unsolved
          :else :pass)))

(defn- run-input
  "Runs every variant on the real input and prints the answer they agree on. Returns false if they disagree."
  [vs input]
  (let [results (run-all vs input)
        got (agreed results)]
    (cond
      (nil? got) (do (println "  input      · unsolved") true)
      (= :disagree got) (do (println (str "  input      ✗ versions disagree: " (answers results))) false)
      :else (do (println (str "  input      " got "  " (timings results))) true))))

(defn- run-day
  "Runs a day's parts. With examples-only, skips the real input.
  Returns one boolean per part: false if an example failed or versions disagreed."
  [day & {:keys [examples-only]}]
  (let [{:keys [examples fns]} (load-day day)
        input (when (fs/exists? (input-path day)) (normalize (slurp (input-path day))))]
    (println (str "Day " day))
    (doall
     (for [part parts
           :let [vs (get fns part)]
           :when vs]
       (do
         (println (str (name part) (when (next vs) (str "  (" (str/join ", " (map first vs)) ")"))))
         (let [status (run-examples part vs examples)]
           (cond
             (= :fail status) (do (println "  input      · skipped: fix the examples first") false)
             examples-only true
             (nil? input) (do (println (str "  input      · missing " (input-path day))) true)
             :else (run-input vs input))))))))

(defn- plural [n word] (str n " " word (when (not= 1 n) "s")))

(defn- run-test-file
  "Runs one namespace's deftests and prints one line for its file, plus clojure.test's report
  on a failure. Returns false if a test failed."
  [ns-sym path width]
  (let [report (java.io.StringWriter.)
        {:keys [test pass fail error]} (binding [t/*test-out* report] (t/run-tests ns-sym))
        label (str "  " (format (str "%-" width "s") path) "  ")]
    (cond
      (zero? test) (do (println (str label "· none")) true)
      (zero? (+ fail error)) (do (println (str label "✓ " (plural test "test") ", " (plural pass "assertion"))) true)
      :else (do (print (str/replace (str report) #"(?m)^(?!$)" "    "))
                (println (str label "✗ " fail " failed, " (plural error "error") " of " (plural test "test")))
                false))))

(defn- run-unit-tests
  "Runs the deftests in the day's source file and in test/aoc/dayNN_test.clj if it exists,
  one line per file. Returns false if a test failed."
  [day]
  (let [files (cond-> [[(symbol (str "aoc.day" (dd day))) (source-path day)]]
                (fs/exists? (test-path day)) (conj [(symbol (str "aoc.day" (dd day) "-test")) (test-path day)]))
        width (apply max (map (comp count second) files))]
    (doseq [[ns-sym _] (rest files)] (require ns-sym :reload))
    (println "tests")
    (every? true? (doall (for [[ns-sym path] files] (run-test-file ns-sym path width))))))

(defn- run [day]
  (let [day (or day (last (days)))]
    (when-not (and day (fs/exists? (source-path day)))
      (binding [*out* *err*] (println (str "No " (source-path (or day 1)) ". Create it with: just new " (or day 1))))
      (System/exit 1))
    (let [parts-ok (every? true? (run-day day))
          tests-ok (run-unit-tests day)]
      (when-not (and parts-ok tests-ok)
        (System/exit 1)))))

(defn- test-all []
  (let [ok (every? true? (mapcat #(run-day % :examples-only true) (days)))]
    (System/exit (if ok 0 1))))

(defn- new-day [day input]
  (let [src (source-path day)]
    (if (fs/exists? src)
      (println (str src " already exists, leaving it as is"))
      (do (spit src (-> (slurp "templates/day.clj.tmpl")
                        (str/replace "{{DD}}" (dd day))
                        (str/replace "{{DAY}}" (str day))))
          (println (str "Created " src))))
    (when-not (fs/exists? (examples-path day))
      (fs/create-dirs "examples")
      (spit (examples-path day) examples-stub)
      (println (str "Created " (examples-path day) ": paste the puzzle's examples there")))
    (when input
      (fs/create-dirs "inputs")
      (fs/copy input (input-path day) {:replace-existing true})
      (println (str "Copied " input " to " (input-path day))))))

(defn -main [& [cmd day input]]
  (let [day (some-> day parse-long)]
    (case cmd
      "run" (run day)
      "test" (test-all)
      "new" (if day
              (new-day day input)
              (do (println "Usage: just new DAY [INPUT]") (System/exit 1)))
      (do (println (:doc (meta (the-ns 'aoc.main)))) (System/exit 1)))))
