(ns aoc.main
  "Runs the puzzles: each part against its examples first, then the real input.

  bb -m aoc.main run [DAY]          one day; the latest one without DAY
  bb -m aoc.main test               examples of every day, exits 1 on a mismatch
  bb -m aoc.main new DAY [INPUT]    new day from the template, copying INPUT if given"
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))

(def ^:private parts [:part1 :part2])

(defn- dd [day] (format "%02d" day))
(defn- source-path [day] (str "src/aoc/day" (dd day) ".clj"))
(defn- input-path [day] (str "inputs/day" (dd day) ".txt"))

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

(defn- load-day [day]
  (let [ns-sym (symbol (str "aoc.day" (dd day)))]
    (require ns-sym :reload)
    {:examples (some-> (ns-resolve ns-sym 'examples) deref)
     :fns (into {} (keep (fn [p] (some->> (ns-resolve ns-sym (symbol (name p))) (vector p)))) parts)}))

(defn- timed [f input]
  (let [t0 (System/nanoTime)
        result (f input)]
    [result (/ (- (System/nanoTime) t0) 1e6)]))

(defn- run-examples
  "Prints each example that has an answer for part. Returns :pass, :fail or :unsolved."
  [part f examples]
  (let [cases (keep-indexed (fn [i ex] (when (some? (get ex part)) [(inc i) ex])) examples)
        results (for [[i ex] cases]
                  (let [want (get ex part)
                        [got ms] (timed f (normalize (:input ex)))]
                    (cond
                      (nil? got) (do (println (format "  example %d  · unsolved" i)) :unsolved)
                      (= (str got) (str want)) (do (println (format "  example %d  ✓ %s  (%.1f ms)" i got ms)) :pass)
                      :else (do (println (format "  example %d  ✗ got %s, want %s" i got want)) :fail))))
        results (doall results)]
    (when (empty? cases) (println "  example    · none with an answer"))
    (cond (some #{:fail} results) :fail
          (some #{:unsolved} results) :unsolved
          :else :pass)))

(defn- run-day
  "Runs a day's parts. With examples-only, skips the real input. Returns true unless an example failed."
  [day & {:keys [examples-only]}]
  (let [{:keys [examples fns]} (load-day day)
        input (when (fs/exists? (input-path day)) (normalize (slurp (input-path day))))]
    (println (str "Day " day))
    (doall
     (for [part parts
           :let [f (get fns part)]
           :when f]
       (do
         (println (name part))
         (let [status (run-examples part f examples)]
           (cond
             (= :fail status) (println "  input      · skipped: fix the examples first")
             examples-only nil
             (nil? input) (println (str "  input      · missing " (input-path day)))
             :else (let [[got ms] (timed f input)]
                     (if (nil? got)
                       (println "  input      · unsolved")
                       (println (format "  input      %s  (%.1f ms)" got ms)))))
           (not= :fail status)))))))

(defn- run [day]
  (let [day (or day (last (days)))]
    (when-not (and day (fs/exists? (source-path day)))
      (binding [*out* *err*] (println (str "No " (source-path (or day 1)) ". Create it with: just new " (or day 1))))
      (System/exit 1))
    (when-not (every? true? (run-day day))
      (System/exit 1))))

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
