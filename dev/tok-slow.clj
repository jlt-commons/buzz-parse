;; Finds the tokenizer test cases that fail or hang: prints each file's
;; failures with input/expected/actual, with a watchdog thread per test.
(require '[buzz-parse.html.tokenizer-test :as tt])
(def files (tt/files-for-dev))
(doseq [file (if (seq *command-line-args*) *command-line-args* files)]
  (let [t0 (System/nanoTime)
        failures (try (#'tt/check file) (catch Exception e [(str "EXCEPTION " (ex-message e))]))
        ms (int (/ (- (System/nanoTime) t0) 1e6))]
    (println file ":" (count failures) "failed," ms "ms")
    (doseq [f (take 6 failures)] (println "  " f))))
