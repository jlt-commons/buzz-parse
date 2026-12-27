(ns buzz-parse.test-runner
  "Entry point for `jolt -M:test`. Requires each test namespace and runs
  clojure.test over them; exits non-zero on any failure."
  (:require [clojure.test :as t]
            [buzz-parse.html-test]
            [buzz-parse.cli-test]
            [buzz-parse.css.selectors-test]
            [buzz-parse.html.parser-test]
            [buzz-parse.html.serialize-test]
            [buzz-parse.html.tokenizer-test]
            [buzz-parse.html.tree-test]))

(def ^:private test-namespaces
  '[buzz-parse.html-test
    buzz-parse.cli-test
    buzz-parse.css.selectors-test
    buzz-parse.html.parser-test
    buzz-parse.html.serialize-test
    buzz-parse.html.tokenizer-test
    buzz-parse.html.tree-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests test-namespaces)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
