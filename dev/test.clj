;; Runs the test namespaces named on the command line:
;;
;;   jolt -M:dev dev/test.clj buzz-parse.html.tokenizer-test ...
;;
;; Exits non-zero when any test fails or errors.
(require '[clojure.test :as t])

(let [namespaces (map symbol *command-line-args*)
      _          (doseq [n namespaces] (require n))
      {:keys [fail error]} (apply t/run-tests namespaces)]
  (println "fail" fail "error" error)
  (System/exit (+ fail error)))
