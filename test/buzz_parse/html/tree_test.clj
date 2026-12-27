(ns buzz-parse.html.tree-test
  "The WPT HTML tree-construction tests (test/resources/wpt, the files lexbor
  itself runs), through buzz-parse.html.parser. Each test is parsed as a
  document, or as a fragment when it names a context, with scripting off and
  (unless the file is a scripted_ one or the test says otherwise) on, and the
  tree is compared with the test's #document in lexbor's html5lib-test
  format. Parse errors are not compared."
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [buzz-parse.html.parser :as parser]
            [buzz-parse.html.tree-test-support :as dump]))

(def ^:private markers
  {"#data" :data "#errors" :errors "#new-errors" :new-errors
   "#document-fragment" :fragment "#script-on" :script-on "#script-off" :script-off
   "#document" :document "#description" :description})

(defn- normalize-document
  "lexbor document_normalize: drop the `| ` of each line and the trailing
  newlines."
  [lines]
  (->> lines
       (map #(if (str/starts-with? % "| ") (subs % 2) %))
       (str/join "\n")
       (#(str/replace % #"\n+$" ""))))

(defn- finish
  "Completes a test once its sections have been read."
  [test]
  (when (and test (seq (:data-lines test)))
    (-> test
        (dissoc :data-lines)
        (assoc :data (str/join "\n" (:data-lines test)))
        (cond-> (seq (:document-lines test))
          (assoc :document (normalize-document (:document-lines test))))
        (dissoc :document-lines))))

(defn- parse-file
  "The tests of one .dat file, as maps with :number, :data, :scripting,
  :fragment [tag ns] and :document."
  [name]
  (let [text  (slurp (io/resource (str "wpt/" name ".dat")))
        lines (map #(str/replace % #"\r$" "") (str/split text #"\n"))]
    (loop [lines lines
           section nil
           test nil
           tests []]
      (if-let [[line & more] (seq lines)]
        (if-let [marker (markers line)]
          (case marker
            :data
            (let [done   (finish test)
                  tests' (if done (conj tests done) tests)]
              (recur more :data {:number (inc (count tests')) :data-lines [] :document-lines []}
                     tests'))
            :document   (recur more :document test tests)
            :fragment   (recur more :fragment test tests)
            :script-on  (recur more nil (assoc test :scripting true) tests)
            :script-off (recur more nil (assoc test :scripting false) tests)
            (recur more nil test tests))
          (case section
            :data
            (recur more section (update test :data-lines (fnil conj []) line) tests)
            :document
            (recur more section (update test :document-lines (fnil conj []) line) tests)
            :fragment
            (recur more nil
                   (if (or (nil? test) (:fragment test))
                     test
                     (let [[ns tag] (cond
                                      (str/starts-with? line "svg ") [:svg (subs line 4)]
                                      (str/starts-with? line "math ") [:math (subs line 5)]
                                      :else [:html line])]
                       (assoc test :fragment [(keyword tag) ns])))
                   tests)
            (recur more section test tests)))
        (if-some [done (finish test)]
          (conj tests done)
          tests)))))

(def ^:private files
  (sort (map #(str/replace % #"\.dat$" "")
             (some-> (io/resource "wpt")
                     io/file
                     .listFiles
                     seq
                     (->> (map (fn [^java.io.File f] (.getName f))))))))

(defn files-for-dev
  []
  files)

(defn- run-test
  [{:keys [data fragment scripting]} scripting?]
  (if fragment
    (parser/parse-fragment data (first fragment) (second fragment) {:scripting? scripting?})
    (first (parser/parse-with-tree data {:scripting? scripting?}))))

(defn check-quietly
  "The failures of one file as readable strings."
  [name]
  (->> (parse-file name)
       (mapcat (fn [{:keys [number data scripting fragment] :as t}]
                 (when (:document t)
                   (for [scripting? (if (some? scripting)
                                      [scripting]
                                      (if (str/starts-with? name "scripted_")
                                        [false]
                                        [false true]))
                         :when (not (and scripting? (str/starts-with? name "scripted_")))
                         :let [actual (try (str/replace (dump/dump (run-test t scripting?)) #"\n$" "")
                                           (catch Exception e
                                             (str "threw " (ex-message e) " " (pr-str (ex-data e)))))
                               want   (:document t)]
                         :when (not= actual want)]
                     (format "%s #%d%s scripting %s\n  data:     %s\n  expected: %s\n  actual:   %s"
                             name number
                             (if fragment (str " fragment " (first fragment) " " (second fragment)) "")
                             scripting? (pr-str data) (pr-str want) (pr-str actual))))))
       (remove nil?)
       doall))

(defn count-tests
  [name]
  (count (parse-file name)))

(deftest wpt-tree-construction
  (doseq [name files]
    (let [failures (check-quietly name)]
      (is (empty? failures)
          (str "WPT " name ".dat: " (count failures) " failed\n"
               (str/join "\n" (take 5 failures)))))))
