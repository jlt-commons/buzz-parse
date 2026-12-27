(ns buzz-parse.html.tokenizer-test
  "The html5lib tokenizer tests (test/resources/html5lib/tokenizer), run
  through buzz-parse.html.tokenizer. Parse errors are not compared; character
  tokens are compared after merging adjacent ones, as the html5lib test format
  allows an implementation to split or join them."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [buzz-parse.html.token :as token]
            [buzz-parse.html.tokenizer.base :as base]
            [buzz-parse.html.tokenizer :as tok]
            [buzz-parse.html.tokenizer.comment]
            [buzz-parse.html.tokenizer.doctype]
            [buzz-parse.html.tokenizer.rawtext]
            [buzz-parse.html.tokenizer.rcdata]
            [buzz-parse.html.tokenizer.script]))

(def ^:private files
  ["contentModelFlags" "domjs" "entities" "escapeFlag" "namedEntities"
   "numericEntities" "pendingSpecChanges" "test1" "test2" "test3" "test4"
   "unicodeChars" "unicodeCharsProblematic" "xmlViolation"])

(def ^:private initial-states
  {"Data state"                                      :data-before
   "PLAINTEXT state"                                 :plaintext-before
   "RCDATA state"                                    :rcdata
   "RAWTEXT state"                                   :rawtext
   "Script data state"                               :script-data
   "Script data less than sign state"                :script-data-less-than-sign
   "Script data end tag open state"                  :script-data-end-tag-open
   "Script data end tag name state"                  :script-data-end-tag-name
   "Script data escape start state"                  :script-data-escape-start
   "Script data escape start dash state"             :script-data-escape-start-dash
   "Script data escaped state"                       :script-data-escaped
   "Script data escaped dash state"                  :script-data-escaped-dash
   "Script data escaped dash dash state"             :script-data-escaped-dash-dash
   "Script data escaped less than sign state"        :script-data-escaped-less-than-sign
   "Script data escaped end tag open state"          :script-data-escaped-end-tag-open
   "Script data escaped end tag name state"          :script-data-escaped-end-tag-name
   "Script data double escape start state"           :script-data-double-escape-start
   "Script data double escaped state"                :script-data-double-escaped
   "Script data double escaped dash state"           :script-data-double-escaped-dash
   "Script data double escaped dash dash state"      :script-data-double-escaped-dash-dash
   "Script data double escaped less than sign state" :script-data-double-escaped-less-than-sign
   "Script data double escaped end tag open state"   :script-data-double-escaped-end-tag-open
   "Script data double escape end state"             :script-data-double-escape-end
   "RCDATA less-than sign state"                     :rcdata-less-than-sign
   "RCDATA end tag open state"                       :rcdata-end-tag-open
   "RCDATA end tag name state"                       :rcdata-end-tag-open
   "RAWTEXT less-than sign state"                    :rawtext-less-than-sign
   "RAWTEXT end tag open state"                      :rawtext-end-tag-open
   "RAWTEXT end tag name state"                      :rawtext-end-tag-open
   "Comment start state"                             :comment-start
   "Comment start dash state"                        :comment-start-dash
   "Comment state"                                   :comment
   "Comment less-than sign state"                    :comment-less-than-sign
   "Comment less-than sign bang state"               :comment-less-than-sign-bang
   "Comment less-than sign bang dash state"          :comment-less-than-sign-bang-dash
   "Comment less-than sign bang dash dash state"     :comment-less-than-sign-bang-dash-dash
   "Comment end dash state"                          :comment-end-dash
   "Comment end state"                               :comment-end
   "Comment end bang state"                          :comment-end-bang
   "Bogus comment state"                             :bogus-comment
   "DOCTYPE state"                                   :doctype-before-name
   "Before DOCTYPE name state"                       :doctype-before-name
   "DOCTYPE name state"                              :doctype-name
   "After DOCTYPE name state"                        :doctype-after-name
   "After DOCTYPE public keyword state"              :doctype-after-public-keyword
   "Before DOCTYPE public identifier state"          :doctype-before-public-identifier
   "DOCTYPE public identifier (double-quoted) state" :doctype-public-identifier-double-quoted
   "DOCTYPE public identifier (single-quoted) state" :doctype-public-identifier-single-quoted
   "After DOCTYPE public identifier state"           :doctype-after-public-identifier
   "Between DOCTYPE public and system identifiers state" :doctype-between-public-and-system-identifiers
   "After DOCTYPE system keyword state"              :doctype-after-system-keyword
   "Before DOCTYPE system identifier state"          :doctype-before-system-identifier
   "DOCTYPE system identifier (double-quoted) state" :doctype-system-identifier-double-quoted
   "DOCTYPE system identifier (single-quoted) state" :doctype-system-identifier-single-quoted
   "After DOCTYPE system identifier state"           :doctype-after-system-identifier
   "Bogus DOCTYPE state"                             :doctype-bogus
   "CDATA section state"                             :cdata-section
   "CDATA section bracket state"                     :cdata-section-bracket
   "CDATA section end state"                         :cdata-section-end
   "Markup declaration open state"                   :markup-declaration-open
   "Tag open state"                                  :tag-open
   "Tag name state"                                  :tag-name
   "Before attribute name state"                     :before-attribute-name
   "Attribute name state"                            :attribute-name
   "After attribute name state"                      :after-attribute-name
   "Before attribute value state"                    :before-attribute-value
   "Attribute value (double-quoted) state"           :attribute-value-double-quoted
   "Attribute value (single-quoted) state"           :attribute-value-single-quoted
   "Attribute value (unquoted) state"                :attribute-value-unquoted
   "After attribute value (quoted) state"            :after-attribute-value-quoted
   "Self-closing start tag state"                    :self-closing-start-tag
   "End tag open state"                              :end-tag-open})

(defn- load-tests
  [file]
  (-> (io/resource (str "html5lib/tokenizer/" file ".test"))
      slurp
      (json/read-str :key-fn keyword)
      :tests))

(defn- attrs-map
  [attrs]
  (into {} (map (fn [a] [(.-name a) (or (.-value a) "")]) attrs)))

(defn- snapshot
  "The token as data; the tokenizer reuses the token after the callback."
  [t]
  {:kind            (.-kind t)
   :tag             (.-tag t)
   :end-tag?        (.-end-tag? t)
   :self-closing?   (.-self-closing? t)
   :attrs           (some->> (.-attrs t) (mapv (fn [a] [(.-name a) (.-value a)])))
   :data            (.-data t)
   :force-quirks?   (.-force-quirks? t)
   :target          (.-target t)})

(defn- tokenize
  "The tokens of a test case, as data."
  [{:keys [input initialStates lastStartTag]}]
  (let [out  (atom [])
        cb   (fn [_ t] (swap! out conj (snapshot t)) t)
        tkz  (base/tokenizer input cb (constantly nil) false)]
    (set! (.-token tkz) (token/token))
    (when lastStartTag
      (set! (.-tmp-tag tkz) (keyword lastStartTag))
      (set! (.-last-start-tag tkz) (keyword lastStartTag)))
    (base/go! tkz (get initial-states (first (or initialStates ["Data state"]))))
    (tok/tokenize! tkz)
    @out))

(defn- character
  "A Character token, merged into a preceding one."
  [acc data]
  (if-let [[tag data'] (peek acc)]
    (if (= tag "Character")
      (conj (pop acc) ["Character" (str data' data)])
      (conj acc ["Character" data]))
    (conj acc ["Character" data])))

(defn- normalize
  "Tokens as html5lib output vectors, without ParseError entries, with
  adjacent Character tokens merged."
  [tokens]
  (reduce (fn [acc t]
            (case (:kind t)
              :tag      (if (:end-tag? t)
                          (conj acc ["EndTag" (name (:tag t))])
                          (conj acc (cond-> ["StartTag" (name (:tag t))
                                             (into {} (map (fn [[k v]] [k (or v "")])) (:attrs t))]
                                      (:self-closing? t) (conj true))))
              :text     (character acc (:data t))
              :comment  (conj acc ["Comment" (:data t)])
              ;; lexbor keeps a doctype's name as the first attribute's name and
              ;; the identifiers as :public / :system attributes' values
              :doctype  (let [attrs (into {} (:attrs t))
                              name  (some-> (first (:attrs t)) first name)]
                          (conj acc ["DOCTYPE" name
                                     (get attrs :public) (get attrs :system)
                                     (not (:force-quirks? t))]))
              :processing-instruction (conj acc ["ProcessingInstruction" (:target t) (:data t)])
              acc))
          []
          tokens))

(defn- expected
  [output]
  (reduce (fn [acc t]
            (if (= "ParseError" (first t))
              acc
              (if (and (= "Character" (first t)) (= "Character" (first (peek acc))))
                (conj (pop acc) ["Character" (str (nth (peek acc) 1) (nth t 1))])
                (conj acc (vec t)))))
          []
          output))

(defn- check
  "Runs the tests of one file; answers a description of each failure. A test
  whose tokenizer state is not registered, or that has the doubleEscaped flag,
  is skipped."
  [file]
  (->> (load-tests file)
       (map-indexed
        (fn [i {:keys [input description initialStates doubleEscaped] :as t}]
          (let [state (get initial-states (first (or initialStates ["Data state"])))]
            (when (and state (not doubleEscaped))
              (try
                (let [actual (normalize (tokenize t))
                      want   (expected (:output t))]
                  (when-not (= actual want)
                    (format "%s #%d %s\n  input:    %s\n  expected: %s\n  actual:   %s"
                            file i description (pr-str input) (pr-str want) (pr-str actual))))
                (catch Exception e
                  (format "%s #%d %s\n  input:    %s\n  threw:    %s %s"
                          file i description (pr-str input) (ex-message e)
                          (pr-str (ex-data e)))))))))
       (remove nil?)
       doall))

(defn files-for-dev [] files)

(deftest html5lib-tokenizer
  (doseq [file files]
    (let [failures (check file)]
      (is (empty? failures)
          (str "html5lib tokenizer " file ".test: " (count failures) " failed\n"
               (str/join "\n" (take 8 failures)))))))
