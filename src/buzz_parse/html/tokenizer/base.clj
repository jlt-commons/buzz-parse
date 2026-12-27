(ns buzz-parse.html.tokenizer.base
  "The tokenizer's state and the helpers its states share (lexbor's
  lxb_html_tokenizer_t, tokenizer.h, tokenizer.c and the macros in
  tokenizer/state.h). The states themselves live in buzz-parse.html.tokenizer
  and its satellites; each is a fn of [tokenizer pos] returning the position to
  resume from, and records the next state in the tokenizer.

  The tokenizer reads a whole string at once. A token's text starts out as a
  range of the input: [begin, pos) is the run not yet copied out. The first
  change to a run (a character reference, a CR turned into LF, a NUL replaced
  by U+FFFD) moves what precedes it into a StringBuilder, `temp`, and appends
  the replacement, and the token's text is then temp followed by the input up
  to its end. Text that needs no change is never copied until it becomes a
  string. `text` materializes both cases.

  EOF is lexbor's: once the input is consumed the states run once more with
  is-eof set and every read past the end answering NUL, so each state sees the
  same character it would in lexbor's fake one-byte EOF buffer."
  (:require [clojure.string :as str]
            [buzz-parse.html.token :as token]
            [buzz-parse.html.tag :as tag]
            [buzz-parse.html.entities :as ent]))

(def replacement "\uFFFD")

(deftype Tokenizer [html
                    len
                    ^:unsynchronized-mutable pos
                    ^:unsynchronized-mutable end
                    ^:unsynchronized-mutable state
                    ^:unsynchronized-mutable state-return
                    ^:unsynchronized-mutable token
                    ^:unsynchronized-mutable attr
                    ^:unsynchronized-mutable temp
                    ^:unsynchronized-mutable begin
                    ^:unsynchronized-mutable tmp-tag
                    ^:unsynchronized-mutable last-start-tag
                    ^:unsynchronized-mutable is-eof
                    ^:unsynchronized-mutable is-attribute
                    ^:unsynchronized-mutable entity-start
                    ^:unsynchronized-mutable entity-number
                    ^:unsynchronized-mutable markup
                    ^:unsynchronized-mutable callback
                    ^:unsynchronized-mutable current-ns
                    ^:unsynchronized-mutable status
                    ^:unsynchronized-mutable errors])

(defn tokenizer
  "A tokenizer over html. callback receives [tokenizer token] for every token
  and returns the token to continue or nil to stop. current-ns is a no-arg fn
  answering the namespace keyword of the node the tree builder is inserting
  into, which tells CDATA sections from comments. With collect-errors? the
  parse errors are gathered in the errors field as [code pos] pairs; the
  codes are lexbor's error names as keywords."
  ^Tokenizer [html callback current-ns collect-errors?]
  (Tokenizer. html (count html) 0 0 nil nil nil nil nil 0 nil nil false false 0 0 nil
              callback current-ns nil (when collect-errors? [])))

;; --- the state machine --------------------------------------------------------
;;
;; Every state is a fn of [tokenizer pos] answering the position to resume
;; from, registered under its own name so states can refer to each other across
;; namespaces without requiring them: the core states and the comment, doctype,
;; rawtext, rcdata and script states refer to each other both ways.

(def ^:private states-map (atom {}))

(defn register-state!
  [name state]
  (swap! states-map assoc name state)
  nil)

(defmacro defstate
  "Defines a tokenizer state and registers it under its name."
  [name [tkz pos] & body]
  `(do
     (defn ~name [~tkz ~pos] ~@body)
     (register-state! ~(keyword name) ~name)
     nil))

(defn state
  "The fn of the state named state."
  [state]
  (get @states-map state))

(defn go!
  "Makes state, a keyword naming a defstate, the next state."
  [tkz state]
  (let [f (get @states-map state)]
    (when (nil? f)
      (throw (ex-info (str "unknown tokenizer state " state) {:state state})))
    (set! (.-state tkz) f))
  nil)

(defn set-return!
  "Makes state the one to return to after a character reference or a CR."
  [tkz state]
  (set! (.-state-return tkz) (get @states-map state))
  nil)

(defn eof-end
  "The position that ends the EOF pass."
  [tkz]
  (inc (.-len tkz)))

(defn stopped? [tkz] (some? (.-status tkz)))

(defn parse-error
  "Records a parse error at pos when errors are collected."
  [tkz code pos]
  (when (.-errors tkz)
    (set! (.-errors tkz) (conj (.-errors tkz) [code pos])))
  nil)

;; --- characters --------------------------------------------------------------

(defn alpha? [c] (or (<= 65 (int c) 90) (<= 97 (int c) 122)))
(defn alnum? [c] (or (alpha? c) (<= 48 (int c) 57)))
(defn upper? [c] (<= 65 (int c) 90))

(defn ascii-lower
  "s with ASCII upper case letters lowered, as the spec's ASCII lowercase
  (lexbor's lxb_tag_append_lower); other characters are kept, and s itself is
  returned when it has nothing to lower."
  [s]
  (let [n (count s)]
    (loop [i 0]
      (if (< i n)
        (if (upper? (nth s i))
          (let [sb (StringBuilder.)]
            (loop [j 0]
              (if (< j n)
                (let [c (nth s j)]
                  (.append sb (if (upper? c) (char (+ (int c) 32)) c))
                  (recur (inc j)))
                (.toString sb))))
          (recur (inc i)))
        s))))

(defn ascii-lower-keyword
  "The keyword for a tag or attribute name: s, ASCII-lowercased."
  [s]
  (keyword (ascii-lower s)))

;; --- the text run ------------------------------------------------------------

(defn- temp!
  [tkz]
  (or (.-temp tkz)
      (let [t (StringBuilder.)] (set! (.-temp tkz) t) t)))

(defn reset-temp!
  "Starts a fresh text run: whatever was accumulated is no longer wanted."
  [tkz]
  (set! (.-temp tkz) nil))

(defn flush-run!
  "Appends the input [begin, upto) to temp, when there is a temp: the run
  before a point where nothing is replaced (lexbor append_data_m at the end of
  a state loop)."
  [tkz upto]
  (when-some [t (.-temp tkz)]
    (let [b (.-begin tkz)]
      (when (< b upto)
        (.append t (subs (.-html tkz) b upto))
        (set! (.-begin tkz) upto)))))

(defn push!
  "Moves the input [begin, upto) into temp, creating temp if needed, so that
  something can be appended after it. Answers temp."
  [tkz upto]
  (let [t (temp! tkz)
        b (.-begin tkz)]
    (when (< b upto)
      (.append t (subs (.-html tkz) b upto))
      (set! (.-begin tkz) upto))
    t))

(defn set-begin!
  "Moves the start of the pending run to pos."
  [tkz pos]
  (set! (.-begin tkz) pos)
  nil)

(defn splice!
  "Replaces the input [upto, from) with s: what precedes upto is pushed and s
  appended, and the run resumes at from. Nothing is copied, and no temp is
  started, when there is nothing to push and s is empty."
  [tkz upto s from]
  (when (or (.-temp tkz) (< (.-begin tkz) upto) (pos? (count s)))
    (.append (push! tkz upto) s))
  (set! (.-begin tkz) from)
  nil)

(defn replace-null!
  "The NUL at pos becomes U+FFFD."
  [tkz pos]
  (splice! tkz pos replacement (inc pos)))

(defn newline!
  "The CR at pos becomes LF."
  [tkz pos]
  (splice! tkz pos "\n" (inc pos)))

(defn cr-lf!
  "The CR at p becomes LF, and CRLF becomes one LF (lexbor's CR handling in
  every text state). The run resumes at the new begin."
  [tkz html len p]
  (let [q (inc p)]
    (if (and (< q len) (= \newline (nth html q)))
      (splice! tkz p "\n" (+ q 1))
      (splice! tkz p "\n" q))))

(defn text
  "The token's text up to upto (exclusive) as a string."
  [tkz upto]
  (if-some [t (.-temp tkz)]
    (do (flush-run! tkz upto)
        (.toString t))
    (let [b (.-begin tkz)]
      (if (< b upto) (subs (.-html tkz) b upto) ""))))

(defn has-text?
  "Whether the text up to upto (exclusive) is non-empty."
  [tkz upto]
  (or (some? (.-temp tkz)) (< (.-begin tkz) upto)))

;; --- tokens ------------------------------------------------------------------

(defn token-begin!
  "Starts collecting a new token at pos (lexbor token_set_begin)."
  [tkz pos]
  (set! (.-temp tkz) nil)
  (set! (.-begin tkz) pos)
  nil)

(defn token-done!
  "Hands the token to the callback, cleans it and starts an empty run at pos,
  the position the tokenizer resumes from (lexbor token_done_m)."
  [tkz pos]
  (let [t (.-token tkz)]
    (when (nil? ((.-callback tkz) tkz t))
      (set! (.-status tkz) :stopped))
    (token/clean! t)
    (set! (.-temp tkz) nil)
    (set! (.-begin tkz) pos))
  nil)

(defn set-text-kind!
  "Makes the token a text-like token of kind (:text, :comment ...)."
  [tkz kind]
  (let [t (.-token tkz)]
    (set! (.-kind t) kind)
    (set! (.-tag t) kind)
    nil))

(defn emit-text!
  "Hands the pending text to the callback as a kind token if it is not empty
  (lexbor token_emit_text_not_empty_m); the token is cleaned either way and
  the run restarts at pos."
  [tkz kind upto pos]
  (if (has-text? tkz upto)
    (do (set-text-kind! tkz kind)
        (set! (.-data (.-token tkz)) (text tkz upto))
        (token-done! tkz pos))
    (do (token/clean! (.-token tkz))
        (set! (.-temp tkz) nil)
        (set! (.-begin tkz) pos)))
  nil)

(defn emit-text-now!
  "Hands the pending text to the callback as a kind token, empty or not (lexbor
  token_text_done_m); the run restarts at pos."
  [tkz kind upto pos]
  (set-text-kind! tkz kind)
  (set! (.-data (.-token tkz)) (text tkz upto))
  (token-done! tkz pos)
  nil)

(defn set-tag!
  "Names the token's tag from the text run up to upto (lexbor set_tag_m)."
  [tkz upto]
  (let [t (.-token tkz)
        k (ascii-lower-keyword (text tkz upto))]
    (set! (.-tag t) k)
    (set! (.-cat t) (tag/category k :html))
    (reset-temp! tkz))
  nil)

(defn last-attr
  "The attribute being collected (lexbor token->attr_last), or the doctype's
  current attribute."
  [tkz]
  (.-attr tkz))

(defn add-attr!
  "Appends a fresh attribute to the token and answers it (lexbor
  token_attr_add_m)."
  [tkz]
  (let [a (token/attr nil)
        t (.-token tkz)]
    (set! (.-attrs t) (conj (or (.-attrs t) []) a))
    (set! (.-attr tkz) a)
    a))

(defn set-attr-name!
  "Names attribute a from the text run up to upto, lowercased. An attribute
  whose name appeared earlier is dropped from the token, so the first one
  wins (lexbor attr_last_duplicate); a stays the attribute being collected,
  so a value arriving for it goes nowhere."
  [tkz a upto]
  (let [k (ascii-lower-keyword (text tkz upto))
        attrs (.-attrs (.-token tkz))]
    (if (loop [i 0]
          (cond
            (>= i (count attrs)) false
            (identical? k (.-name (nth attrs i))) true
            :else (recur (inc i))))
      (set! (.-attrs (.-token tkz)) (pop attrs))
      (set! (.-name a) k))
    (reset-temp! tkz))
  nil)

(defn set-attr-value-begin!
  "Starts attribute a's value at pos (lexbor token_attr_set_value_begin). The
  value is nil until it starts, then the empty string while being collected."
  [tkz a pos]
  (set! (.-value a) "")
  (set! (.-temp tkz) nil)
  (set! (.-begin tkz) pos)
  nil)

(defn set-attr-value!
  "Sets attribute a's value from the text run up to upto (lexbor set_value_m)."
  [tkz a upto]
  (set! (.-value a) (text tkz upto))
  (reset-temp! tkz)
  nil)

;; --- character references (lexbor tokenizer/res.h entity tree) ---------------

(def numeric-replacement
  "What a numeric character reference of n ≤ 0x9F decodes to: identity below
  0x80, then the Windows-1252 table (lexbor lexbor_str_res_replacement_character)."
  (into [] (concat [65533] (range 1 128)
                   [8364 129 8218 402 8222 8230 8224 8225 710 8240 352 8249 338 141 381 143
                    144 8216 8217 8220 8221 8226 8211 8212 732 8482 353 8250 339 157 382 376])))

(defn entity-find
  "Walks the entity tree from node under the key c: the node with that key, or
  0 when the name is not an entity's prefix."
  [node c]
  (let [k (int c)
        keys ent/entity-keys]
    (loop [node node]
      (if (zero? node)
        0
        (let [key (nth keys node)]
          (cond
            (= key k) node
            (> k key) (recur (nth ent/entity-right node))
            :else     (recur (nth ent/entity-left node))))))))

(defn entity-value [node] (nth ent/entity-values node))

(defn entity-next [node] (nth ent/entity-next node))

(defn entity-key [node] (nth ent/entity-keys node))
