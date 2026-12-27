(ns buzz-parse.css.syntax
  "CSS Syntax Level 3 tokenizer, the token stream the selector parser reads
  (lexbor css/syntax/state.c and tokenizer.c).

  (tokenize s) answers a vector of token maps ending in a :eof token. Comments
  are dropped, as lexbor drops them with with_comment false, but a comment
  between whitespace does not merge the two whitespace runs: lexbor returns
  both as separate :whitespace tokens, and the selector parser sometimes skips
  only one, so the distinction is kept.

  Tokens:
    {:type :ident :value \"...\"}          decoded CSS identifier
    {:type :function :value \"...\"}       identifier followed by '('
    {:type :hash :value \"...\"}           #name, escaped characters decoded
    {:type :string :value \"...\"}         string with escapes decoded
    {:type :number :num 2.0 :is-float false :have-sign false}
    {:type :percentage :num .. :is-float .. :have-sign ..}
    {:type :dimension :num .. :is-float .. :have-sign .. :unit \"...\"}
    {:type :delim :char \\x}               one delimiter code point
    {:type :whitespace}, :comma, :colon, :semicolon, :l-paren, :r-paren,
    :ls-bracket, :rs-bracket, :lc-bracket, :rc-bracket, :cdo, :cdc, :eof,
    :at-keyword, :url, :bad-url, :bad-string."
  (:require [clojure.string :as str]))

;; --- character classification -------------------------------------------------

(defn- cp-at [^String s i]
  (int (nth s i)))

(defn- whitespace-cp? [c]
  (or (= c 0x09) (= c 0x0A) (= c 0x0C) (= c 0x0D) (= c 0x20)))

(defn- newline-cp? [c]
  (or (= c 0x0A) (= c 0x0C) (= c 0x0D)))

(defn- digit-cp? [c]
  (<= 0x30 c 0x39))

(defn- hex-cp? [c]
  (or (digit-cp? c)
      (<= 0x41 c 0x46)
      (<= 0x61 c 0x66)))

(defn- hex-val [c]
  (cond
    (digit-cp? c) (- c 0x30)
    (<= 0x41 c 0x46) (+ 10 (- c 0x41))
    :else (+ 10 (- c 0x61))))

;; the ASCII name-start map of lexbor css/syntax/res.h: A-Z, _, a-z
(defn- name-start-cp? [c]
  (or (<= 0x41 c 0x5A)
      (<= 0x61 c 0x7A)
      (= c 0x5F)))

;; name code points in that map also include digits and '-'
(defn- name-cp? [c]
  (or (name-start-cp? c) (digit-cp? c) (= c 0x2D)))

(defn- non-ascii-cp?
  "lexbor css/syntax state.c lxb_css_syntax_state_non_ascii."
  [c]
  (or (and (<= c 0x2040)
           (or (and (<= c 0x00F6)
                    (or (= c 0x00B7)
                        (and (>= c 0x00C0)
                             (or (<= c 0x00D6) (>= c 0x00D8)))))
               (and (>= c 0x00F8)
                    (or (and (<= c 0x1FFF)
                             (or (<= c 0x037D) (>= c 0x037F)))
                        (and (>= c 0x200C)
                             (or (<= c 0x200D) (>= c 0x203F)))))))
      (and (>= c 0x2070)
           (or (and (<= c 0xD7FF)
                    (or (<= c 0x218F)
                        (and (>= c 0x2C00)
                             (or (<= c 0x2FEF) (>= c 0x3001)))))
               (and (>= c 0xF900)
                    (or (and (<= c 0xFFFD)
                             (or (<= c 0xFDCF) (>= c 0xFDF0)))
                        (and (>= c 0x10000) (<= c 0x10FFFF))))))))

(defn- valid-escape?
  "Backslash followed by something other than a newline, or by nothing
  (lexbor lxb_css_syntax_state_valid_escape)."
  [s i n]
  (and (= 0x5C (cp-at s i))
       (let [j (inc i)]
         (or (>= j n)
             (let [c (cp-at s j)]
               (not (or (= c 0x0A) (= c 0x0C) (= c 0x0D))))))))

(defn- start-ident-sequence?
  "lexbor lxb_css_syntax_state_start_ident_sequence at index i."
  [s i n]
  (if (>= i n)
    false
    (let [c (cp-at s i)]
      (if (< c 0x80)
        (cond
          (= c 0x2D)
          (let [j (inc i)]
            (if (>= j n)
              false
              (let [c2 (cp-at s j)]
                (if (< c2 0x80)
                  (or (= c2 0x2D)
                      (name-start-cp? c2)
                      (valid-escape? s j n)
                      (= c2 0x00))
                  (non-ascii-cp? c2)))))

          (= c 0x5C)
          (valid-escape? s i n)

          :else
          (or (name-start-cp? c) (= c 0x00)))
        (non-ascii-cp? c)))))

(defn- start-number?
  "lexbor lxb_css_syntax_state_start_number at index i."
  [s i n]
  (let [c (cp-at s i)]
    (cond
      (or (= c 0x2B) (= c 0x2D))
      (let [j (inc i)]
        (if (>= j n)
          false
          (let [c2 (cp-at s j)]
            (cond
              (digit-cp? c2) true
              (= c2 0x2E) (and (< (inc j) n) (digit-cp? (cp-at s (inc j))))
              :else false))))

      (digit-cp? c) true
      (= c 0x2E) (and (< (inc i) n) (digit-cp? (cp-at s (inc i))))
      :else false)))

(defn- cp->str [c]
  (if (or (= c 0) (> c 0x10FFFF) (<= 0xD800 c 0xDFFF))
    "\uFFFD"
    (str (char c))))

;; --- escapes and identifiers --------------------------------------------------

(defn- hex-escape-tail
  "Consumes the optional single whitespace after a hex escape (lexbor
  lxb_css_syntax_state_escaped)."
  [s c data n]
  (let [d (cond
            (>= data n) data
            (= c 0x0D) (if (and (< (inc data) n) (= 0x0A (cp-at s (inc data))))
                         (+ data 2)
                         (inc data))
            (or (= c 0x09) (= c 0x0A) (= c 0x20) (= c 0x0C))
            (inc data)
            :else data)]
    d))

(defn- escaped
  "Decodes a CSS escape whose backslash is just before i; answers
  [decoded-string next-index] (lexbor lxb_css_syntax_state_escaped)."
  [s i n]
  (loop [count 0 value 0 data i]
    (cond
      (>= count 6)
      [(cp->str value) (hex-escape-tail s (if (>= data n) -1 (cp-at s data)) data n)]

      (>= data n)
      [(cp->str value) data]

      :else
      (let [c (cp-at s data)]
        (if (hex-cp? c)
          (recur (inc count) (+ (* value 16) (hex-val c)) (inc data))
          (if (zero? count)
            [(cp->str c) (inc data)]
            [(cp->str value) (hex-escape-tail s c data n)]))))))

(defn- consume-ident
  "Consumes a CSS identifier at i, decoding escapes; answers [string next-index]
  (lexbor lxb_css_syntax_state_consume_ident)."
  [s i n]
  (let [sb (StringBuilder.)]
    (loop [j i begin i]
      (if (>= j n)
        (do (when (< begin j) (.append sb (subs s begin j)))
            [(.toString sb) j])
        (let [c (cp-at s j)]
          (cond
            (and (< c 0x80) (name-cp? c))
            (recur (inc j) begin)

            (= c 0x5C)
            (let [k (inc j)]
              (if (and (< k n) (newline-cp? (cp-at s k)))
                (do (when (< begin j) (.append sb (subs s begin j)))
                    [(.toString sb) j])
                (let [[str1 j2] (escaped s k n)]
                  (when (< begin j) (.append sb (subs s begin j)))
                  (.append sb str1)
                  (recur j2 j2))))

            (= c 0x00)
            (do (when (< begin j) (.append sb (subs s begin j)))
                (.append sb "\uFFFD")
                (recur (inc j) (inc j)))

            (< c 0x80)
            (do (when (< begin j) (.append sb (subs s begin j)))
                [(.toString sb) j])

            (non-ascii-cp? c)
            (recur (inc j) begin)

            :else
            (do (when (< begin j) (.append sb (subs s begin j)))
                [(.toString sb) j])))))))

;; --- numbers ------------------------------------------------------------------

(defn- parse-number-str [^String s]
  (let [t (if (or (str/starts-with? s ".") (str/starts-with? s "+"))
            (str "0" s)
            s)]
    (try
      (parse-double t)
      (catch Exception _ 0.0))))

(defn- consume-numeric
  "Consumes a number at data starting at a digit or '.', including its optional
  fractional part and exponent, then checks for a dimension unit or percent
  sign. have-sign is the token's sign flag (the number value is positive here).
  Answers [token next-index] (lexbor consume_numeric and
  consume_numeric_name_start)."
  [s data n have-sign]
  (let [start data
        ;; integer digits
        i (loop [j data]
            (if (and (< j n) (digit-cp? (cp-at s j)))
              (recur (inc j))
              j))
        ;; fraction
        [i is-float] (if (and (< i n)
                              (= 0x2E (cp-at s i))
                              (< (inc i) n)
                              (digit-cp? (cp-at s (inc i))))
                        [(loop [j (inc i)]
                           (if (and (< j n) (digit-cp? (cp-at s j)))
                             (recur (inc j))
                             j))
                         true]
                        [i false])
        ;; exponent
        [num-end is-float]
        (if (and (< i n)
                 (let [c (cp-at s i)] (or (= c 0x45) (= c 0x65))))
          (let [k (inc i)
                k (if (and (< k n)
                           (let [c (cp-at s k)] (or (= c 0x2B) (= c 0x2D))))
                    (inc k)
                    k)]
            (if (and (< k n) (digit-cp? (cp-at s k)))
              [(loop [j k]
                 (if (and (< j n) (digit-cp? (cp-at s j)))
                   (recur (inc j))
                   j))
               true]
              [i is-float]))
          [i is-float])
        value (parse-number-str (subs s start num-end))
        token {:num value :is-float is-float :have-sign have-sign}]
    (cond
      (and (< num-end n) (start-ident-sequence? s num-end n))
      (let [[unit j] (consume-ident s num-end n)]
        [(assoc token :type :dimension :unit unit) j])

      (and (< num-end n) (= 0x25 (cp-at s num-end)))
      [(assoc token :type :percentage) (inc num-end)]

      :else
      [(assoc token :type :number) num-end])))

;; --- strings, comments, urls --------------------------------------------------

(defn- consume-string
  "Consumes a quoted string starting at the quote at i; answers
  [token next-index] (lexbor lxb_css_syntax_state_string)."
  [s i n]
  (let [mark (cp-at s i)
        sb (StringBuilder.)]
    (loop [j (inc i)]
      (if (>= j n)
        [{:type :string :value (.toString sb)} j]
        (let [c (cp-at s j)]
          (cond
            (= c 0x00)
            (do (.append sb "\uFFFD")
                (recur (inc j)))

            (newline-cp? c)
            [{:type :bad-string :value (.toString sb)} j]

            (= c 0x5C)
            (let [k (inc j)]
              (if (>= k n)
                (do (.append sb "\uFFFD")
                    (recur n))
                (let [c2 (cp-at s k)]
                  (cond
                    (= c2 0x0D)
                    (recur (if (and (< (inc k) n) (= 0x0A (cp-at s (inc k))))
                             (+ k 2)
                             (inc k)))
                    (or (= c2 0x0A) (= c2 0x0C))
                    (recur (inc k))
                    (= c2 0x00)
                    (do (.append sb "\uFFFD")
                        (recur (inc k)))
                    :else
                    (let [[str1 j2] (escaped s k n)]
                      (.append sb str1)
                      (recur j2))))))

            (= c mark)
            [{:type :string :value (.toString sb)} (inc j)]

            :else
            (do (.append sb (char c))
                (recur (inc j)))))))))

(defn- consume-comment
  "Skips a comment starting with /* at i; answers the index after it."
  [s i n]
  (let [j (+ i 2)]
    (loop [k j]
      (cond
        (>= k n) n
        (and (= 0x2A (cp-at s k))
             (< (inc k) n)
             (= 0x2F (cp-at s (inc k))))
        (+ k 2)
        :else (recur (inc k))))))

(defn- bad-url-token
  "Bad url: skips to the next ')' or EOF; answers [token next-index]."
  [s i n]
  (let [k (loop [j i]
            (cond
              (>= j n) n
              (= 0x29 (cp-at s j)) (inc j)
              (= 0x5C (cp-at s j)) (recur (min n (+ j 2)))
              :else (recur (inc j))))]
    [{:type :bad-url} k]))

(defn- consume-url
  "Consumes the contents of an unquoted url( starting at i (the first
  non-whitespace character after the open parenthesis); answers a token and
  next index."
  [s i n]
  (let [sb (StringBuilder.)]
    (loop [j i]
      (if (>= j n)
        [{:type :url :value (.toString sb)} j]
        (let [c (cp-at s j)]
          (cond
            (= c 0x29)
            [{:type :url :value (.toString sb)} (inc j)]

            (or (= c 0x22) (= c 0x27) (= c 0x28) (= c 0x0B) (= c 0x7F))
            (bad-url-token s j n)

            (= c 0x5C)
            (let [k (inc j)]
              (if (or (>= k n) (newline-cp? (cp-at s k)))
                (bad-url-token s k n)
                (let [[str1 j2] (escaped s k n)]
                  (.append sb str1)
                  (recur j2))))

            (whitespace-cp? c)
            (let [k (loop [q (inc j)]
                      (if (and (< q n) (whitespace-cp? (cp-at s q)))
                        (recur (inc q))
                        q))]
              (if (and (< k n) (= 0x29 (cp-at s k)))
                [{:type :url :value (.toString sb)} (inc k)]
                (if (>= k n)
                  [{:type :url :value (.toString sb)} k]
                  (bad-url-token s k n))))

            (or (<= c 0x08) (<= 0x0E c 0x1F))
            (bad-url-token s j n)

            :else
            (do (.append sb (char c))
                (recur (inc j)))))))))

(defn- consume-ident-like
  "Ident-like token starting at i (known to start an identifier). When
  url-check? is true a url(...) function becomes a url token (lexbor
  lxb_css_syntax_state_ident_like vs _not_url). Answers [token next-index]."
  [s i n url-check?]
  (let [[value j] (consume-ident s i n)]
    (if (and (< j n) (= 0x28 (cp-at s j)))
      (let [k (inc j)]
        (if (and url-check?
                 (= "url" (str/lower-case value)))
          ;; find the first non-whitespace after '('
          (let [q (loop [p k]
                    (if (and (< p n) (whitespace-cp? (cp-at s p)))
                      (recur (inc p))
                      p))]
            (if (or (>= q n)
                    (let [c (cp-at s q)] (or (= c 0x22) (= c 0x27))))
              [{:type :function :value value} k]
              (let [[tok j2] (consume-url s q n)]
                [tok j2])))
          [{:type :function :value value} k]))
      [{:type :ident :value value} j])))

;; --- tokenizer ----------------------------------------------------------------

(defn tokenize
  "Tokenizes the CSS text s into a vector of token maps ending in :eof."
  [^String s]
  (let [n (count s)]
    (loop [i 0 out (transient [])]
      (if (>= i n)
        (persistent! (conj! out {:type :eof}))
        (let [c (cp-at s i)]
          (cond
            (whitespace-cp? c)
            (let [j (loop [q i]
                      (if (and (< q n) (whitespace-cp? (cp-at s q)))
                        (recur (inc q))
                        q))]
              (recur j (conj! out {:type :whitespace})))

            (or (= c 0x22) (= c 0x27))
            (let [[tok j] (consume-string s i n)]
              (recur j (conj! out tok)))

            (= c 0x23)
            (let [j (inc i)]
              (if (>= j n)
                (recur (inc i) (conj! out {:type :delim :char (char c)}))
                (let [c2 (cp-at s j)
                      hash? (cond
                              (>= c2 0x80) (non-ascii-cp? c2)
                              (name-cp? c2) true
                              (= c2 0x00) true
                              (= c2 0x5C) (let [k (inc j)]
                                            (or (>= k n)
                                                (not (newline-cp? (cp-at s k)))))
                              :else false)]
                  (if hash?
                    (let [[value k] (consume-ident s j n)]
                      (recur k (conj! out {:type :hash :value value})))
                    (recur (inc i) (conj! out {:type :delim :char (char c)}))))))

            (= c 0x28)
            (recur (inc i) (conj! out {:type :l-paren}))

            (= c 0x29)
            (recur (inc i) (conj! out {:type :r-paren}))

            (= c 0x2C)
            (recur (inc i) (conj! out {:type :comma}))

            (= c 0x2D)
            (cond
              (start-number? s i n)
              (let [num-start (inc i)
                    [tok j] (consume-numeric s num-start n true)
                    tok (-> tok
                            (assoc :num (- (:num tok)))
                            (assoc :have-sign true))]
                (recur j (conj! out tok)))

              (and (<= (+ i 3) n)
                   (= 0x2D (cp-at s (inc i)))
                   (= 0x3E (cp-at s (+ i 2))))
              (recur (+ i 3) (conj! out {:type :cdc}))

              (start-ident-sequence? s i n)
              (let [[tok j] (consume-ident-like s i n false)]
                (recur j (conj! out tok)))

              :else
              (recur (inc i) (conj! out {:type :delim :char (char c)})))

            (= c 0x2E)
            (if (start-number? s i n)
              (let [[tok j] (consume-numeric s i n false)]
                (recur j (conj! out tok)))
              (recur (inc i) (conj! out {:type :delim :char (char c)})))

            (= c 0x2B)
            (let [j (inc i)]
              (if (>= j n)
                (recur j (conj! out {:type :delim :char (char c)}))
                (let [c2 (cp-at s j)
                      num-start (cond
                                  (digit-cp? c2) j
                                  (and (= c2 0x2E)
                                       (< (inc j) n)
                                       (digit-cp? (cp-at s (inc j))))
                                  j
                                  :else nil)]
                  (if num-start
                    (let [[tok k] (consume-numeric s num-start n true)]
                      (recur k (conj! out tok)))
                    (recur (inc i) (conj! out {:type :delim :char (char c)}))))))

            (= c 0x2F)
            (if (and (< (inc i) n) (= 0x2A (cp-at s (inc i))))
              (recur (consume-comment s i n) out)
              (recur (inc i) (conj! out {:type :delim :char (char c)})))

            (digit-cp? c)
            (let [[tok j] (consume-numeric s i n false)]
              (recur j (conj! out tok)))

            (= c 0x3A)
            (recur (inc i) (conj! out {:type :colon}))

            (= c 0x3B)
            (recur (inc i) (conj! out {:type :semicolon}))

            (= c 0x3C)
            (if (and (<= (+ i 4) n)
                     (= 0x21 (cp-at s (inc i)))
                     (= 0x2D (cp-at s (+ i 2)))
                     (= 0x2D (cp-at s (+ i 3))))
              (recur (+ i 4) (conj! out {:type :cdo}))
              (recur (inc i) (conj! out {:type :delim :char (char c)})))

            (= c 0x40)
            (if (start-ident-sequence? s (inc i) n)
              (let [[value j] (consume-ident s (inc i) n)]
                (recur j (conj! out {:type :at-keyword :value value})))
              (recur (inc i) (conj! out {:type :delim :char (char c)})))

            (= c 0x5B)
            (recur (inc i) (conj! out {:type :ls-bracket}))

            (= c 0x5C)
            (if (valid-escape? s i n)
              (let [[tok j] (consume-ident-like s i n true)]
                (recur j (conj! out tok)))
              (recur (inc i) (conj! out {:type :delim :char (char c)})))

            (= c 0x5D)
            (recur (inc i) (conj! out {:type :rs-bracket}))

            (= c 0x7B)
            (recur (inc i) (conj! out {:type :lc-bracket}))

            (= c 0x7D)
            (recur (inc i) (conj! out {:type :rc-bracket}))

            (name-start-cp? c)
            (let [url-check? (or (= c 0x55) (= c 0x75))
                  [tok j] (consume-ident-like s i n url-check?)]
              (recur j (conj! out tok)))

            (>= c 0x80)
            (if (non-ascii-cp? c)
              (let [[tok j] (consume-ident-like s i n false)]
                (recur j (conj! out tok)))
              (recur (inc i) (conj! out {:type :delim :char (char c)})))

            :else
            (recur (inc i) (conj! out {:type :delim :char (char c)}))))))))
