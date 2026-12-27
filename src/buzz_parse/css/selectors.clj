(ns buzz-parse.css.selectors
  "CSS selector parsing and matching, ported from lexbor's css/selectors
  (vendor lexbor 1.3) and selectors/selectors.c.

  (parse selector-string) answers a vector of complex selector maps or throws
  ex-info {:selector selector} for a selector lexbor's parser rejects.
  (find root selector-list) answers the elements under root, in document order,
  each matched once (lexbor LXB_SELECTORS_OPT_MATCH_FIRST); root itself is not
  matched.

  A complex selector is
    {:lead nil|:descendant|:child|:sibling|:following
     :compounds [compound ...]
     :combinators [:descendant|:child|:sibling|:following ...]}
  where :lead is set for relative selectors (inside :has) and :combinators[i]
  is the combinator between compounds i and i+1. A compound is
  {:simples [simple ...]} where a simple is one of
    {:type :any}
    {:type :element :name \"div\"}
    {:type :id :name \"x\"}
    {:type :class :name \"a\"}
    {:type :attribute :name \"class\" :match nil|:equal|:include|:dash|
                        :prefix|:suffix|:substring :value \"...\"
                        :modifier nil|:i|:s}
    {:type :pseudo-class :name :first-child}
    {:type :pseudo-function :name :is|:where|:not|:current|:has
                             :list [complex ...]}
    {:type :pseudo-function :name :nth-child|:nth-last-child
                             :anb [a b] :of [complex ...]|nil}
    {:type :pseudo-function :name :nth-of-type|:nth-last-of-type
                             :anb [a b]}
    {:type :pseudo-function :name :lexbor-contains
                             :str \"...\" :insensitive bool}"
  (:refer-clojure :exclude [find])
  (:require [clojure.string :as str]
            [buzz-parse.dom :as dom]
            [buzz-parse.css.syntax :as syntax]
            [buzz-parse.html.tag :as tag]))

;; --- parse errors and the token cursor ----------------------------------------

(defn- parse-fail! []
  (throw (ex-info "selector parse error" {::parse-error true})))

(defn- parse-failed? [e]
  (try
    (boolean (::parse-error (ex-data e)))
    (catch Exception _ false)))

(deftype Cursor [tokens ^:unsynchronized-mutable i])

(def ^:private eof-tok {:type :eof})

(defn- cur [c]
  (let [toks (.-tokens c)
        i (.-i c)
        last-i (dec (count toks))]
    (nth toks (if (< i last-i) i last-i))))

(defn- cur-type [c] (:type (cur c)))

(defn- next-tok [c]
  (let [toks (.-tokens c)
        i (.-i c)
        last-i (dec (count toks))]
    (nth toks (min (inc i) last-i))))

(defn- advance! [c]
  (when-not (= :eof (cur-type c))
    (set! (.-i c) (inc (.-i c))))
  nil)

(defn- skip-ws-one!
  "Skips at most one whitespace token (lexbor lxb_css_parser_token_wo_ws)."
  [c]
  (when (= :whitespace (cur-type c))
    (advance! c))
  (cur c))

(defn- skip-ws-all! [c]
  (loop []
    (when (= :whitespace (cur-type c))
      (advance! c)
      (recur)))
  nil)

(defn- skip-ws!
  "Skips all whitespace tokens, answering whether there were any."
  [c]
  (loop [seen false]
    (if (= :whitespace (cur-type c))
      (do (advance! c) (recur true))
      seen)))

(declare parse-complex-selector-list parse-complex-selector parse-compound
         parse-relative-selector parse-attribute! parse-pseudo! parse-anb!)

;; --- simple selector parsers --------------------------------------------------

(defn- parse-hash! [c]
  (let [t (cur c)]
    (advance! c)
    {:type :id :name (:value t)}))

(defn- parse-class! [c]
  (advance! c) ; consume '.'
  (let [t (cur c)]
    (when-not (= :ident (:type t))
      (parse-fail!))
    (advance! c)
    {:type :class :name (:value t)}))

(defn- parse-ns-ident-tail! [c]
  (let [t (cur c) ty (:type t)]
    (cond
      (= ty :ident)
      (let [nm (:value t)]
        (advance! c)
        {:type :element :name nm})

      (and (= ty :delim) (= 0x2A (int (:char t))))
      (do (advance! c) {:type :any})

      :else (parse-fail!))))

(defn- parse-element! [c]
  (let [t (cur c)
        nm (:value t)]
    (advance! c)
    (let [t2 (cur c)]
      (if (and (= :delim (:type t2)) (= 0x7C (int (:char t2))))
        (do (advance! c) (parse-ns-ident-tail! c))
        {:type :element :name nm}))))

(defn- parse-type-ns! [c]
  (let [t (cur c)]
    (if (= 0x2A (int (:char t)))
      (do
        (advance! c)
        (let [t2 (cur c)]
          (if (and (= :delim (:type t2)) (= 0x7C (int (:char t2))))
            (do (advance! c) (parse-ns-ident-tail! c))
            {:type :any})))
      ;; '|' start: empty namespace prefix
      (do (advance! c) (parse-ns-ident-tail! c)))))

;; attribute selectors ----------------------------------------------------------

(defn- parse-attribute-value! [c nm match value]
  (advance! c) ; consume the string/ident
  (skip-ws-one! c)
  (let [t (cur c) ty (:type t)]
    (cond
      (= ty :rs-bracket)
      (do (advance! c)
          {:type :attribute :name nm :match match :value value :modifier nil})

      (= ty :eof)
      {:type :attribute :name nm :match match :value value :modifier nil}

      (= ty :ident)
      (let [v (:value t)]
        (when-not (= 1 (count v))
          (parse-fail!))
        (let [ch (int (nth v 0))
              mod (cond
                    (or (= ch 0x69) (= ch 0x49)) :i
                    (or (= ch 0x73) (= ch 0x53)) :s
                    :else nil)]
          (when-not mod
            (parse-fail!))
          (advance! c)
          (skip-ws-one! c)
          (let [t2 (cur c)]
            (cond
              (= :rs-bracket (:type t2))
              (do (advance! c)
                  {:type :attribute :name nm :match match :value value
                   :modifier mod})

              (= :eof (:type t2))
              {:type :attribute :name nm :match match :value value
               :modifier mod}

              :else (parse-fail!)))))

      :else (parse-fail!))))

(defn- parse-attribute-assign! [c nm match]
  (let [t (cur c)]
    (when-not (and (= :delim (:type t)) (= 0x3D (int (:char t))))
      (parse-fail!))
    (advance! c)
    (skip-ws-one! c)
    (let [t2 (cur c) value (:value t2)]
      (when-not (or (= :string (:type t2)) (= :ident (:type t2)))
        (parse-fail!))
      (parse-attribute-value! c nm match value))))

(defn- parse-attribute-op! [c nm]
  (let [t (cur c) ty (:type t)]
    (cond
      (= ty :rs-bracket)
      (do (advance! c)
          {:type :attribute :name nm :match nil :value nil :modifier nil})

      (= ty :eof)
      {:type :attribute :name nm :match nil :value nil :modifier nil}

      (= ty :delim)
      (let [ch (int (:char t))]
        (cond
          (= ch 0x3D) ; =
          (do (advance! c)
              (skip-ws-one! c)
              (let [t2 (cur c) value (:value t2)]
                (when-not (or (= :string (:type t2)) (= :ident (:type t2)))
                  (parse-fail!))
                (parse-attribute-value! c nm :equal value)))

          (or (= ch 0x7E) (= ch 0x7C) (= ch 0x5E) (= ch 0x24) (= ch 0x2A))
          (let [m (cond
                    (= ch 0x7E) :include
                    (= ch 0x7C) :dash
                    (= ch 0x5E) :prefix
                    (= ch 0x24) :suffix
                    :else :substring)]
            (advance! c)
            (let [t2 (cur c)]
              (when-not (and (= :delim (:type t2)) (= 0x3D (int (:char t2))))
                (parse-fail!))
              (advance! c)
              (skip-ws-one! c)
              (let [t3 (cur c) value (:value t3)]
                (when-not (or (= :string (:type t3)) (= :ident (:type t3)))
                  (parse-fail!))
                (parse-attribute-value! c nm m value))))

          :else (parse-fail!)))

      :else (parse-fail!))))

(defn- parse-attribute! [c]
  (advance! c) ; consume '['
  (skip-ws-one! c)
  (let [t (cur c) ty (:type t)]
    (cond
      (and (= ty :delim) (= 0x7C (int (:char t))))
      ;; [|attr]
      (do
        (advance! c)
        (let [t2 (cur c)]
          (when-not (= :ident (:type t2))
            (parse-fail!))
          (let [nm (:value t2)]
            (advance! c)
            (skip-ws-one! c)
            (parse-attribute-op! c nm))))

      (= ty :ident)
      (let [nm (:value t)]
        (advance! c)
        (let [t2 (cur c)]
          (if (and (= :delim (:type t2)) (= 0x7C (int (:char t2))))
            (do
              (advance! c)
              (let [t3 (cur c)]
                (if (= :ident (:type t3))
                  ;; namespace prefix ignored by the matcher
                  (let [nm2 (:value t3)]
                    (advance! c)
                    (skip-ws-one! c)
                    (parse-attribute-op! c nm2))
                  ;; |= operator
                  (parse-attribute-assign! c nm :dash))))
            (do
              (when (= :whitespace (:type t2))
                (advance! c))
              (parse-attribute-op! c nm)))))

      :else (parse-fail!))))

;; pseudo selectors -------------------------------------------------------------

(def ^:private pseudo-class-names
  #{"active" "any-link" "blank" "checked" "disabled" "empty" "enabled"
    "first-child" "first-of-type" "focus" "hover" "last-child"
    "last-of-type" "link" "only-child" "only-of-type" "optional"
    "placeholder-shown" "read-only" "read-write" "required" "root"})

(def ^:private pseudo-function-names
  #{"is" "where" "has" "not" "current" "lexbor-contains" "nth-child"
    "nth-last-child" "nth-of-type" "nth-last-of-type"})

(defn- block-closer
  "The closer token lexbor's syntax parser expects for an opening token
  (parser.c types_push), or nil."
  [ty]
  (cond
    (or (= ty :function) (= ty :l-paren)) :r-paren
    (= ty :ls-bracket) :rs-bracket
    (= ty :lc-bracket) :rc-bracket
    :else nil))

(defn- closer-token? [ty]
  (or (= ty :r-paren) (= ty :rs-bracket) (= ty :rc-bracket)))

(defn- slice-until-rparen!
  "Collects the tokens of a function's argument list, advancing the cursor past
  the matching ')' when there is one (an unclosed function ends at EOF).
  Balanced (), [] and {} blocks nest, as in lexbor's component rule stack."
  [c]
  (let [toks (.-tokens c)
        start (.-i c)
        len (count toks)]
    (loop [i start stack []]
      (let [t (nth toks (min i (dec len)))
            ty (:type t)
            closer (block-closer ty)]
        (cond
          (= ty :eof)
          (do (set! (.-i c) i)
              (subvec toks start i))

          closer
          (recur (inc i) (conj stack closer))

          (closer-token? ty)
          (cond
            (and (= ty :r-paren) (empty? stack))
            (do (set! (.-i c) (inc i))
                (subvec toks start i))

            (and (seq stack) (= (peek stack) ty))
            (recur (inc i) (pop stack))

            :else
            (recur (inc i) stack))

          :else
          (recur (inc i) stack))))))

(defn- split-top-level-commas [tokens]
  (let [n (count tokens)]
    (loop [i 0 stack [] seg [] out []]
      (if (< i n)
        (let [t (nth tokens i) ty (:type t)
              closer (block-closer ty)]
          (cond
            closer
            (recur (inc i) (conj stack closer) (conj seg t) out)

            (closer-token? ty)
            (recur (inc i)
                   (if (and (seq stack) (= (peek stack) ty)) (pop stack) stack)
                   (conj seg t) out)

            (and (= ty :comma) (empty? stack))
            (recur (inc i) stack [] (conj out seg))

            :else
            (recur (inc i) stack (conj seg t) out)))
        (conj out seg)))))

(defn- parse-slice-complex-list [slice]
  (let [c (Cursor. (conj slice eof-tok) 0)]
    (parse-complex-selector-list c false)))

(defn- try-parse-segment [seg relative?]
  (try
    (let [c (Cursor. (conj seg eof-tok) 0)
          sel (if relative?
                (parse-relative-selector c)
                (parse-complex-selector c))]
      (if (= :eof (cur-type c))
        sel
        (parse-fail!)))
    (catch Exception e
      (if (parse-failed? e)
        nil
        (throw e)))))

(defn- parse-forgiving-list [slice relative?]
  (let [segs (split-top-level-commas slice)
        n (count segs)
        sels (loop [i 0 out []]
               (if (< i n)
                 (let [sel (try-parse-segment (nth segs i) relative?)]
                   (recur (inc i) (if (some? sel) (conj out sel) out)))
                 out))]
    (when (empty? sels)
      (parse-fail!))
    sels))

(defn- parse-lexbor-contains-tail? [c]
  (loop []
    (let [t (cur c) ty (:type t)]
      (cond
        (= ty :eof) false

        (= ty :whitespace)
        (do (advance! c) (recur))

        (= ty :ident)
        (let [v (:value t)]
          (if (and (= 1 (count v))
                   (let [ch (int (nth v 0))] (or (= ch 0x69) (= ch 0x49))))
            (do
              (advance! c)
              (when (= :whitespace (cur-type c))
                (advance! c))
              (if (= :eof (cur-type c))
                true
                (parse-fail!)))
            (parse-fail!)))

        :else (parse-fail!)))))

(defn- parse-lexbor-contains! [c]
  (loop []
    (let [t (cur c) ty (:type t)]
      (cond
        (= ty :whitespace)
        (do (advance! c) (recur))

        (or (= ty :string) (= ty :ident))
        (let [s (:value t)]
          (advance! c)
          (let [insensitive? (parse-lexbor-contains-tail? c)]
            {:type :pseudo-function :name :lexbor-contains
             :str s :insensitive insensitive?}))

        :else (parse-fail!)))))

(defn- parse-pseudo-function! [c fname]
  (cond
    (or (= fname :is) (= fname :where))
    (let [slice (slice-until-rparen! c)]
      {:type :pseudo-function :name fname
       :list (parse-forgiving-list slice false)})

    (= fname :has)
    (let [slice (slice-until-rparen! c)]
      {:type :pseudo-function :name :has
       :list (parse-forgiving-list slice true)})

    (or (= fname :not) (= fname :current))
    (let [slice (slice-until-rparen! c)]
      {:type :pseudo-function :name fname
       :list (parse-slice-complex-list slice)})

    (or (= fname :nth-child) (= fname :nth-last-child))
    (let [slice (slice-until-rparen! c)
          c2 (Cursor. (conj slice eof-tok) 0)
          [a b] (parse-anb! c2)]
      (skip-ws-one! c2)
      (let [t (cur c2)]
        (cond
          (and (= :ident (:type t))
               (= "of" (str/lower-case (:value t))))
          (do
            (advance! c2)
            (let [rest-toks (subvec (.-tokens c2) (.-i c2))
                  c3 (Cursor. rest-toks 0)
                  of-list (parse-complex-selector-list c3 false)]
              {:type :pseudo-function :name fname :anb [a b] :of of-list}))

          (= :eof (:type t))
          {:type :pseudo-function :name fname :anb [a b] :of nil}

          :else (parse-fail!))))

    (or (= fname :nth-of-type) (= fname :nth-last-of-type))
    (let [slice (slice-until-rparen! c)
          c2 (Cursor. (conj slice eof-tok) 0)
          [a b] (parse-anb! c2)]
      (skip-ws-one! c2)
      (when-not (= :eof (cur-type c2))
        (parse-fail!))
      {:type :pseudo-function :name fname :anb [a b]})

    (= fname :lexbor-contains)
    (let [slice (slice-until-rparen! c)
          c2 (Cursor. (conj slice eof-tok) 0)]
      (parse-lexbor-contains! c2))

    :else (parse-fail!)))

(defn- parse-pseudo! [c]
  (advance! c) ; consume ':'
  (let [t (cur c) ty (:type t)]
    (cond
      (= ty :ident)
      (let [nm (str/lower-case (:value t))]
        (when-not (contains? pseudo-class-names nm)
          (parse-fail!))
        (advance! c)
        {:type :pseudo-class :name (keyword nm)})

      (= ty :colon)
      ;; pseudo-elements are parsed by lexbor but none are supported
      (parse-fail!)

      (= ty :function)
      (let [nm (str/lower-case (:value t))]
        (when-not (contains? pseudo-function-names nm)
          (parse-fail!))
        (advance! c)
        (parse-pseudo-function! c (keyword nm)))

      :else (parse-fail!))))

;; An+B -------------------------------------------------------------------------

(defn- anb-number! [c a sign]
  (let [t (cur c)]
    (when-not (= :number (:type t))
      (parse-fail!))
    (when (or (:is-float t) (and (pos? sign) (:have-sign t)))
      (parse-fail!))
    (let [b (long (:num t))
          b (if (= sign 1) (- b) b)]
      (advance! c)
      [a b])))

(defn- parse-anb-ident-data! [c a tail]
  (if (empty? tail)
    (do
      (advance! c) ; consume ident/dimension token
      (skip-ws-one! c)
      (let [t (cur c) ty (:type t)]
        (cond
          (= ty :eof) [a 0]

          (= ty :number)
          (if (:have-sign t)
            (anb-number! c a 0)
            [a 0])

          (= ty :delim)
          (let [ch (int (:char t))]
            (cond
              (= ch 0x2D) (do (advance! c) (skip-ws-one! c) (anb-number! c a 1))
              (= ch 0x2B) (do (advance! c) (skip-ws-one! c) (anb-number! c a 2))
              :else [a 0]))

          :else [a 0])))
    (let [c0 (int (nth tail 0))]
      (when-not (= c0 0x2D)
        (parse-fail!))
      (let [tail2 (subs tail 1)]
        (if (empty? tail2)
          (do (advance! c) (skip-ws-one! c) (anb-number! c a 1))
          (let [n (count tail2)
                digits (loop [k 0 acc 0]
                         (if (< k n)
                           (let [ch (int (nth tail2 k))]
                             (if (<= 0x30 ch 0x39)
                               (recur (inc k) (+ (* acc 10) (- ch 0x30)))
                               (parse-fail!)))
                           acc))]
            (advance! c)
            [a (- digits)]))))))

(defn- parse-anb-ident! [c t]
  (let [v (:value t)
        n (count v)]
    (when (zero? n)
      (parse-fail!))
    (let [c0 (int (nth v 0))]
      (cond
        (or (= c0 0x6E) (= c0 0x4E))
        (parse-anb-ident-data! c 1 (subs v 1))

        (= c0 0x2D)
        (if (and (> n 1)
                 (let [c1 (int (nth v 1))] (or (= c1 0x6E) (= c1 0x4E))))
          (parse-anb-ident-data! c -1 (subs v 2))
          (parse-fail!))

        (and (= n 3) (= "odd" (str/lower-case v)))
        (do (advance! c) [2 1])

        (and (= n 4) (= "even" (str/lower-case v)))
        (do (advance! c) [2 0])

        :else (parse-fail!)))))

(defn- parse-anb! [c]
  (loop []
    (let [t (cur c) ty (:type t)]
      (cond
        (= ty :whitespace)
        (do (advance! c) (recur))

        (= ty :dimension)
        (do
          (when (:is-float t)
            (parse-fail!))
          (let [a (long (:num t))
                unit (:unit t)]
            (if (and (pos? (count unit))
                     (let [c0 (int (nth unit 0))] (or (= c0 0x6E) (= c0 0x4E))))
              (parse-anb-ident-data! c a (subs unit 1))
              (parse-fail!))))

        (= ty :ident)
        (parse-anb-ident! c t)

        (= ty :number)
        (do
          (when (:is-float t)
            (parse-fail!))
          (let [b (long (:num t))]
            (advance! c)
            [0 b]))

        (and (= ty :delim) (= 0x2B (int (:char t))))
        (do
          (advance! c)
          (let [t2 (cur c)]
            (when-not (= :ident (:type t2))
              (parse-fail!))
            (let [v (:value t2)
                  c0 (int (nth v 0))]
              (if (or (= c0 0x6E) (= c0 0x4E))
                (parse-anb-ident-data! c 1 (subs v 1))
                (parse-fail!)))))

        :else (parse-fail!)))))

;; compounds, complex selectors and lists ---------------------------------------

(defn- parse-first-simple! [c]
  (let [t (cur c) ty (:type t)]
    (cond
      (= ty :hash) (parse-hash! c)

      (and (= ty :delim) (= 0x2E (int (:char t))))
      (parse-class! c)

      (and (= ty :delim)
           (let [ch (int (:char t))] (or (= ch 0x2A) (= ch 0x7C))))
      (parse-type-ns! c)

      (= ty :ident) (parse-element! c)
      (= ty :ls-bracket) (parse-attribute! c)
      (= ty :colon) (parse-pseudo! c)
      :else (parse-fail!))))

(defn- parse-compound [c]
  (skip-ws-all! c)
  (let [first-s (parse-first-simple! c)]
    (loop [simples [first-s]]
      (let [t (cur c) ty (:type t)]
        (cond
          (= ty :hash)
          (recur (conj simples (parse-hash! c)))

          (= ty :ls-bracket)
          (recur (conj simples (parse-attribute! c)))

          (= ty :colon)
          (recur (conj simples (parse-pseudo! c)))

          (and (= ty :delim) (= 0x2E (int (:char t))))
          (recur (conj simples (parse-class! c)))

          :else
          {:simples simples})))))

(declare parse-complex-tail)

(defn- parse-complex-selector [c]
  (let [first-c (parse-compound c)]
    (parse-complex-tail c first-c nil)))

(defn- parse-relative-lead! [c]
  (loop []
    (let [t (cur c) ty (:type t)]
      (cond
        (= ty :whitespace)
        (do (advance! c) (recur))

        (= ty :delim)
        (let [ch (int (:char t))]
          (cond
            (= ch 0x3E) (do (advance! c) :child)
            (= ch 0x2B) (do (advance! c) :sibling)
            (= ch 0x7E) (do (advance! c) :following)
            (= ch 0x7C)
            (let [nx (next-tok c)]
              (if (and (= :delim (:type nx)) (= 0x7C (int (:char nx))))
                (parse-fail!) ; || column combinator is not supported by the matcher
                :descendant))
            :else :descendant))

        :else :descendant))))

(defn- parse-relative-selector [c]
  (let [lead (parse-relative-lead! c)
        first-c (parse-compound c)]
    (parse-complex-tail c first-c lead)))

(defn- parse-complex-tail [c first-c lead]
  (loop [compounds [first-c] combinators []]
    (let [ws? (skip-ws! c)
          t (cur c)
          ty (:type t)]
      (cond
        (or (= ty :comma) (= ty :eof))
        {:lead lead :compounds compounds :combinators combinators}

        (and (= ty :delim)
             (let [ch (int (:char t))] (or (= ch 0x3E) (= ch 0x2B) (= ch 0x7E))))
        (let [ch (int (:char t))
              comb (cond (= ch 0x3E) :child (= ch 0x2B) :sibling :else :following)]
          (advance! c)
          (let [nxt (parse-compound c)]
            (recur (conj compounds nxt) (conj combinators comb))))

        (and (= ty :delim) (= 0x7C (int (:char t))))
        (let [nx (next-tok c)]
          (if (and (= :delim (:type nx)) (= 0x7C (int (:char nx))))
            (do
              (advance! c)
              (advance! c)
              (let [nxt (parse-compound c)]
                (recur (conj compounds nxt) (conj combinators :cell))))
            (if ws?
              (let [nxt (parse-compound c)]
                (recur (conj compounds nxt) (conj combinators :descendant)))
              (parse-fail!))))

        ws?
        (let [nxt (parse-compound c)]
          (recur (conj compounds nxt) (conj combinators :descendant)))

        :else
        (parse-fail!)))))

(defn- parse-complex-selector-list [c relative?]
  (loop [out []]
    (let [sel (if relative?
                (parse-relative-selector c)
                (parse-complex-selector c))
          ty (cur-type c)]
      (cond
        (= ty :comma)
        (do (advance! c) (recur (conj out sel)))

        (= ty :eof)
        (conj out sel)

        :else (parse-fail!)))))

;; --- public parse -------------------------------------------------------------

(defn parse
  "Parses selector-string as a CSS selector list (lexbor
  lxb_css_selectors_parse). Throws ex-info {:selector selector} when the
  selector parser rejects it."
  [selector]
  (try
    (let [tokens (syntax/tokenize selector)
          c (Cursor. tokens 0)
          sels (parse-complex-selector-list c false)]
      (when-not (= :eof (cur-type c))
        (parse-fail!))
      sels)
    (catch Exception e
      (if (parse-failed? e)
        (throw (ex-info (str "invalid CSS selector: " selector)
                        {:selector selector}))
        (throw e)))))

;; --- matching -----------------------------------------------------------------

(def ^:private html-case-insensitive-attrs
  #{"accept" "accept-charset" "align" "alink" "axis" "bgcolor" "charset"
    "checked" "clear" "codetype" "color" "compact" "declare" "defer" "dir"
    "direction" "disabled" "enctype" "face" "frame" "hreflang" "http-equiv"
    "lang" "language" "link" "media" "method" "multiple" "nohref" "noresize"
    "noshade" "nowrap" "readonly" "rel" "rev" "rules" "scope" "scrolling"
    "selected" "shape" "target" "text" "type" "valign" "valuetype" "vlink"})

(defn- element? [node]
  (identical? :element (.-type node)))

(defn- ascii-whitespace? [ch]
  (or (= ch 0x20) (= ch 0x09) (= ch 0x0A) (= ch 0x0C) (= ch 0x0D)))

(defn- str-cmp [a b insensitive?]
  (if insensitive?
    (= (str/lower-case a) (str/lower-case b))
    (= a b)))

(defn- string-includes? [^String hay ^String needle]
  (let [hn (count hay)
        nn (count needle)]
    (if (zero? nn)
      true
      (loop [i 0]
        (if (> (+ i nn) hn)
          false
          (if (= (subs hay i (+ i nn)) needle)
            true
            (recur (inc i))))))))

(defn- find-attr
  "The attribute whose local name lowercases to nm-lower, or nil. Lexbor
  matches attributes by lowercased local-name id, ignoring namespaces."
  [node nm-lower]
  (let [attrs (or (.-attrs node) [])
        n (count attrs)]
    (loop [i 0]
      (if (< i n)
        (let [a (nth attrs i)]
          (if (= nm-lower (str/lower-case (name (.-name a))))
            a
            (recur (inc i))))
        nil))))

(defn- attr-present? [node nm-lower]
  (some? (find-attr node nm-lower)))

(defn- match-class-value
  "Whitespace-separated token match used by .class and [attr~=value]
  (lexbor lxb_selectors_match_class)."
  [^String target ^String src quirks?]
  (let [tn (count target)
        sn (count src)]
    (if (or (zero? sn) (< tn sn))
      false
      (loop [i 0 start 0]
        (if (< i tn)
          (let [ch (int (nth target i))]
            (if (ascii-whitespace? ch)
              (if (and (= (- i start) sn)
                       (str-cmp (subs target start i) src quirks?))
                true
                (if (< (- tn i) sn)
                  false
                  (recur (inc i) (inc i))))
              (recur (inc i) start)))
          (and (= (- tn start) sn)
               (str-cmp (subs target start tn) src quirks?)))))))

(defn- attr-match? [ctx node simple]
  (let [nm-lower (str/lower-case (:name simple))
        a (find-attr node nm-lower)]
    (if (nil? a)
      false
      (if (nil? (:match simple))
        true
        (let [trg (or (.-value a) "")
              src (:value simple)
              ins? (cond
                     (= :i (:modifier simple)) true
                     (= :s (:modifier simple)) false
                     :else (and (identical? :html (.-ns node))
                                (contains? html-case-insensitive-attrs nm-lower)))
              m (:match simple)
              tn (count trg)
              sn (count src)]
          (cond
            (= m :equal)
            (and (= tn sn) (str-cmp trg src ins?))

            (= m :include)
            (match-class-value trg src ins?)

            (= m :dash)
            (cond
              (= tn sn) (str-cmp trg src ins?)
              (> tn sn) (and (str-cmp (subs trg 0 sn) src ins?)
                             (= 0x2D (int (nth trg sn))))
              :else false)

            (= m :prefix)
            (and (pos? sn)
                 (>= tn sn)
                 (str-cmp (subs trg 0 sn) src ins?))

            (= m :suffix)
            (and (pos? sn)
                 (>= tn sn)
                 (str-cmp (subs trg (- tn sn)) src ins?))

            (= m :substring)
            (and (pos? sn)
                 (if ins?
                   (string-includes? (str/lower-case trg) (str/lower-case src))
                   (string-includes? trg src)))

            :else false))))))

;; pseudo-class helpers ---------------------------------------------------------

(defn- pseudo-disabled? [node]
  (if (attr-present? node "disabled")
    (let [node-tag (.-tag node)
          node-ns (.-ns node)]
      (if (or (contains? #{:button :input :select :textarea} node-tag)
              (zero? (tag/category node-tag node-ns)))
        true
        (loop [p (.-parent node)]
          (if p
            (if (identical? :fieldset (.-tag p))
              (let [fc (.-first-child p)]
                (if (or (nil? fc) (not (identical? :legend (.-tag fc))))
                  true
                  (recur (.-parent p))))
              (recur (.-parent p)))
            false))))
    false))

(defn- pseudo-empty? [node]
  (loop [child (.-first-child node)]
    (if child
      (if (identical? :comment (.-type child))
        (recur (.-next child))
        false)
      true)))

(defn- whitespace-only? [^String s]
  (let [n (count s)]
    (loop [i 0]
      (if (< i n)
        (if (ascii-whitespace? (int (nth s i)))
          (recur (inc i))
          false)
        true))))

(defn- pseudo-blank? [node]
  ;; lxb_dom_node_is_empty: no elements and only whitespace text/comments
  (let [ds (dom/descendants node)
        n (count ds)]
    (loop [i 0]
      (if (< i n)
        (let [d (nth ds i) ty (.-type d)]
          (cond
            (identical? :comment ty) (recur (inc i))
            (identical? :text ty) (if (whitespace-only? (or (.-data d) ""))
                                    (recur (inc i))
                                    false)
            :else false))
        true))))

(defn- countable-node? [node]
  (let [ty (.-type node)]
    (not (or (identical? :text ty) (identical? :comment ty)))))

(defn- first-child? [node]
  (loop [sib (.-prev node)]
    (if sib
      (if (countable-node? sib) false (recur (.-prev sib)))
      true)))

(defn- last-child? [node]
  (loop [sib (.-next node)]
    (if sib
      (if (countable-node? sib) false (recur (.-next sib)))
      true)))

(defn- first-of-type? [node]
  (let [node-tag (.-tag node)
        node-ns (.-ns node)]
    (loop [sib (.-prev node)]
      (if sib
        (if (and (element? sib)
                 (= node-tag (.-tag sib))
                 (= node-ns (.-ns sib)))
          false
          (recur (.-prev sib)))
        true))))

(defn- last-of-type? [node]
  (let [node-tag (.-tag node)
        node-ns (.-ns node)]
    (loop [sib (.-next node)]
      (if sib
        (if (and (element? sib)
                 (= node-tag (.-tag sib))
                 (= node-ns (.-ns sib)))
          false
          (recur (.-next sib)))
        true))))

(defn- read-write? [node]
  (let [node-tag (.-tag node)]
    (if (or (identical? :input node-tag) (identical? :textarea node-tag))
      (if (attr-present? node "readonly")
        false
        (not (pseudo-disabled? node)))
      false)))

(defn- pseudo-class-match? [ctx node nm]
  (let [node-tag (.-tag node)]
    (cond
      (= nm :active) (attr-present? node "active")
      (= nm :any-link) (and (contains? #{:a :area :map} node-tag)
                            (attr-present? node "href"))
      (= nm :blank) (pseudo-blank? node)
      (= nm :checked)
      (cond
          (identical? :input node-tag)
          (let [a (find-attr node "type")
                v (some-> a .-value)]
            (if (nil? v)
              false
              (let [vn (count v)]
                (or (and (= vn 8) (str-cmp v "checkbox" true)
                         (attr-present? node "checked"))
                    (and (= vn 5) (str-cmp v "radio" true)
                         (attr-present? node "checked"))))))

          (identical? :option node-tag)
          (attr-present? node "selected")

          :else
          (if (zero? (tag/category node-tag (.-ns node)))
            (attr-present? node "checked")
            false))

      (= nm :disabled) (pseudo-disabled? node)
      (= nm :empty) (pseudo-empty? node)
      (= nm :enabled) (not (pseudo-disabled? node))
      (= nm :first-child) (first-child? node)
      (= nm :first-of-type) (first-of-type? node)
      (= nm :focus) (attr-present? node "focus")
      (= nm :hover) (attr-present? node "hover")
      (= nm :last-child) (last-child? node)
      (= nm :last-of-type) (last-of-type? node)
      (= nm :link) (and (contains? #{:a :area :link} node-tag)
                        (attr-present? node "href"))
      (= nm :only-child) (and (first-child? node) (last-child? node))
      (= nm :only-of-type) (and (first-of-type? node) (last-of-type? node))
      (= nm :optional) (and (contains? #{:input :select :textarea} node-tag)
                            (not (attr-present? node "required")))
      (= nm :placeholder-shown) (and (contains? #{:input :textarea} node-tag)
                                     (attr-present? node "placeholder"))
      (= nm :read-only) (not (read-write? node))
      (= nm :read-write) (read-write? node)
      (= nm :required) (and (contains? #{:input :select :textarea} node-tag)
                            (attr-present? node "required"))
      (= nm :root) (identical? node (:root-elem ctx))
      :else false)))

;; sibling indexes and An+B ----------------------------------------------------

(defn- anb-match? [[a b] index]
  (if (zero? a)
    (and (>= b 0) (= b index))
    (let [diff (- index b)]
      (and (zero? (mod diff a))
           (if (pos? a) (>= diff 0) (<= diff 0))))))

(defn- sibling-index [node back?]
  (loop [sib (if back? (.-prev node) (.-next node))
         idx 1]
    (if sib
      (recur (if back? (.-prev sib) (.-next sib))
             (if (countable-node? sib) (inc idx) idx))
      idx)))

(defn- of-type-index [node back?]
  (let [node-tag (.-tag node)
        node-ns (.-ns node)]
    (loop [sib (if back? (.-prev node) (.-next node))
           idx 1]
      (if sib
        (recur (if back? (.-prev sib) (.-next sib))
               (if (and (element? sib)
                        (= node-tag (.-tag sib))
                        (= node-ns (.-ns sib)))
                 (inc idx)
                 idx))
        idx))))

;; forward/backward matching ----------------------------------------------------

(defn- prev-element-sibling [node]
  (loop [sib (.-prev node)]
    (cond
      (nil? sib) nil
      (element? sib) sib
      :else (recur (.-prev sib)))))

(defn- next-element-sibling [node]
  (loop [sib (.-next node)]
    (cond
      (nil? sib) nil
      (element? sib) sib
      :else (recur (.-next sib)))))

(defn- element-children [node]
  (let [cs (dom/children node)
        n (count cs)]
    (loop [i 0 out (transient [])]
      (if (< i n)
        (let [d (nth cs i)]
          (recur (inc i) (if (element? d) (conj! out d) out)))
        (persistent! out)))))

(defn- element-descendants [node]
  (let [ds (dom/descendants node)
        n (count ds)]
    (loop [i 0 out (transient [])]
      (if (< i n)
        (let [d (nth ds i)]
          (recur (inc i) (if (element? d) (conj! out d) out)))
        (persistent! out)))))

(defn- following-element-siblings [node]
  (loop [sib (.-next node) out (transient [])]
    (if sib
      (recur (.-next sib)
             (if (element? sib) (conj! out sib) out))
      (persistent! out))))

(defn- preceding-element-siblings [node]
  (loop [sib (.-prev node) out (transient [])]
    (if sib
      (recur (.-prev sib)
             (if (element? sib) (conj! out sib) out))
      (persistent! out))))

(defn- left-candidates [comb node]
  (cond
    (= comb :descendant)
    (loop [p (.-parent node) out (transient [])]
      (if p
        (recur (.-parent p) (if (element? p) (conj! out p) out))
        (persistent! out)))

    (= comb :child)
    (let [p (.-parent node)]
      (if (and p (element? p)) [p] []))

    (= comb :sibling)
    (let [s (prev-element-sibling node)]
      (if s [s] []))

    (= comb :following)
    (preceding-element-siblings node)

    :else []))

(defn- right-candidates [comb node]
  (cond
    (= comb :descendant) (element-descendants node)
    (= comb :child) (element-children node)
    (= comb :sibling)
    (let [s (next-element-sibling node)]
      (if s [s] []))
    (= comb :following) (following-element-siblings node)
    :else []))

(declare match-compound? match-complex? match-relative?)

(defn- match-complex-from [ctx node compounds combinators idx]
  (and (match-compound? ctx node (nth compounds idx))
       (if (zero? idx)
         true
         (let [comb (nth combinators (dec idx))]
           (when (= comb :cell)
             (throw (ex-info "unsupported column combinator"
                             {::match-error true})))
           (let [cands (left-candidates comb node)
                 cn (count cands)]
           (loop [j 0]
             (if (< j cn)
               (if (match-complex-from ctx (nth cands j) compounds
                                       combinators (dec idx))
                 true
                 (recur (inc j)))
               false)))))))

(defn- match-complex? [ctx node sel]
  (let [compounds (:compounds sel)
        n (count compounds)]
    (match-complex-from ctx node compounds (:combinators sel) (dec n))))

(defn- match-forward-chain? [ctx node compounds combinators idx]
  (and (match-compound? ctx node (nth compounds idx))
       (let [last-idx (dec (count compounds))]
         (if (= idx last-idx)
           true
           (let [comb (nth combinators idx)]
             (when (= comb :cell)
               (throw (ex-info "unsupported column combinator"
                               {::match-error true})))
             (let [cands (right-candidates comb node)
                   cn (count cands)]
             (loop [j 0]
               (if (< j cn)
                 (if (match-forward-chain? ctx (nth cands j) compounds
                                           combinators (inc idx))
                   true
                   (recur (inc j)))
                 false))))))))

(defn- match-relative? [ctx scope rel]
  (let [cands (right-candidates (:lead rel) scope)
        cn (count cands)]
    (loop [j 0]
      (if (< j cn)
        (if (match-forward-chain? ctx (nth cands j)
                                  (:compounds rel) (:combinators rel) 0)
          true
          (recur (inc j)))
        false))))

(defn- match-list? [ctx node sels]
  (let [n (count sels)]
    (loop [i 0]
      (if (< i n)
        (if (match-complex? ctx node (nth sels i))
          true
          (recur (inc i)))
        false))))

(defn- of-index [ctx node of-list back?]
  (let [on (count of-list)]
    (loop [sib (if back? (.-prev node) (.-next node))
           idx 1]
      (if sib
        (let [matches? (and (element? sib)
                            (loop [j 0]
                              (if (< j on)
                                (if (match-complex? ctx sib (nth of-list j))
                                  true
                                  (recur (inc j)))
                                false)))]
          (recur (if back? (.-prev sib) (.-next sib))
                 (if matches? (inc idx) idx)))
        idx))))

(defn- contains-text-child? [node target insensitive?]
  (loop [child (.-first-child node)]
    (if child
      (if (identical? :text (.-type child))
        (let [data (or (.-data child) "")]
          (if (if insensitive?
                (string-includes? (str/lower-case data) (str/lower-case target))
                (string-includes? data target))
            true
            (recur (.-next child))))
        (recur (.-next child)))
      false)))

(defn- pseudo-function-match? [ctx node fn-simple]
  (let [fname (:name fn-simple)]
    (cond
      (or (= fname :is) (= fname :where) (= fname :current))
      (match-list? ctx node (:list fn-simple))

      (= fname :not)
      (not (match-list? ctx node (:list fn-simple)))

      (= fname :has)
      (let [sels (:list fn-simple)
            n (count sels)]
        (loop [i 0]
          (if (< i n)
            (if (match-relative? ctx node (nth sels i))
              true
              (recur (inc i)))
            false)))

      (or (= fname :nth-child) (= fname :nth-last-child))
      (let [anb (:anb fn-simple)
            of (:of fn-simple)
            back? (= fname :nth-child)]
        (if of
          (if (match-list? ctx node of)
            (anb-match? anb (of-index ctx node of back?))
            false)
          (anb-match? anb (sibling-index node back?))))

      (or (= fname :nth-of-type) (= fname :nth-last-of-type))
      (let [anb (:anb fn-simple)
            back? (= fname :nth-of-type)]
        (anb-match? anb (of-type-index node back?)))

      (= fname :lexbor-contains)
      (contains-text-child? node (:str fn-simple) (:insensitive fn-simple))

      :else false)))

(defn- match-simple? [ctx node simple]
  (let [ty (:type simple)]
    (cond
      (= ty :any) true

      (= ty :element)
      (= (str/lower-case (:name simple))
         (str/lower-case (name (.-tag node))))

      (= ty :id)
      (let [a (find-attr node "id")]
        (if (nil? a)
          false
          (let [v (.-value a)]
            (if (nil? v)
              false
              (and (= (count v) (count (:name simple)))
                   (str-cmp v (:name simple) (:quirks? ctx)))))))

      (= ty :class)
      (let [a (find-attr node "class")]
        (if (nil? a)
          false
          (let [v (.-value a)]
            (if (nil? v)
              false
              (match-class-value v (:name simple) (:quirks? ctx))))))

      (= ty :attribute) (attr-match? ctx node simple)
      (= ty :pseudo-class) (pseudo-class-match? ctx node (:name simple))
      (= ty :pseudo-function) (pseudo-function-match? ctx node simple)
      :else false)))

(defn- match-compound? [ctx node compound]
  (let [simples (:simples compound)
        n (count simples)]
    (loop [i 0]
      (if (< i n)
        (if (match-simple? ctx node (nth simples i))
          (recur (inc i))
          false)
        true))))

;; --- public find --------------------------------------------------------------

(defn- owner-document [node]
  (loop [n node]
    (cond
      (nil? n) nil
      (identical? :document (.-type n)) n
      :else (recur (.-parent n)))))

(defn- document-root-element [doc]
  (when doc
    (let [cs (dom/children doc)
          n (count cs)]
      (loop [i 0]
        (if (< i n)
          (let [c (nth cs i)]
            (if (element? c) c (recur (inc i))))
          nil)))))

(defn find
  "The elements under root matching selector-list (a parsed selector list or a
  selector string), in document order, each matched once (lexbor
  lxb_selectors_find with LXB_SELECTORS_OPT_MATCH_FIRST). root itself is not
  matched."
  [root selector-list]
  (let [sels (if (string? selector-list)
               (parse selector-list)
               selector-list)
        doc (owner-document root)
        ctx {:quirks? (boolean (and doc (identical? :quirks (.-extra doc))))
             :root-elem (document-root-element doc)}
        nodes (dom/descendants root)
        n (count nodes)]
    (loop [i 0 out (transient [])]
      (if (< i n)
        (let [node (nth nodes i)]
          (if (and (element? node) (match-list? ctx node sels))
            (recur (inc i) (conj! out node))
            (recur (inc i) out)))
        (persistent! out)))))
