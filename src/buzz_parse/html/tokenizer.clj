(ns buzz-parse.html.tokenizer
  "The tokenizer's core states: data, tags, attributes, bogus comments, markup
  declarations, CDATA sections, processing instructions and character
  references (lexbor html/tokenizer.c and tokenizer/state.c). The comment,
  doctype, rawtext, rcdata and script states are in the sibling namespaces;
  run! drives whatever states are registered."
  (:require [buzz-parse.html.token :as token]
            [buzz-parse.html.tokenizer.base :as base]))

(declare begin-tag-name value-begin! value-end-oef! start-attr! quoted-value
         matches-at? pi-to-comment! emit-pi! char-ref-dispatch
         hex-digit-value decimal-digit-value numeric-ref-end! char-ref-finish!)

(defn- skip!
  "Drops the input [stop, from): the text before stop stays, the run resumes
  at from."
  [tkz stop from]
  (base/splice! tkz stop "" from))

(defn- value-begin!
  "Starts the value of the last attribute at pos, once (lexbor
  token_attr_set_value_begin, guarded by value_begin == NULL)."
  [tkz pos]
  (let [a (base/last-attr tkz)]
    (when (and (nil? (.-value a)) (not (.-is-eof tkz)))
      (base/set-attr-value-begin! tkz a pos))))

(defn- value-end-oef!
  "Closes the last attribute's value at the end of the input, when it began."
  [tkz]
  (let [a (base/last-attr tkz)]
    (when (some? (.-value a))
      (base/set-attr-value! tkz a (.-len tkz)))))

(defn- start-attr!
  "Adds an attribute whose name starts at pos."
  [tkz pos]
  (base/add-attr! tkz)
  (base/reset-temp! tkz)
  (base/set-begin! tkz pos)
  nil)

(defn- begin-tag-name
  "The common turn of tag-open and end-tag-open onto a tag name: the text
  before the tag is emitted and the name's run starts at pos."
  [tkz pos end-tag]
  (base/go! tkz :tag-name)
  (base/emit-text! tkz :text (.-stop (.-token tkz)) pos)
  (base/token-begin! tkz pos)
  (set! (.-kind (.-token tkz)) :tag)
  (set! (.-end-tag? (.-token tkz)) end-tag)
  pos)

;; --- data ------------------------------------------------------------------------

(base/defstate data-before [tkz pos]
  (when-not (.-is-eof tkz)
    (base/token-begin! tkz pos))
  (base/go! tkz :data)
  pos)

(base/defstate data [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \< (do (base/flush-run! tkz p)
                   (set! (.-stop (.-token tkz)) p)
                   (base/go! tkz :tag-open)
                   (inc p))
            \& (do (set! (.-entity-start tkz) p)
                   (base/go! tkz :char-ref)
                   (base/set-return! tkz :data)
                   (inc p))
            \return (do (base/cr-lf! tkz html len p)
                   (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/emit-text! tkz :text len (base/eof-end tkz))
                         (base/eof-end tkz))
                     (do (set! (.-nulls (.-token tkz))
                               (inc (.-nulls (.-token tkz))))
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))
            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate plaintext-before [tkz pos]
  (when-not (.-is-eof tkz)
    (base/token-begin! tkz pos))
  (base/set-text-kind! tkz :text)
  (base/go! tkz :plaintext)
  pos)

(base/defstate plaintext [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \return (do (base/cr-lf! tkz html len p)
                   (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/emit-text! tkz :text len (base/eof-end tkz))
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))
            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

;; --- tags ------------------------------------------------------------------------

(base/defstate tag-open [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)
        stop (.-stop (.-token tkz))]
    (cond
      (base/alpha? c) (begin-tag-name tkz pos false)

      (= c \/) (do (base/go! tkz :end-tag-open) (inc pos))

      (= c \!) (do (base/go! tkz :markup-declaration-open)
                  (base/emit-text! tkz :text stop (inc pos))
                  (base/token-begin! tkz (inc pos))
                  (inc pos))

      (= c \?) (do (base/go! tkz :processing-instruction-open)
                  (base/emit-text! tkz :text stop (inc pos))
                  (base/token-begin! tkz pos)
                  (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/splice! tkz stop "<" pos)
          (base/emit-text! tkz :text pos (base/eof-end tkz))
          (base/parse-error tkz :eof-before-tag-name pos)
          (base/eof-end tkz))

      :else (do (base/splice! tkz stop "<" pos)
                (base/parse-error tkz :invalid-first-character-of-tag-name pos)
                (base/go! tkz :data)
                pos))))

(base/defstate end-tag-open [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)
        stop (.-stop (.-token tkz))]
    (cond
      (base/alpha? c) (begin-tag-name tkz pos true)

      (= c \>) (do (base/parse-error tkz :missing-end-tag-name pos)
                  (skip! tkz stop (inc pos))
                  (base/go! tkz :data)
                  (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/splice! tkz stop "</" pos)
          (base/emit-text! tkz :text pos (base/eof-end tkz))
          (base/parse-error tkz :eof-before-tag-name pos)
          (base/eof-end tkz))

      :else (do (base/go! tkz :bogus-comment-before)
                (base/parse-error tkz :invalid-first-character-of-tag-name pos)
                (base/emit-text! tkz :text stop pos)
                (base/token-begin! tkz pos)
                pos))))

(base/defstate tag-name [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \formfeed \return \space)
            (do (base/flush-run! tkz p)
                (base/set-tag! tkz p)
                (base/go! tkz :before-attribute-name)
                (inc p))

            \/ (do (base/flush-run! tkz p)
                   (base/set-tag! tkz p)
                   (base/go! tkz :self-closing-start-tag)
                   (inc p))

            \> (do (base/go! tkz :data-before)
                   (base/flush-run! tkz p)
                   (base/set-tag! tkz p)
                   (base/token-done! tkz (inc p))
                   (inc p))

            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-tag pos)
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))

            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

;; --- attributes ------------------------------------------------------------------

(base/defstate before-attribute-name [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \formfeed \return \space) (recur (inc p))
            \= (do (start-attr! tkz p)
                   (base/parse-error tkz :unexpected-equals-sign-before-attribute-name p)
                   (base/go! tkz :attribute-name)
                   (inc p))
            (\/ \>) (do (base/go! tkz :after-attribute-name) p)
            \u0000 (if (.-is-eof tkz)
                     (do (base/go! tkz :after-attribute-name) p)
                     (do (start-attr! tkz p)
                         (base/go! tkz :attribute-name)
                         p))
            (do (start-attr! tkz p)
                (base/go! tkz :attribute-name)
                p)))
        len))))

(base/defstate attribute-name [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \formfeed \return \space \/ \>)
            (do (base/flush-run! tkz p)
                (base/set-attr-name! tkz (base/last-attr tkz) p)
                (base/go! tkz :after-attribute-name)
                p)

            \u0000 (if (.-is-eof tkz)
                     (do (base/set-attr-name! tkz (base/last-attr tkz) len)
                         (base/go! tkz :after-attribute-name)
                         p)
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))

            \= (do (base/flush-run! tkz p)
                   (base/set-attr-name! tkz (base/last-attr tkz) p)
                   (base/go! tkz :before-attribute-value)
                   (inc p))

            (\" \' \<) (do (base/parse-error tkz :unexpected-character-in-attribute-name p)
                          (recur (inc p)))

            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate after-attribute-name [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \formfeed \return \space) (recur (inc p))
            \/ (do (base/go! tkz :self-closing-start-tag) (inc p))
            \= (do (base/go! tkz :before-attribute-value) (inc p))
            \> (do (base/go! tkz :data-before)
                   (base/token-done! tkz (inc p))
                   (inc p))
            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-tag (.-len tkz))
                         (base/eof-end tkz))
                     (do (start-attr! tkz p)
                         (base/go! tkz :attribute-name)
                         p))
            (do (start-attr! tkz p)
                (base/go! tkz :attribute-name)
                p)))
        len))))

(base/defstate before-attribute-value [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \formfeed \return \space) (recur (inc p))
            \" (do (base/go! tkz :attribute-value-double-quoted) (inc p))
            \' (do (base/go! tkz :attribute-value-single-quoted) (inc p))
            \> (do (base/go! tkz :data-before)
                   (base/parse-error tkz :missing-attribute-value pos)
                   (base/token-done! tkz (inc p))
                   (inc p))
            (do (base/go! tkz :attribute-value-unquoted) p)))
        len))))

(defn- quoted-value
  "The loop shared by the quoted attribute value states: the value ends at
  quote."
  [tkz pos quote return-state]
  (value-begin! tkz pos)
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \& (do (set! (.-entity-start tkz) p)
                   (base/go! tkz :char-ref-attr)
                   (base/set-return! tkz return-state)
                   (inc p))
            \return (do (base/cr-lf! tkz html len p)
                   (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (value-end-oef! tkz)
                         (base/parse-error tkz :eof-in-tag len)
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))
            (if (= c quote)
              (do (base/go! tkz :after-attribute-value-quoted)
                  (base/flush-run! tkz p)
                  (base/set-attr-value! tkz (base/last-attr tkz) p)
                  (inc p))
              (recur (inc p)))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate attribute-value-double-quoted [tkz pos]
  (quoted-value tkz pos \" :attribute-value-double-quoted))

(base/defstate attribute-value-single-quoted [tkz pos]
  (quoted-value tkz pos \' :attribute-value-single-quoted))

(base/defstate attribute-value-unquoted [tkz pos]
  (value-begin! tkz pos)
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \formfeed \return \space)
            (do (base/flush-run! tkz p)
                (base/set-attr-value! tkz (base/last-attr tkz) p)
                (base/go! tkz :before-attribute-name)
                (inc p))

            \& (do (set! (.-entity-start tkz) p)
                   (base/go! tkz :char-ref-attr)
                   (base/set-return! tkz :attribute-value-unquoted)
                   (inc p))

            \> (do (base/go! tkz :data-before)
                   (base/flush-run! tkz p)
                   (base/set-attr-value! tkz (base/last-attr tkz) p)
                   (base/token-done! tkz (inc p))
                   (inc p))

            \u0000 (if (.-is-eof tkz)
                     (do (value-end-oef! tkz)
                         (base/parse-error tkz :eof-in-tag len)
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))

            (\" \' \< \= \`)
            (do (base/parse-error tkz :unexpected-character-in-unquoted-attribute-value p)
                (recur (inc p)))

            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate after-attribute-value-quoted [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (case c (\tab \newline \formfeed \return \space) true false)
      (do (base/go! tkz :before-attribute-name) (inc pos))

      (= c \/) (do (base/go! tkz :self-closing-start-tag) (inc pos))

      (= c \>) (do (base/go! tkz :data-before)
                   (base/token-done! tkz (inc pos))
                   (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-tag (.-len tkz)) (base/eof-end tkz))

      :else (do (base/parse-error tkz :missing-whitespace-between-attributes pos)
                (base/go! tkz :before-attribute-name)
                pos))))

(base/defstate self-closing-start-tag [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \>) (do (base/go! tkz :data-before)
                   (set! (.-self-closing? (.-token tkz)) true)
                   (base/token-done! tkz (inc pos))
                   (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-tag (.-len tkz)) (base/eof-end tkz))

      :else (do (base/parse-error tkz :unexpected-solidus-in-tag pos)
                (base/go! tkz :before-attribute-name)
                pos))))

;; --- comments and markup declarations --------------------------------------------

(base/defstate bogus-comment-before [tkz pos]
  (base/set-text-kind! tkz :comment)
  (base/go! tkz :bogus-comment)
  pos)

(base/defstate bogus-comment [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \> (do (base/go! tkz :data-before)
                   (base/emit-text-now! tkz :comment p (inc p))
                   (inc p))
            \return (do (base/cr-lf! tkz html len p)
                   (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/emit-text-now! tkz :comment len (base/eof-end tkz))
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))
            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(defn- matches-at?
  "Whether html has s at p, ASCII case-insensitively."
  [html p s]
  (let [n (count s)]
    (and (<= (+ p n) (count html))
         (loop [i 0]
           (if (< i n)
             (let [a (int (nth html (+ p i)))
                   b (int (nth s i))]
               (if (or (= a b)
                       (and (<= 97 b 122) (= a (- b 32)))
                       (and (<= 65 b 90) (= a (+ b 32))))
                 (recur (inc i))
                 false))
             true)))))

(defn- has-at?
  "Whether html has s at p, exactly."
  [html p s]
  (let [n (count s)]
    (and (<= (+ p n) (count html))
         (loop [i 0]
           (if (< i n)
             (if (= (nth html (+ p i)) (nth s i))
               (recur (inc i))
               false)
             true)))))

(defn- bogus-comment!
  [tkz pos]
  (base/parse-error tkz :incorrectly-opened-comment pos)
  (base/go! tkz :bogus-comment-before)
  pos)

(base/defstate markup-declaration-open [tkz pos]
  (when-not (.-is-eof tkz)
    (base/token-begin! tkz pos))
  (let [html (.-html tkz)
        len  (.-len tkz)
        c    (if (< pos len) (nth html pos) \u0000)
        seven-left (<= (+ pos 7) len)]
    (cond
      ;; "<!--" opens a comment; "<!-" and anything else starting with "-" is
      ;; a bogus comment
      (and (= c \-)
           (< (inc pos) len)
           (= \- (nth html (inc pos))))
      (do (base/go! tkz :comment-before-start) (+ pos 2))

      (or (= c \D) (= c \d))
      (if (and seven-left (matches-at? html pos "doctype"))
        (do (base/go! tkz :doctype-before) (+ pos 7))
        (bogus-comment! tkz pos))

      (and (= c \[) seven-left (has-at? html pos "[CDATA["))
      (let [ns ((.-current-ns tkz))]
        (if (and ns (not= :html ns))
          (do (base/token-begin! tkz (+ pos 7))
              (base/go! tkz :cdata-section-before)
              (+ pos 7))
          (do (base/parse-error tkz :cdata-in-html-content pos)
              (base/go! tkz :bogus-comment-before)
              pos)))

      :else (bogus-comment! tkz pos))))

;; --- CDATA sections (foreign content only) ---------------------------------------

(base/defstate cdata-section-before [tkz pos]
  (base/token-begin! tkz (if (.-is-eof tkz) (.-len tkz) pos))
  (base/set-text-kind! tkz :text)
  (base/go! tkz :cdata-section)
  pos)

(base/defstate cdata-section [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \] (do (base/flush-run! tkz p)
                   (set! (.-stop (.-token tkz)) p)
                   (base/go! tkz :cdata-section-bracket)
                   (inc p))
            \return (do (base/cr-lf! tkz html len p)
                   (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-cdata pos)
                         (base/emit-text! tkz :text len (base/eof-end tkz))
                         (base/eof-end tkz))
                     (do (set! (.-nulls (.-token tkz))
                               (inc (.-nulls (.-token tkz))))
                         (recur (inc p))))
            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate cdata-section-bracket [tkz pos]
  (if (and (< pos (.-len tkz)) (= \] (nth (.-html tkz) pos)))
    (do (base/go! tkz :cdata-section-end) (inc pos))
    (do (base/splice! tkz (.-stop (.-token tkz)) "]" pos)
        (base/go! tkz :cdata-section)
        pos)))

(base/defstate cdata-section-end [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \]) (do (set! (.-stop (.-token tkz)) (inc (.-stop (.-token tkz))))
                   (inc pos))

      (= c \>) (do (base/go! tkz :data-before)
                   (base/emit-text! tkz :text (.-stop (.-token tkz)) (inc pos))
                   (inc pos))

      :else (do (base/splice! tkz (.-stop (.-token tkz)) "]]" pos)
                (base/go! tkz :cdata-section)
                pos))))

;; --- processing instructions -----------------------------------------------------

(base/defstate processing-instruction-open [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (or (base/alpha? c) (= c \_))
      (do (base/go! tkz :processing-instruction-target)
          (base/set-text-kind! tkz :processing-instruction)
          pos)

      (.-is-eof tkz)
      (do (base/parse-error tkz :eof-in-processing-instruction pos)
          (base/eof-end tkz))

      :else (do (base/parse-error tkz :invalid-first-character-of-processing-instruction-name pos)
                (base/go! tkz :bogus-comment-before)
                pos))))

(defn- pi-to-comment!
  "Turns the processing instruction into a bogus comment holding everything
  from the question mark on (lexbor processing_instruction_to_comment)."
  [tkz pos]
  (base/go! tkz :bogus-comment-before)
  pos)

(defn- pi-target-end!
  "The target ends at p: record it, or turn the xml declaration into a
  comment, and move on to the data."
  [tkz p]
  (let [target (subs (.-html tkz) (inc (.-begin tkz)) p)
        lower  (base/ascii-lower target)]
    (if (or (= lower "xml") (= lower "xml-stylesheet"))
      (do (base/parse-error tkz :duplicate-unique-attribute p)
          (pi-to-comment! tkz p))
      (do (set! (.-target (.-token tkz)) target)
          (base/set-begin! tkz p)
          (base/go! tkz :processing-instruction-after-target)
          p))))

(base/defstate processing-instruction-target [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \return \formfeed \space \? \>) (pi-target-end! tkz p)
            (\- \_) (recur (inc p))
            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-processing-instruction pos)
                         (base/eof-end tkz))
                     (do (base/parse-error tkz :invalid-character-in-processing-instruction-name p)
                         (pi-to-comment! tkz p)))
            (if (base/alnum? c)
              (recur (inc p))
              (do (base/parse-error tkz :invalid-character-in-processing-instruction-name p)
                  (pi-to-comment! tkz p)))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate processing-instruction-after-target [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            (\tab \newline \return \formfeed \space) (recur (inc p))
            (do (base/set-begin! tkz p)
                (base/go! tkz :processing-instruction-data)
                p)))
        len))))

(defn- emit-pi!
  "Emits the processing instruction token whose data ends at upto."
  [tkz upto pos]
  (base/flush-run! tkz upto)
  (set! (.-data (.-token tkz)) (base/text tkz upto))
  (base/token-done! tkz pos)
  pos)

(base/defstate processing-instruction-data [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \? (do (base/flush-run! tkz p)
                   (base/go! tkz :processing-instruction-questionable)
                   (inc p))
            \> (do (base/go! tkz :data-before)
                   (emit-pi! tkz p (inc p)))
            \return (do (base/cr-lf! tkz html len p)
                   (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-processing-instruction pos)
                         (base/eof-end tkz))
                     (recur (inc p)))
            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate processing-instruction-questionable [tkz pos]
  (cond
    (and (< pos (.-len tkz)) (= \> (nth (.-html tkz) pos)))
    (do (base/go! tkz :data-before)
        (emit-pi! tkz (dec pos) (inc pos)))

    (.-is-eof tkz)
    (do (base/parse-error tkz :eof-in-processing-instruction pos)
        (base/eof-end tkz))

    :else (do (base/splice! tkz (dec pos) "?" pos)
              (base/go! tkz :processing-instruction-data)
              pos)))

;; --- character references --------------------------------------------------------

(base/defstate char-ref [tkz pos]
  (set! (.-is-attribute tkz) false)
  (char-ref-dispatch tkz pos))

(base/defstate char-ref-attr [tkz pos]
  (set! (.-is-attribute tkz) true)
  (char-ref-dispatch tkz pos))

(defn- char-ref-dispatch
  "lexbor _lxb_html_tokenizer_state_char_ref: a name, a number, or a literal
  ampersand."
  [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (base/alnum? c) (do (base/go! tkz :char-ref-named) pos)
      (= c \#) (do (base/go! tkz :char-ref-numeric) (inc pos))
      :else (do (set! (.-state tkz) (.-state-return tkz)) pos))))

(base/defstate char-ref-ambiguous-ampersand [tkz pos]
  ;; lexbor char_ref_ambiguous_ampersand: the alphanumerics after the
  ;; ampersand are literal text
  (let [html (.-html tkz)
        len  (.-len tkz)]
    (loop [p pos]
      (if (and (< p len) (base/alnum? (nth html p)))
        (recur (inc p))
        (do (when (and (< p len) (= \; (nth html p)))
              (base/parse-error tkz :unknown-named-character-reference p))
            (set! (.-state tkz) (.-state-return tkz))
            p)))))

(base/defstate char-ref-named [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        amp  (.-entity-start tkz)]
    (loop [p pos node 1 match 0 match-end pos]
      (if (< p len)
        (let [n (base/entity-find node (nth html p))]
          (if (zero? n)
            (if (zero? match)
              (do (base/go! tkz :char-ref-ambiguous-ampersand) p)
              (char-ref-finish! tkz p match match-end amp))
            (if (pos? (count (base/entity-value n)))
              (recur (inc p) (base/entity-next n) n (inc p))
              (recur (inc p) (base/entity-next n) match match-end))))
        (if (zero? match)
          (do (base/go! tkz :char-ref-ambiguous-ampersand) len)
          (char-ref-finish! tkz len match match-end amp))))))

(defn- char-ref-finish!
  "lexbor the tail of state_char_ref_named: decode, or keep the reference
  literal when an attribute value's legacy reference would swallow a name."
  [tkz pos match match-end amp]
  (set! (.-state tkz) (.-state-return tkz))
  (let [semicolon? (= 59 (base/entity-key match))]
    (if (and (.-is-attribute tkz) (not semicolon?))
      (let [ch (if (< match-end pos)
                 (nth (.-html tkz) match-end)
                 (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000))]
        (if (or (= ch \=) (base/alnum? ch))
          pos
          (do (base/splice! tkz amp (base/entity-value match) match-end)
              pos)))
      (do (when-not semicolon?
            (base/parse-error tkz :missing-semicolon-after-character-reference pos))
          (base/splice! tkz amp (base/entity-value match) match-end)
          pos))))

(base/defstate char-ref-numeric [tkz pos]
  (set! (.-entity-number tkz) 0)
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (or (= c \x) (= c \X))
      (do (base/go! tkz :char-ref-hexadecimal-start) (inc pos))
      (do (base/go! tkz :char-ref-decimal-start) pos))))

(defn- hex-digit-value [c]
  (let [n (int c)]
    (cond
      (<= 48 n 57) (- n 48)
      (<= 65 n 70) (- n 55)
      (<= 97 n 102) (- n 87)
      :else nil)))

(defn- decimal-digit-value [c]
  (let [n (int c)]
    (when (<= 48 n 57) (- n 48))))

(defn- numeric-ref-end!
  "lexbor char_ref_numeric_end: validate entity-number and decode it."
  [tkz pos]
  (let [n   (.-entity-number tkz)
        amp (.-entity-start tkz)]
    (cond
      (zero? n)
      (do (base/parse-error tkz :null-character-reference amp)
          (base/splice! tkz amp base/replacement pos))

      (> n 0x10FFFF)
      (do (base/parse-error tkz :character-reference-outside-unicode-range amp)
          (base/splice! tkz amp base/replacement pos))

      (<= 0xD800 n 0xDFFF)
      (do (base/parse-error tkz :surrogate-character-reference amp)
          (base/splice! tkz amp base/replacement pos))

      :else
      (do (when (or (<= 0xFDD0 n 0xFDEF)
                    (and (= 0xFFFE (bit-and n 0xFFFE)) (<= n 0x10FFFF)))
            (base/parse-error tkz :noncharacter-character-reference amp))
          (when (or (and (<= n 0x1F)
                         (not (or (= n 9) (= n 10) (= n 12) (= n 13))))
                    (<= 0x7F n 0x9F))
            (base/parse-error tkz :control-character-reference amp))
          (base/splice! tkz amp
                         (str (char (if (<= n 0x9F) (nth base/numeric-replacement n) n)))
                         pos))))
  pos)

(defn- numeric-ref-digits
  "The loop of the hexadecimal and decimal reference states; the reference
  ends at the first char that is not a digit, the end of the input included."
  [tkz pos digit-value shift]
  (let [html (.-html tkz)
        len  (.-len tkz)]
    (loop [p pos]
      (if-let [d (and (< p len) (digit-value (nth html p)))]
        (do (when (<= (.-entity-number tkz) 0x10FFFF)
              (set! (.-entity-number tkz)
                    (+ (* (.-entity-number tkz) shift) d)))
            (recur (inc p)))
        (do (set! (.-state tkz) (.-state-return tkz))
            (if (and (< p len) (= \; (nth html p)))
              (numeric-ref-end! tkz (inc p))
              (do (base/parse-error tkz :missing-semicolon-after-character-reference p)
                  (numeric-ref-end! tkz p))))))))

(base/defstate char-ref-hexadecimal-start [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (hex-digit-value c)
      (do (base/go! tkz :char-ref-hexadecimal) pos)
      (do (base/parse-error tkz :absence-of-digits-in-numeric-character-reference pos)
          (set! (.-state tkz) (.-state-return tkz))
          pos))))

(base/defstate char-ref-decimal-start [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (decimal-digit-value c)
      (do (base/go! tkz :char-ref-decimal) pos)
      (do (base/parse-error tkz :absence-of-digits-in-numeric-character-reference pos)
          (set! (.-state tkz) (.-state-return tkz))
          pos))))

(base/defstate char-ref-hexadecimal [tkz pos]
  (numeric-ref-digits tkz pos hex-digit-value 16))

(base/defstate char-ref-decimal [tkz pos]
  (numeric-ref-digits tkz pos decimal-digit-value 10))

;; --- driving ---------------------------------------------------------------------

(defn tokenize!
  "Tokenizes the whole input, then runs the EOF pass and hands the callback a
  final :eof token (lexbor lxb_html_tokenizer_chunk and lxb_html_tokenizer_end)."
  [tkz]
  (let [len (.-len tkz)
        end (inc len)
        t   (.-token tkz)]
    (set! (.-end tkz) len)
    (loop []
      (when (and (nil? (.-status tkz)) (< (.-pos tkz) len))
        (set! (.-pos tkz) ((.-state tkz) tkz (.-pos tkz)))
        (recur)))
    (when (nil? (.-status tkz))
      (set! (.-is-eof tkz) true)
      (set! (.-end tkz) end)
      (loop []
        (when (and (nil? (.-status tkz)) (< (.-pos tkz) end))
          (set! (.-pos tkz) ((.-state tkz) tkz (.-pos tkz)))
          (recur)))
      (set! (.-is-eof tkz) false))
    (when (nil? (.-status tkz))
      (token/clean! t)
      (set! (.-kind t) :eof)
      (set! (.-tag t) :eof)
      ((.-callback tkz) tkz t)
      (token/clean! t))
    tkz))

(defn set-state-by-tag!
  "Switches the tokenizer for the element just opened in ns (lexbor
  lxb_html_tokenizer_set_state_by_tag)."
  [tkz scripting? tag ns]
  (if (not= :html ns)
    (base/go! tkz :data-before)
    (case tag
      (:title :textarea)
      (do (set! (.-tmp-tag tkz) tag) (base/go! tkz :rcdata-before))

      (:style :xmp :iframe :noembed :noframes)
      (do (set! (.-tmp-tag tkz) tag) (base/go! tkz :rawtext-before))

      :script
      (do (set! (.-tmp-tag tkz) tag) (base/go! tkz :script-before))

      :noscript
      (if scripting?
        (do (set! (.-tmp-tag tkz) tag) (base/go! tkz :rawtext-before))
        (base/go! tkz :data-before))

      :plaintext
      (base/go! tkz :plaintext-before)

      nil))
  nil)

(defn set-state!
  "Switches the tokenizer to a named state for a tag: the tree builder's
  generic RAWTEXT and RCDATA parsing."
  [tkz state tag]
  (set! (.-tmp-tag tkz) tag)
  (base/go! tkz state))
