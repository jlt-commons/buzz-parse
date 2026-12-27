(ns buzz-parse.html.tokenizer.doctype
  "The DOCTYPE tokenizer states (lexbor html/tokenizer/state_doctype.c). A
  doctype token carries its name as the first attribute's name and the
  identifiers as :public and :system attributes' values; force-quirks? is set
  when the doctype is malformed enough to force quirks mode."
  (:require [buzz-parse.html.tokenizer.base :as base]))

(declare doctype)

(defn- keyword-at?
  "Whether the input at pos is kw, ASCII case-insensitively."
  [html len pos kw]
  (and (<= (+ pos (count kw)) len)
       (loop [i 0]
         (if (< i (count kw))
           (let [a (int (nth html (+ pos i)))
                 b (int (nth kw i))]
             (if (or (= a b) (= (- a 32) b))
               (recur (inc i))
               false))
           true))))

(defn- set-kind!
  [tkz]
  (let [t (.-token tkz)]
    (set! (.-kind t) :doctype)
    (set! (.-tag t) :doctype))
  nil)

(defn- force-quirks!
  [tkz]
  (set! (.-force-quirks? (.-token tkz)) true)
  nil)

(defn- add-named-attr!
  "Adds an attribute whose name is given, not read from the input (the
  :public and :system identifiers)."
  [tkz name]
  (let [a (base/add-attr! tkz)]
    (set! (.-name a) name)
    a))

(defn- end-value-at-eof!
  "Closes the current attribute's value at the end of the input, if it
  began."
  [tkz len]
  (let [a (base/last-attr tkz)]
    (when (some? (.-value a))
      (base/set-attr-value! tkz a len))))

(defn- quoted-identifier
  "The shared loop of the public and system identifier states: the value
  ends at quote."
  [tkz pos quote after-state]
  (let [a (base/last-attr tkz)]
    (when (and (nil? (.-value a)) (not (.-is-eof tkz)))
      (base/set-attr-value-begin! tkz a pos)))
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)
        a    (base/last-attr tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (cond
            (= c quote)
            (do (base/flush-run! tkz p)
                (base/set-attr-value! tkz a p)
                (base/go! tkz after-state)
                (inc p))

            (= c \>)
            (do (base/go! tkz :data-before)
                (force-quirks! tkz)
                (base/parse-error tkz :abrupt-doctype-public-identifier pos)
                (base/flush-run! tkz p)
                (base/set-attr-value! tkz a p)
                (base/token-done! tkz (inc p))
                (inc p))

            (= c \return)
            (do (base/cr-lf! tkz html len p)
                (recur (.-begin tkz)))

            (= c \u0000)
            (if (.-is-eof tkz)
              (do (if (nil? (.-value a))
                    (set! (.-value a) "")
                    (base/set-attr-value! tkz a len))
                  (base/parse-error tkz :eof-in-doctype pos)
                  (force-quirks! tkz)
                  (base/token-done! tkz (base/eof-end tkz))
                  (base/eof-end tkz))
              (do (base/replace-null! tkz p)
                  (base/parse-error tkz :unexpected-null-character p)
                  (recur (inc p))))

            :else (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

;; --- states ----------------------------------------------------------------------

(base/defstate doctype-before [tkz pos]
  (set-kind! tkz)
  (base/token-begin! tkz pos)
  (doctype tkz pos))

(defn- doctype
  "lexbor lxb_html_tokenizer_state_doctype: after `<!DOCTYPE`, the whitespace
  before the name."
  [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (case c (\tab \newline \formfeed \return \space) true false)
      (do (base/go! tkz :doctype-before-name) (inc pos))

      (= c \>)
      (do (base/go! tkz :doctype-before-name) pos)

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-doctype pos)
          (force-quirks! tkz)
          (base/token-done! tkz (base/eof-end tkz))
          (base/eof-end tkz))

      (= c \u0000)
      (do (base/parse-error tkz :missing-whitespace-before-doctype-name pos)
          (base/go! tkz :doctype-before-name)
          pos)

      :else
      (do (base/parse-error tkz :missing-whitespace-before-doctype-name pos)
          (base/go! tkz :doctype-before-name)
          pos))))

(base/defstate doctype-before-name [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (cond
            (case c (\tab \newline \formfeed \return \space) true false)
            (recur (inc p))

            (= c \u0000)
            (if (.-is-eof tkz)
              (do (base/parse-error tkz :eof-in-doctype p)
                  (force-quirks! tkz)
                  (base/token-done! tkz (base/eof-end tkz))
                  (base/eof-end tkz))
              (do (base/add-attr! tkz)
                  (base/reset-temp! tkz)
                  (base/set-begin! tkz p)
                  (base/replace-null! tkz p)
                  (base/parse-error tkz :unexpected-null-character p)
                  (base/go! tkz :doctype-name)
                  (inc p)))

            (= c \>)
            (do (force-quirks! tkz)
                (base/go! tkz :data-before)
                (base/parse-error tkz :missing-doctype-name p)
                (base/token-done! tkz (inc p))
                (inc p))

            :else
            (do (base/add-attr! tkz)
                (base/reset-temp! tkz)
                (base/set-begin! tkz p)
                (base/go! tkz :doctype-name)
                p)))
        len))))

(base/defstate doctype-name [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (cond
            (case c (\tab \newline \formfeed \return \space) true false)
            (do (base/flush-run! tkz p)
                (base/set-attr-name! tkz (base/last-attr tkz) p)
                (base/go! tkz :doctype-after-name)
                (inc p))

            (= c \>)
            (do (base/go! tkz :data-before)
                (base/flush-run! tkz p)
                (base/set-attr-name! tkz (base/last-attr tkz) p)
                (base/token-done! tkz (inc p))
                (inc p))

            (= c \u0000)
            (if (.-is-eof tkz)
              (do (base/set-attr-name! tkz (base/last-attr tkz) len)
                  (base/parse-error tkz :eof-in-doctype p)
                  (force-quirks! tkz)
                  (base/token-done! tkz (base/eof-end tkz))
                  (base/eof-end tkz))
              (do (base/replace-null! tkz p)
                  (base/parse-error tkz :unexpected-null-character p)
                  (recur (inc p))))

            :else (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate doctype-after-name [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (cond
            (case c (\tab \newline \formfeed \return \space) true false)
            (recur (inc p))

            (= c \>)
            (do (base/go! tkz :data-before)
                (base/token-done! tkz (inc p))
                (inc p))

            (and (= c \u0000) (.-is-eof tkz))
            (do (base/parse-error tkz :eof-in-doctype p)
                (force-quirks! tkz)
                (base/token-done! tkz (base/eof-end tkz))
                (base/eof-end tkz))

            (keyword-at? html len p "PUBLIC")
            (do (add-named-attr! tkz :public)
                (base/go! tkz :doctype-after-public-keyword)
                (+ p 6))

            (keyword-at? html len p "SYSTEM")
            (do (add-named-attr! tkz :system)
                (base/go! tkz :doctype-after-system-keyword)
                (+ p 6))

            :else
            (do (base/parse-error tkz :invalid-character-sequence-after-doctype-name p)
                (force-quirks! tkz)
                (base/go! tkz :doctype-bogus)
                p)))
        len))))

(base/defstate doctype-after-public-keyword [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (case c (\tab \newline \formfeed \return \space) true false)
      (do (base/go! tkz :doctype-before-public-identifier) (inc pos))
      (= c \") (do (base/parse-error tkz :missing-whitespace-after-doctype-public-keyword pos)
                   (base/go! tkz :doctype-public-identifier-double-quoted)
                   (inc pos))
      (= c \') (do (base/parse-error tkz :missing-whitespace-after-doctype-public-keyword pos)
                   (base/go! tkz :doctype-public-identifier-single-quoted)
                   (inc pos))
      (= c \>) (do (base/go! tkz :data-before)
                   (base/parse-error tkz :missing-doctype-public-identifier pos)
                   (force-quirks! tkz)
                   (base/token-done! tkz (inc pos))
                   (inc pos))
      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-doctype pos)
          (force-quirks! tkz)
          (base/token-done! tkz (base/eof-end tkz))
          (base/eof-end tkz))
      :else (do (base/parse-error tkz :missing-quote-before-doctype-public-identifier pos)
                (force-quirks! tkz)
                (base/go! tkz :doctype-bogus)
                pos))))

(base/defstate doctype-after-system-keyword [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (case c (\tab \newline \formfeed \return \space) true false)
      (do (base/go! tkz :doctype-before-system-identifier) (inc pos))
      (= c \") (do (base/parse-error tkz :missing-whitespace-after-doctype-system-keyword pos)
                   (base/go! tkz :doctype-system-identifier-double-quoted)
                   (inc pos))
      (= c \') (do (base/parse-error tkz :missing-whitespace-after-doctype-system-keyword pos)
                   (base/go! tkz :doctype-system-identifier-single-quoted)
                   (inc pos))
      (= c \>) (do (base/parse-error tkz :missing-doctype-system-identifier pos)
                   (force-quirks! tkz)
                   (base/go! tkz :data-before)
                   (base/token-done! tkz (inc pos))
                   (inc pos))
      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-doctype pos)
          (force-quirks! tkz)
          (base/token-done! tkz (base/eof-end tkz))
          (base/eof-end tkz))
      :else (do (base/parse-error tkz :missing-quote-before-doctype-system-identifier pos)
                (force-quirks! tkz)
                (base/go! tkz :doctype-bogus)
                pos))))

(defn- before-identifier
  "The shared turn of before-public-identifier and before-system-identifier."
  [tkz pos dq sq]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (case c (\tab \newline \formfeed \return \space) true false)
      (inc pos)

      (= c \") (do (base/go! tkz dq) (inc pos))
      (= c \') (do (base/go! tkz sq) (inc pos))

      (= c \>) (do (force-quirks! tkz)
                   (base/go! tkz :data-before)
                   (base/parse-error tkz :missing-doctype-public-identifier pos)
                   (base/token-done! tkz (inc pos))
                   (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-doctype pos)
          (force-quirks! tkz)
          (base/token-done! tkz (base/eof-end tkz))
          (base/eof-end tkz))

      :else (do (base/parse-error tkz :missing-quote-before-doctype-public-identifier pos)
                (force-quirks! tkz)
                (base/go! tkz :doctype-bogus)
                pos))))

(base/defstate doctype-before-public-identifier [tkz pos]
  (before-identifier tkz pos :doctype-public-identifier-double-quoted
                     :doctype-public-identifier-single-quoted))

(base/defstate doctype-before-system-identifier [tkz pos]
  (before-identifier tkz pos :doctype-system-identifier-double-quoted
                     :doctype-system-identifier-single-quoted))

(base/defstate doctype-public-identifier-double-quoted [tkz pos]
  (quoted-identifier tkz pos \" :doctype-after-public-identifier))

(base/defstate doctype-public-identifier-single-quoted [tkz pos]
  (quoted-identifier tkz pos \' :doctype-after-public-identifier))

(base/defstate doctype-system-identifier-double-quoted [tkz pos]
  (quoted-identifier tkz pos \" :doctype-after-system-identifier))

(base/defstate doctype-system-identifier-single-quoted [tkz pos]
  (quoted-identifier tkz pos \' :doctype-after-system-identifier))

(defn- after-identifier
  "The shared turn of after-public-identifier and
  between-public-and-system-identifiers: a quote starts the system identifier."
  [tkz pos error-code]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (case c (\tab \newline \formfeed \return \space) true false)
      (do (base/go! tkz :doctype-between-public-and-system-identifiers)
          (inc pos))

      (= c \>)
      (do (base/go! tkz :data-before)
          (base/token-done! tkz (inc pos))
          (inc pos))

      (= c \")
      (do (when error-code (base/parse-error tkz error-code pos))
          (add-named-attr! tkz :system)
          (base/go! tkz :doctype-system-identifier-double-quoted)
          (inc pos))

      (= c \')
      (do (when error-code (base/parse-error tkz error-code pos))
          (add-named-attr! tkz :system)
          (base/go! tkz :doctype-system-identifier-single-quoted)
          (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-doctype pos)
          (force-quirks! tkz)
          (base/token-done! tkz (base/eof-end tkz))
          (base/eof-end tkz))

      :else
      (do (base/parse-error tkz :missing-quote-before-doctype-system-identifier pos)
          (force-quirks! tkz)
          (base/go! tkz :doctype-bogus)
          pos))))

(base/defstate doctype-after-public-identifier [tkz pos]
  (after-identifier tkz pos :missing-whitespace-between-doctype-public-and-system-identifiers))

(base/defstate doctype-between-public-and-system-identifiers [tkz pos]
  (after-identifier tkz pos nil))

(base/defstate doctype-after-system-identifier [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (case c (\tab \newline \formfeed \return \space) true false)
      (inc pos)

      (= c \>)
      (do (base/go! tkz :data-before)
          (base/token-done! tkz (inc pos))
          (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-doctype pos)
          (force-quirks! tkz)
          (base/token-done! tkz (base/eof-end tkz))
          (base/eof-end tkz))

      :else
      (do (base/parse-error tkz :unexpected-character-after-doctype-system-identifier pos)
          (base/go! tkz :doctype-bogus)
          pos))))

(base/defstate doctype-bogus [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (cond
            (= c \>)
            (do (base/go! tkz :data-before)
                (base/token-done! tkz (inc p))
                (inc p))

            (and (= c \u0000) (.-is-eof tkz))
            (do (base/token-done! tkz (base/eof-end tkz))
                (base/eof-end tkz))

            :else (recur (inc p))))
        len))))
