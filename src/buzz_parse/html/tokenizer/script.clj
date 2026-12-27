(ns buzz-parse.html.tokenizer.script
  "The script data tokenizer states (lexbor html/tokenizer/state_script.c):
  script data, the escaped section an HTML comment opens inside a script
  element, and the double-escaped section a <script> tag opens inside that."
  (:require [buzz-parse.html.tokenizer.base :as base]
            [buzz-parse.html.tokenizer.rawtext :as rawtext]))

(defn- word-is-script?
  "Whether the input [from, to) is \"script\", ASCII case-insensitively."
  [html from to]
  (let [n (- to from)]
    (and (= n 6)
         (loop [i 0]
           (if (< i n)
             (let [c (int (nth html (+ from i)))
                   c (if (<= 65 c 90) (+ c 32) c)
                   d (int (nth "script" i))]
               (if (= c d)
                 (recur (inc i))
                 false))
             true)))))

(defn- word-end
  "The index of the first character at or after pos that is not an ASCII
  letter."
  [html len pos]
  (loop [i pos]
    (if (and (< i len) (base/alpha? (nth html i)))
      (recur (inc i))
      i)))

(defn- word-terminator?
  [c]
  (case c (\tab \newline \formfeed \return \space \/ \>) true false))

(base/defstate script-before [tkz pos]
  (when-not (.-is-eof tkz)
    (base/token-begin! tkz pos))
  (base/set-text-kind! tkz :text)
  (base/go! tkz :script-data)
  pos)

(base/defstate script-data [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \< (do (set! (.-stop (.-token tkz)) p)
                   (base/go! tkz :script-data-less-than-sign)
                   (inc p))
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

(base/defstate script-data-less-than-sign [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \/) (do (base/go! tkz :script-data-end-tag-open) (inc pos))
      (= c \!) (do (base/go! tkz :script-data-escape-start) (inc pos))
      :else (do (base/go! tkz :script-data) pos))))

(base/defstate script-data-end-tag-open [tkz pos]
  (rawtext/end-tag tkz pos :script-data))

;; alias: lexbor splits the scan into end_tag_open and end_tag_name
(base/defstate script-data-end-tag-name [tkz pos]
  (rawtext/end-tag tkz pos :script-data))

(base/defstate script-data-escape-start [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (= c \-)
      (do (base/go! tkz :script-data-escape-start-dash) (inc pos))
      (do (base/go! tkz :script-data) pos))))

(base/defstate script-data-escape-start-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (= c \-)
      (do (base/go! tkz :script-data-escaped-dash-dash) (inc pos))
      (do (base/go! tkz :script-data) pos))))

(base/defstate script-data-escaped [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \- (do (base/go! tkz :script-data-escaped-dash) (inc p))
            \< (do (set! (.-stop (.-token tkz)) p)
                   (base/go! tkz :script-data-escaped-less-than-sign)
                   (inc p))
            \return (do (base/cr-lf! tkz html len p)
                        (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-script-html-comment-like-text p)
                         (base/emit-text! tkz :text len (base/eof-end tkz))
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))
            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate script-data-escaped-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \-) (do (base/go! tkz :script-data-escaped-dash-dash) (inc pos))
      (= c \<) (do (set! (.-stop (.-token tkz)) pos)
                   (base/go! tkz :script-data-escaped-less-than-sign)
                   (inc pos))
      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-script-html-comment-like-text pos)
          (base/emit-text! tkz :text pos (base/eof-end tkz))
          (base/eof-end tkz))
      (= c \u0000) (do (base/replace-null! tkz pos)
                       (base/parse-error tkz :unexpected-null-character pos)
                       (base/go! tkz :script-data-escaped)
                       (inc pos))
      :else (do (base/go! tkz :script-data-escaped) pos))))

(base/defstate script-data-escaped-dash-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \-) (inc pos)
      (= c \<) (do (set! (.-stop (.-token tkz)) pos)
                   (base/go! tkz :script-data-escaped-less-than-sign)
                   (inc pos))
      (= c \>) (do (base/go! tkz :script-data) pos)
      :else (do (base/go! tkz :script-data-escaped) pos))))

(base/defstate script-data-escaped-less-than-sign [tkz pos]
  (let [html (.-html tkz)
        c (if (< pos (.-len tkz)) (nth html pos) \u0000)]
    (cond
      (= c \/) (do (base/go! tkz :script-data-escaped-end-tag-open) (inc pos))
      (base/alpha? c) (do (set! (.-entity-start tkz) pos)
                          (base/go! tkz :script-data-double-escape-start)
                          pos)
      :else (do (base/go! tkz :script-data-escaped) pos))))

(base/defstate script-data-escaped-end-tag-open [tkz pos]
  (rawtext/end-tag tkz pos :script-data-escaped))

(base/defstate script-data-escaped-end-tag-name [tkz pos]
  (rawtext/end-tag tkz pos :script-data-escaped))

(defn- escape-word
  "lexbor script_data_double_escape_start and double_escape_end: the letters
  after `<` (or `</`) are read to their terminator; if they spell script the
  section switches to the state the terminator picks, otherwise to the other."
  [tkz pos on-script on-other]
  (let [html (.-html tkz)
        len  (.-len tkz)
        r    (word-end html len pos)
        c    (if (< r len) (nth html r) \u0000)]
    (base/go! tkz (if (and (word-terminator? c)
                           (word-is-script? html (.-entity-start tkz) r))
                    on-script
                    on-other))
    r))

(base/defstate script-data-double-escape-start [tkz pos]
  (escape-word tkz pos :script-data-double-escaped :script-data-escaped))

(base/defstate script-data-double-escaped [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \- (do (base/go! tkz :script-data-double-escaped-dash) (inc p))
            \< (do (base/go! tkz :script-data-double-escaped-less-than-sign) (inc p))
            \return (do (base/cr-lf! tkz html len p)
                        (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-script-html-comment-like-text p)
                         (base/emit-text! tkz :text len (base/eof-end tkz))
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))
            (recur (inc p))))
        (do (base/flush-run! tkz len) len)))))

(base/defstate script-data-double-escaped-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \-) (do (base/go! tkz :script-data-double-escaped-dash-dash) (inc pos))
      (= c \<) (do (base/go! tkz :script-data-double-escaped-less-than-sign) (inc pos))
      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-script-html-comment-like-text pos)
          (base/emit-text! tkz :text pos (base/eof-end tkz))
          (base/eof-end tkz))
      (= c \u0000) (do (base/replace-null! tkz pos)
                       (base/parse-error tkz :unexpected-null-character pos)
                       (base/go! tkz :script-data-double-escaped)
                       (inc pos))
      :else (do (base/go! tkz :script-data-double-escaped) pos))))

(base/defstate script-data-double-escaped-dash-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \-) (inc pos)
      (= c \<) (do (base/go! tkz :script-data-double-escaped-less-than-sign) (inc pos))
      (= c \>) (do (base/go! tkz :script-data) (inc pos))
      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-script-html-comment-like-text pos)
          (base/emit-text! tkz :text pos (base/eof-end tkz))
          (base/eof-end tkz))
      (= c \u0000) (do (base/replace-null! tkz pos)
                       (base/parse-error tkz :unexpected-null-character pos)
                       (base/go! tkz :script-data-double-escaped)
                       (inc pos))
      :else (do (base/go! tkz :script-data-double-escaped) pos))))

(base/defstate script-data-double-escaped-less-than-sign [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (= c \/)
      (do (base/go! tkz :script-data-double-escaped-end-tag-open) (inc pos))
      (do (base/go! tkz :script-data-double-escaped) pos))))

(base/defstate script-data-double-escaped-end-tag-open [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (base/alpha? c)
      (do (set! (.-entity-start tkz) pos)
          (base/go! tkz :script-data-double-escape-end)
          pos)
      (do (base/go! tkz :script-data-double-escaped) pos))))

(base/defstate script-data-double-escape-end [tkz pos]
  (escape-word tkz pos :script-data-escaped :script-data-double-escaped))
