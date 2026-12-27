(ns buzz-parse.html.tokenizer.rawtext
  "The RAWTEXT tokenizer states (lexbor html/tokenizer/state_rawtext.c) and the
  helpers the RCDATA states share with them. In RAWTEXT and RCDATA the only
  markup is an end tag naming the element the tokenizer was switched for
  (tmp-tag): the text up to `</name` is a text token, and a tentative end tag
  that does not name it is text after all (it is simply left in the run)."
  (:require [buzz-parse.html.token :as token]
            [buzz-parse.html.tag :as tag]
            [buzz-parse.html.tokenizer.base :as base]))

(defn set-end-tag!
  "Starts an end tag token for tag: the states that follow parse its
  attributes and emit it on `>`."
  [tkz tag]
  (let [t (.-token tkz)]
    (set! (.-kind t) :tag)
    (set! (.-tag t) tag)
    (set! (.-cat t) (tag/category tag :html))
    (set! (.-end-tag? t) true))
  nil)

(defn- ascii-equal?
  "Whether the input [from, to) equals tag (a lowercase keyword)."
  [html from to tag]
  (let [name (when tag (name tag))]
    (and (some? name)
         (= (- to from) (count name))
         (loop [i 0]
           (if (< i (- to from))
             (let [c (int (nth html (+ from i)))
                   d (int (nth name i))
                   c (if (<= 65 c 90) (+ c 32) c)]
               (if (= c d)
                 (recur (inc i))
                 false))
             true)))))

(defn less-than-sign
  "lexbor rawtext_less_than_sign and rcdata_less_than_sign: a `</` opens a
  tentative end tag, anything else is text."
  [tkz pos return end-open]
  (if (and (< pos (.-len tkz)) (= \/ (nth (.-html tkz) pos)))
    (do (base/go! tkz end-open) (inc pos))
    (do (base/go! tkz return) pos)))

(defn end-tag
  "lexbor rawtext_end_tag_open and rawtext_end_tag_name joined: pos is the
  first character after `</`. If the name up to the next whitespace, `/` or
  `>` is tmp-tag, the pending text is emitted and the end tag token begins;
  otherwise everything read so far is text again and the rawtext state
  continues at the terminator."
  [tkz pos return-state]
  (let [html (.-html tkz)
        len  (.-len tkz)
        tag  (.-tmp-tag tkz)
        stop (.-stop (.-token tkz))]
    (if-not (and (< pos len) (base/alpha? (nth html pos)))
      (do (base/go! tkz return-state) pos)
      (let [r (loop [i pos]
                (if (and (< i len) (base/alpha? (nth html i)))
                  (recur (inc i))
                  i))
            c (if (< r len) (nth html r) \u0000)]
        (if (and (ascii-equal? html pos r tag)
                 (case c (\tab \newline \formfeed \return \space \/ \>) true false))
          (do
            ;; the text before `</name` is a text token
            (base/emit-text! tkz :text stop stop)
            (set-end-tag! tkz tag)
            (case c
              \>
              (do
                (base/go! tkz :data-before)
                (base/token-done! tkz (inc r))
                (inc r))
              \/
              (do
                (base/go! tkz :self-closing-start-tag)
                (inc r))
              (do
                (base/go! tkz :before-attribute-name)
                (inc r))))
          (do (base/go! tkz return-state) r))))))

(base/defstate rawtext-before [tkz pos]
  (when-not (.-is-eof tkz)
    (base/token-begin! tkz pos))
  (base/set-text-kind! tkz :text)
  (base/go! tkz :rawtext)
  pos)

(base/defstate rawtext [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \< (do (set! (.-stop (.-token tkz)) p)
                   (base/go! tkz :rawtext-less-than-sign)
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

(base/defstate rawtext-less-than-sign [tkz pos]
  (less-than-sign tkz pos :rawtext :rawtext-end-tag-open))

(base/defstate rawtext-end-tag-open [tkz pos]
  (end-tag tkz pos :rawtext))
