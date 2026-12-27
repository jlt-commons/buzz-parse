(ns buzz-parse.html.tokenizer.comment
  "The comment tokenizer states (lexbor html/tokenizer/state_comment.c). The
  text of a comment is temp plus the input run [begin, stop); characters
  that may or may not belong to it (the dashes that may close the comment) are
  pending past stop until a state decides."
  (:refer-clojure :exclude [comment])
  (:require [buzz-parse.html.tokenizer.base :as base]))

(defn- start-turn
  "What the comment start state does: a dash moves to the start dash state, a
  `>` closes an empty comment."
  [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \-)
      (do (set! (.-stop (.-token tkz)) pos)
          (base/go! tkz :comment-start-dash)
          (inc pos))

      (= c \>)
      (do (base/go! tkz :data-before)
          (base/parse-error tkz :abrupt-closing-of-empty-comment pos)
          (base/emit-text-now! tkz :comment pos (inc pos))
          (inc pos))

      :else (do (base/go! tkz :comment) pos))))

(base/defstate comment-before-start [tkz pos]
  (base/token-begin! tkz pos)
  (set! (.-stop (.-token tkz)) pos)
  (base/set-text-kind! tkz :comment)
  (start-turn tkz pos))

(base/defstate comment-start [tkz pos]
  (start-turn tkz pos))

(base/defstate comment-start-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)
        stop (.-stop (.-token tkz))]
    (cond
      (= c \-)
      (do (base/go! tkz :comment-end) (inc pos))

      (= c \>)
      (do (base/go! tkz :data-before)
          (base/parse-error tkz :abrupt-closing-of-empty-comment pos)
          (base/emit-text-now! tkz :comment stop (inc pos))
          (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-comment pos)
          (base/emit-text-now! tkz :comment stop (base/eof-end tkz))
          (base/eof-end tkz))

      :else
      (do (base/splice! tkz stop "-" pos)
          (set! (.-stop (.-token tkz)) pos)
          (base/go! tkz :comment)
          pos))))

(base/defstate comment [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \< (do (base/flush-run! tkz (inc p))
                   (base/go! tkz :comment-less-than-sign)
                   (inc p))
            \- (do (set! (.-stop (.-token tkz)) p)
                   (base/go! tkz :comment-end-dash)
                   (inc p))
            \return (do (base/cr-lf! tkz html len p)
                        (recur (.-begin tkz)))
            \u0000 (if (.-is-eof tkz)
                     (do (base/parse-error tkz :eof-in-comment p)
                         (base/emit-text-now! tkz :comment p (base/eof-end tkz))
                         (base/eof-end tkz))
                     (do (base/replace-null! tkz p)
                         (base/parse-error tkz :unexpected-null-character p)
                         (recur (inc p))))
            (recur (inc p))))
        len))))

(base/defstate comment-less-than-sign [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \!)
      (do (base/splice! tkz pos "!" (inc pos))
          (base/go! tkz :comment-less-than-sign-bang)
          (inc pos))

      (= c \<)
      (do (base/splice! tkz pos "<" (inc pos))
          (inc pos))

      :else (do (base/go! tkz :comment) pos))))

(base/defstate comment-less-than-sign-bang [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (= c \-)
      (do (set! (.-stop (.-token tkz)) pos)
          (base/go! tkz :comment-less-than-sign-bang-dash)
          (inc pos))
      (do (base/go! tkz :comment) pos))))

(base/defstate comment-less-than-sign-bang-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (if (= c \-)
      (do (base/go! tkz :comment-less-than-sign-bang-dash-dash) (inc pos))
      (do (base/go! tkz :comment-end-dash) pos))))

(base/defstate comment-less-than-sign-bang-dash-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)]
    (cond
      (= c \>)
      (do (base/go! tkz :comment-end) pos)

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/go! tkz :comment-end) pos)

      :else
      (do (base/parse-error tkz :nested-comment pos)
          (base/go! tkz :comment-end)
          pos))))

(base/defstate comment-end-dash [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)
        stop (.-stop (.-token tkz))]
    (cond
      (= c \-)
      (do (base/go! tkz :comment-end) (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-comment pos)
          (base/emit-text-now! tkz :comment stop (base/eof-end tkz))
          (base/eof-end tkz))

      :else
      (do (base/splice! tkz stop "-" pos)
          (set! (.-stop (.-token tkz)) pos)
          (base/go! tkz :comment)
          pos))))

(base/defstate comment-end [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)
        stop (.-stop (.-token tkz))]
    (cond
      (= c \>)
      (do (base/go! tkz :data-before)
          (base/emit-text-now! tkz :comment stop (inc pos))
          (inc pos))

      (= c \!)
      (do (base/go! tkz :comment-end-bang) (inc pos))

      (= c \-)
      ;; a dash is appended to the comment, the last two stay pending
      (do (set! (.-stop (.-token tkz)) (inc stop))
          (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-comment pos)
          (base/emit-text-now! tkz :comment stop (base/eof-end tkz))
          (base/eof-end tkz))

      :else
      (do (base/splice! tkz stop "--" pos)
          (set! (.-stop (.-token tkz)) pos)
          (base/go! tkz :comment)
          pos))))

(base/defstate comment-end-bang [tkz pos]
  (let [c (if (< pos (.-len tkz)) (nth (.-html tkz) pos) \u0000)
        stop (.-stop (.-token tkz))]
    (cond
      (= c \-)
      (do (base/splice! tkz stop "--!" pos)
          (set! (.-stop (.-token tkz)) pos)
          (base/go! tkz :comment-end-dash)
          (inc pos))

      (= c \>)
      (do (base/go! tkz :data-before)
          (base/parse-error tkz :incorrectly-closed-comment pos)
          (base/emit-text-now! tkz :comment stop (inc pos))
          (inc pos))

      (and (= c \u0000) (.-is-eof tkz))
      (do (base/parse-error tkz :eof-in-comment pos)
          (base/emit-text-now! tkz :comment stop (base/eof-end tkz))
          (base/eof-end tkz))

      :else
      (do (base/splice! tkz stop "--!" pos)
          (set! (.-stop (.-token tkz)) pos)
          (base/go! tkz :comment)
          pos))))
