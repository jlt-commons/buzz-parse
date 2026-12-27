(ns buzz-parse.html.tokenizer.rcdata
  "The RCDATA tokenizer states (lexbor html/tokenizer/state_rcdata.c): RAWTEXT
  with character references."
  (:require [buzz-parse.html.tokenizer.base :as base]
            [buzz-parse.html.tokenizer.rawtext :as rawtext]))

(base/defstate rcdata-before [tkz pos]
  (when-not (.-is-eof tkz)
    (base/token-begin! tkz pos))
  (base/set-text-kind! tkz :text)
  (base/go! tkz :rcdata)
  pos)

(base/defstate rcdata [tkz pos]
  (let [html (.-html tkz)
        len  (.-len tkz)
        end  (.-end tkz)]
    (loop [p pos]
      (if (< p end)
        (let [c (if (< p len) (nth html p) \u0000)]
          (case c
            \< (do (set! (.-stop (.-token tkz)) p)
                   (base/go! tkz :rcdata-less-than-sign)
                   (inc p))
            \& (do (set! (.-entity-start tkz) p)
                   (base/go! tkz :char-ref)
                   (base/set-return! tkz :rcdata)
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

(base/defstate rcdata-less-than-sign [tkz pos]
  (rawtext/less-than-sign tkz pos :rcdata :rcdata-end-tag-open))

(base/defstate rcdata-end-tag-open [tkz pos]
  (rawtext/end-tag tkz pos :rcdata))
