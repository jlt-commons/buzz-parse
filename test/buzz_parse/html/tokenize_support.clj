(ns buzz-parse.html.tokenize-support
  "Test helper: tokenizes a string and answers its tokens as data.
  Each token is [kind tag? attrs? data?], with :start or :end in place of tag
  for tags, attrs as [[name value] ...] and data for text-like tokens."
  (:require [buzz-parse.html.token :as token]
            [buzz-parse.html.tokenizer.base :as base]
            [buzz-parse.html.tokenizer :as tok]))

(defn describe-token
  [t]
  (into [] (remove nil?)
        (concat [(.-kind t)]
                (when (token/tag-token? t)
                  [(if (.-end-tag? t) :end :start) (.-tag t)])
                (when (.-self-closing? t) [:self-closing])
                (when (.-attrs t) (mapv (fn [a] [(.-name a) (.-value a)]) (.-attrs t)))
                (when (.-data t) [(.-data t)])
                (when (pos? (.-nulls t)) [:nulls (.-nulls t)])
                (when (.-force-quirks? t) [:force-quirks])
                (when (.-target t) [:target (.-target t)]))))

(defn tokens
  "The tokens of html, in order, starting from state (default :data-before).
  Options: :collect-errors to include a final [:errors ...] entry."
  ([html] (tokens html :data-before))
  ([html state] (tokens html state nil))
  ([html state opts]
   (let [out  (atom [])
         cb   (fn [_ t] (swap! out conj (describe-token t)) t)
         tkz  (base/tokenizer html cb (constantly nil) (:collect-errors opts))]
     (set! (.-token tkz) (token/token))
     (base/go! tkz state)
     (tok/tokenize! tkz)
     (cond-> @out
       (:collect-errors opts) (conj [:errors (.-errors tkz)])))))
