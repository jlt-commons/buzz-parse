(ns buzz-parse.html.tree.insertion-mode.after-frameset
  "The after frameset insertion mode (lexbor
  insertion_mode/after_frameset.c)."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- whitespace-only
  [s]
  (apply str (filter #(case % (\tab \newline \formfeed \return \space) true false) s)))

(defmode after-frameset [tree token]
  (token-case token
    :comment (do (tree/insert-comment! tree (.-data token) nil) true)
    :processing-instruction
    (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
        true)
    :doctype true
    :html (if (and (token/tag-token? token) (.-end-tag? token))
            (do (tree/set-mode! tree :after-after-frameset) true)
            (tree/run-mode! :in-body tree token))
    :noframes (tree/run-mode! :in-head tree token)
    :eof true
    :text (let [ws (whitespace-only (.-data token))]
            (when (pos? (count ws))
              (tree/insert-character! tree ws))
            true)
    true))
