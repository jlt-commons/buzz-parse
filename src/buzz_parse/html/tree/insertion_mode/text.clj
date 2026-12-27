(ns buzz-parse.html.tree.insertion-mode.text
  "The text insertion mode (lexbor insertion_mode/text.c): the contents of
  script, style, title, textarea and friends, whose end tag the tokenizer
  emits itself."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defmode text [tree token]
  (token-case token
    :text (do (tree/insert-character! tree (.-data token)) true)
    :eof (do (tree/open-elements-pop! tree)
             (tree/restore-mode! tree)
             false)
    (do (tree/open-elements-pop! tree)
        (tree/restore-mode! tree)
        true)))
