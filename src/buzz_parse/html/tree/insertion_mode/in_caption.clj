(ns buzz-parse.html.tree.insertion-mode.in-caption
  "The in caption insertion mode (lexbor insertion_mode/in_caption.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- close-caption!
  "Closes the open caption: implied end tags, pop, clear formatting to the
  marker, back to in-table. Answers reprocess? (true for the end tag, false
  when another table-section tag ended the caption)."
  [tree token reprocess?]
  (if (nil? (tree/element-in-scope tree :caption :html 64))
    true
    (do (tree/generate-implied-end-tags! tree)
        (when-not (tree/html-node? (tree/open-elements-current tree) :caption)
          (tree/parse-error tree :unexpected-element-in-body token))
        (tree/open-elements-pop-until-tag! tree :caption :html)
        (tree/active-formatting-up-to-last-marker! tree)
        (tree/set-mode! tree :in-table)
        reprocess?)))

(defmode in-caption [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :caption (close-caption! tree token true)
      :table (close-caption! tree token false)
      (:body :col :colgroup :html :tbody :td :tfoot :th :thead :tr) true
      (tree/run-mode! :in-body tree token))
    (token-case token
      (:caption :col :colgroup :tbody :td :tfoot :th :thead :tr)
      (close-caption! tree token false)
      (tree/run-mode! :in-body tree token))))
