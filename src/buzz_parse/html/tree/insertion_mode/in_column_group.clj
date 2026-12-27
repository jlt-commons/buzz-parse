(ns buzz-parse.html.tree.insertion-mode.in-column-group
  "The in column group insertion mode (lexbor
  insertion_mode/in_column_group.c)."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- text-whitespace!
  "Inserts only the whitespace characters of the token's text (lexbor
  in_column_group_text_ws)."
  [tree token]
  (let [s (.-data token)
        ws (apply str (filter #(case % (\tab \newline \formfeed \return \space) true false) s))]
    (when (pos? (count ws))
      (tree/insert-character! tree ws))
    true))

(defn- anything-else!
  "Pops a colgroup element if that is the current node and reprocesses the
  token in in-table."
  [tree]
  (if (tree/html-node? (tree/open-elements-current tree) :colgroup)
    (do (tree/open-elements-pop! tree)
        (tree/set-mode! tree :in-table)
        false)
    true))

(defmode in-column-group [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :colgroup (if (tree/html-node? (tree/open-elements-current tree) :colgroup)
                  (do (tree/open-elements-pop! tree)
                      (tree/set-mode! tree :in-table)
                      true)
                  true)
      :col true
      :template (tree/run-mode! :in-head tree token)
      (anything-else! tree))
    (token-case token
      :text (if (tree/html-node? (tree/open-elements-current tree) :colgroup)
              (if (tree/insert-leading-whitespace! tree token)
                true
                (anything-else! tree))
              (text-whitespace! tree token))
      :comment (do (tree/insert-comment! tree (.-data token) nil) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
          true)
      :html (tree/run-mode! :in-body tree token)
      :col (do (tree/insert-html-element! tree token)
               (tree/open-elements-pop! tree)
               (tree/acknowledge-self-closing tree token)
               true)
      :template (tree/run-mode! :in-head tree token)
      :eof (tree/run-mode! :in-body tree token)
      (anything-else! tree))))
