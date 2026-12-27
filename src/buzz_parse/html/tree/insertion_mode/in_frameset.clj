(ns buzz-parse.html.tree.insertion-mode.in-frameset
  "The in frameset insertion mode (lexbor insertion_mode/in_frameset.c)."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- whitespace-only
  [s]
  (apply str (filter #(case % (\tab \newline \formfeed \return \space) true false) s)))

(defmode in-frameset [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :frameset (if (identical? (tree/open-elements-current tree)
                                (tree/open-elements-first tree))
                  true
                  (do (tree/open-elements-pop! tree)
                      (let [node (tree/open-elements-current tree)]
                        (when (and (not (tree/fragment? tree))
                                   (not (tree/html-node? node :frameset)))
                          (tree/set-mode! tree :after-frameset)))
                      true))
      true)
    (token-case token
      :comment (do (tree/insert-comment! tree (.-data token) nil) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
          true)
      :doctype true
      :html (tree/run-mode! :in-body tree token)
      :frameset (do (tree/insert-html-element! tree token) true)
      :frame (do (tree/insert-html-element! tree token)
                 (tree/open-elements-pop! tree)
                 (tree/acknowledge-self-closing tree token)
                 true)
      :noframes (tree/run-mode! :in-head tree token)
      :eof true
      :text (let [ws (whitespace-only (.-data token))]
              (when (pos? (count ws))
                (tree/insert-character! tree ws))
              true)
      true)))
