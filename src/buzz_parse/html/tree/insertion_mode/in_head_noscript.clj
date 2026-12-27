(ns buzz-parse.html.tree.insertion-mode.in-head-noscript
  "The in head noscript insertion mode (lexbor
  insertion_mode/in_head_noscript.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(declare anything-else!)

(defmode in-head-noscript [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :br (anything-else! tree)
      :noscript (do (tree/open-elements-pop! tree)
                    (tree/set-mode! tree :in-head)
                    true)
      true)
    (token-case token
      :doctype true
      :html (tree/run-mode! :in-body tree token)
      (:comment :processing-instruction :basefont :bgsound :link :meta :noframes :style)
      (tree/run-mode! :in-head tree token)
      (:head :noscript) true
      :text (if (tree/insert-leading-whitespace! tree token)
              true
              (anything-else! tree))
      (anything-else! tree))))

(defn- anything-else!
  "Pops the noscript element and reprocesses the token in in-head."
  [tree]
  (tree/open-elements-pop! tree)
  (tree/set-mode! tree :in-head)
  false)
