(ns buzz-parse.html.tree.insertion-mode.after-after-body
  "The after after body insertion mode (lexbor
  insertion_mode/after_after_body.c)."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defmode after-after-body [tree token]
  (token-case token
    :comment (do (tree/insert-comment! tree (.-data token) (.-document tree)) true)
    :processing-instruction
    (do (tree/insert-processing-instruction! tree (.-target token) (.-data token)
                                             (.-document tree))
        true)
    (:doctype :html) (tree/run-mode! :in-body tree token)
    :eof true
    :text (if (and (token/text? token)
                   (empty? (tree/text-skip-whitespace (.-data token))))
            (tree/run-mode! :in-body tree token)
            (do (tree/set-mode! tree :in-body) false))
    (do (tree/set-mode! tree :in-body) false)))
