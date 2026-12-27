(ns buzz-parse.html.tree.insertion-mode.after-body
  "The after body insertion mode (lexbor insertion_mode/after_body.c)."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- whitespace-only-text?
  [token]
  (empty? (tree/text-skip-whitespace (.-data token))))

(defmode after-body [tree token]
  (token-case token
    :comment (do (tree/insert-comment! tree (.-data token)
                                       (tree/open-elements-first tree))
                 true)
    :processing-instruction
    (do (tree/insert-processing-instruction! tree (.-target token) (.-data token)
                                             (tree/open-elements-first tree))
        true)
    :doctype true
    :html (if (.-end-tag? token)
            (if (tree/fragment? tree)
              true
              (do (tree/set-mode! tree :after-after-body) true))
            (tree/run-mode! :in-body tree token))
    :eof true
    :text (if (and (token/text? token) (whitespace-only-text? token))
            (tree/run-mode! :in-body tree token)
            (do (tree/set-mode! tree :in-body) false))
    (do (tree/set-mode! tree :in-body) false)))
