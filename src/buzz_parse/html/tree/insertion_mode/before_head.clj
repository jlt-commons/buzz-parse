(ns buzz-parse.html.tree.insertion-mode.before-head
  "The before head insertion mode (lexbor insertion_mode/before_head.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(declare anything-else!)

(defn- insert-head!
  [tree token]
  (let [element (tree/insert-html-element! tree token)]
    (set! (.-head (.-document tree)) element)))

(defmode before-head [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      (:head :body :html :br) (anything-else! tree)
      true)
    (token-case token
      :comment (do (tree/insert-comment! tree (.-data token) nil) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
          true)
      :doctype true
      :html (tree/run-mode! :in-body tree token)
      :head (do (insert-head! tree token)
                (tree/set-mode! tree :in-head)
                true)
      :text (let [s (tree/text-skip-whitespace (.-data token))]
              (set! (.-data token) s)
              (if (empty? s)
                true
                (anything-else! tree)))
      (anything-else! tree))))

(defn- anything-else!
  "Synthesizes a head element and reprocesses the token in in-head."
  [tree]
  (insert-head! tree (tree/fake-tag-token :head))
  (tree/set-mode! tree :in-head)
  false)
