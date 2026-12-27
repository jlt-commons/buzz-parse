(ns buzz-parse.html.tree.insertion-mode.before-html
  "The before html insertion mode (lexbor insertion_mode/before_html.c)."
  (:require [buzz-parse.dom :as dom]
            [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(declare anything-else!)

(defn- insert-html-element!
  "Creates the html element and makes it the document's root: pushed on the
  stack of open elements and inserted into the document."
  [tree token]
  (let [element (tree/create-element-for-token tree token :html)]
    (tree/open-elements-push! tree element)
    (dom/insert-child! (.-document tree) element)
    (tree/set-mode! tree :before-head)
    element))

(defmode before-html [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      (:head :body :html :br) (anything-else! tree)
      true)
    (token-case token
      :doctype true
      :comment (do (tree/insert-comment! tree (.-data token) (.-document tree)) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token)
                                               (.-document tree))
          true)
      :html (do (insert-html-element! tree token) true)
      :text (let [s (tree/text-skip-whitespace (.-data token))]
              (set! (.-data token) s)
              (if (empty? s)
                true
                (anything-else! tree)))
      (anything-else! tree))))

(defn- anything-else!
  "Synthesizes an html element and reprocesses the token in before-head."
  [tree]
  (insert-html-element! tree (tree/fake-tag-token :html))
  false)
