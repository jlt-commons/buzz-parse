(ns buzz-parse.html.tree.insertion-mode.after-head
  "The after head insertion mode (lexbor insertion_mode/after_head.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(declare anything-else!)

(defn- create-body!
  "Inserts the body element and records it on the document (lexbor
  after_head_create_body)."
  [tree token]
  (let [element (tree/insert-html-element! tree token)]
    (set! (.-body (.-document tree)) element)))

(defmode after-head [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :template (tree/run-mode! :in-head tree token)
      (:body :html :br) (anything-else! tree)
      true)
    (token-case token
      :comment (do (tree/insert-comment! tree (.-data token) nil) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
          true)
      :doctype true
      :html (tree/run-mode! :in-body tree token)
      :body (do (create-body! tree token)
                (set! (.-frameset-ok? tree) false)
                (tree/set-mode! tree :in-body)
                true)
      :frameset (do (tree/insert-html-element! tree token)
                    (tree/set-mode! tree :in-frameset)
                    true)
      (:base :basefont :bgsound :link :meta :noframes :script :style :template :title)
      (let [head-node (.-head (.-document tree))]
        (tree/open-elements-push! tree head-node)
        (tree/run-mode! :in-head tree token)
        (tree/open-elements-remove-node! tree head-node)
        true)
      :head true
      :text (if (tree/insert-leading-whitespace! tree token)
              true
              (anything-else! tree))
      (anything-else! tree))))

(defn- anything-else!
  "Synthesizes a body element and reprocesses the token in in-body."
  [tree]
  (create-body! tree (tree/fake-tag-token :body))
  (set! (.-frameset-ok? tree) true)
  (tree/set-mode! tree :in-body)
  false)
