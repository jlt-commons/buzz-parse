(ns buzz-parse.html.tree.insertion-mode.in-head
  "The in head insertion mode (lexbor insertion_mode/in_head.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tokenizer :as tokenizer]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(declare template! template-closed! anything-else!)

(defn- script!
  "Inserts the script element and hands its contents to the tokenizer
  (lexbor in_head_script)."
  [tree token]
  (let [point (some-> (tree/insertion-point tree nil) tree/resolve-point)
        element (tree/create-element-for-token tree token :html)]
    (tree/open-elements-push! tree element)
    (tree/insert-at-point! point element)
    (tokenizer/set-state! (.-tkz tree) :script-before (.-tag token))
    (tree/save-mode! tree)
    (tree/set-mode! tree :text)
    true))

(defn- one-shot!
  "Inserts an element that has no content (base, basefont, bgsound, link,
  meta): inserted, popped straight away."
  [tree token]
  (tree/insert-html-element! tree token)
  (tree/open-elements-pop! tree)
  (tree/acknowledge-self-closing tree token)
  true)

(defmode in-head [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :head (do (tree/open-elements-pop! tree)
                (tree/set-mode! tree :after-head)
                true)
      (:body :html :br) (anything-else! tree)
      :template (template-closed! tree)
      true)
    (token-case token
      :comment (do (tree/insert-comment! tree (.-data token) nil) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
          true)
      :doctype true
      :html (tree/run-mode! :in-body tree token)
      (:base :basefont :bgsound :link :meta) (one-shot! tree token)
      :title (do (tree/generic-rcdata-parsing! tree token) true)
      :noscript (do (if (.-scripting? tree)
                      (tree/generic-rawtext-parsing! tree token)
                      (do (tree/insert-html-element! tree token)
                          (tree/set-mode! tree :in-head-noscript)))
                    true)
      (:noframes :style) (do (tree/generic-rawtext-parsing! tree token) true)
      :script (script! tree token)
      :template (template! tree token)
      :head true
      :text (if (tree/insert-leading-whitespace! tree token)
              true
              (anything-else! tree))
      (anything-else! tree))))

(defn- template!
  "Inserts a template element: a formatting marker, frameset-ok off, and the
  in-template mode pushed (lexbor in_head_template)."
  [tree token]
  (tree/insert-html-element! tree token)
  (tree/active-formatting-push-marker! tree)
  (set! (.-frameset-ok? tree) false)
  (tree/set-mode! tree :in-template)
  (tree/template-insertion-push! tree :in-template)
  true)

(defn- template-closed!
  "Closes a template element (lexbor in_head_template_closed)."
  [tree]
  (if (nil? (tree/open-elements-find-reverse tree :template :html))
    true
    (do (tree/generate-all-implied-end-tags! tree)
        (tree/open-elements-pop-until-tag! tree :template :html)
        (tree/active-formatting-up-to-last-marker! tree)
        (tree/template-insertion-pop! tree)
        (tree/reset-insertion-mode! tree)
        true)))

(defn- anything-else!
  "Pops the head element and reprocesses the token in after-head."
  [tree]
  (tree/open-elements-pop! tree)
  (tree/set-mode! tree :after-head)
  false)
