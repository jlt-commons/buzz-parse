(ns buzz-parse.html.tree.insertion-mode.in-table
  "The in table insertion mode (lexbor insertion_mode/in_table.c)."
  (:require [buzz-parse.dom :as dom]
            [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.insertion-mode.in-body :as in-body]
            [buzz-parse.html.tree.insertion-mode.in-table-text :as in-table-text]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- clear-stack-back-to-table-context!
  "Pops elements until the current node is a table, template or html element."
  [tree]
  (loop []
    (let [node (tree/open-elements-current tree)]
      (when (or (not (identical? :html (.-ns node)))
                (not (contains? #{:table :template :html} (.-tag node))))
        (tree/open-elements-pop! tree)
        (recur)))))

(defn- anything-else!
  "Processes the token in in-body with foster parenting on (lexbor
  in_table_anything_else)."
  [tree token]
  (set! (.-foster-parenting? tree) true)
  (let [result (tree/run-mode! :in-body tree token)]
    (set! (.-foster-parenting? tree) false)
    result))

(defn- has-hidden-type?
  [token]
  (some (fn [a]
          (and (identical? :type (.-name a))
               (= "hidden" (some-> (.-value a) clojure.string/lower-case))))
        (.-attrs token)))

(defmode in-table [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :table (if-some [node (tree/element-in-scope tree :table :html 64)]
               (do (tree/open-elements-pop-until-node! tree node)
                   (tree/reset-insertion-mode! tree)
                   true)
               true)
      (:body :caption :col :colgroup :html :tbody :td :tfoot :th :thead :tr) true
      :template (tree/run-mode! :in-head tree token)
      (anything-else! tree token))
    (token-case token
      :text (let [node (tree/open-elements-current tree)]
              (if (and (identical? :html (.-ns node))
                       (contains? #{:table :tbody :template :tfoot :thead :tr} (.-tag node)))
                (in-table-text/text-open! tree)
                (anything-else! tree token)))
      :comment (do (tree/insert-comment! tree (.-data token) nil) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
          true)
      :doctype true
      :caption (do (clear-stack-back-to-table-context! tree)
                   (tree/active-formatting-push-marker! tree)
                   (tree/insert-html-element! tree token)
                   (tree/set-mode! tree :in-caption)
                   true)
      :colgroup (do (clear-stack-back-to-table-context! tree)
                    (tree/insert-html-element! tree token)
                    (tree/set-mode! tree :in-column-group)
                    true)
      :col (do (clear-stack-back-to-table-context! tree)
               (tree/insert-html-element! tree (tree/fake-tag-token :colgroup))
               (tree/set-mode! tree :in-column-group)
               false)
      (:tbody :tfoot :thead) (do (clear-stack-back-to-table-context! tree)
                                 (tree/insert-html-element! tree token)
                                 (tree/set-mode! tree :in-table-body)
                                 true)
      (:td :th :tr) (do (clear-stack-back-to-table-context! tree)
                        (tree/insert-html-element! tree (tree/fake-tag-token :tbody))
                        (tree/set-mode! tree :in-table-body)
                        false)
      :table (if-some [node (tree/element-in-scope tree :table :html 64)]
               (do (tree/open-elements-pop-until-node! tree node)
                   (tree/reset-insertion-mode! tree)
                   false)
               true)
      (:style :script :template) (tree/run-mode! :in-head tree token)
      :input (if (has-hidden-type? token)
               (do (tree/insert-html-element! tree token)
                   (tree/open-elements-pop-until-node!
                     tree (tree/open-elements-current tree))
                   (tree/acknowledge-self-closing tree token)
                   true)
               (anything-else! tree token))
      :form (let [in-template? (tree/parsing-template-contents? tree)]
              (if (and (some? (.-form tree)) (not in-template?))
                true
                (let [element (tree/insert-html-element! tree token)]
                  (when-not in-template?
                    (set! (.-form tree) element))
                  (tree/open-elements-pop-until-node! tree element)
                  true)))
      :eof (tree/run-mode! :in-body tree token)
      (anything-else! tree token))))
