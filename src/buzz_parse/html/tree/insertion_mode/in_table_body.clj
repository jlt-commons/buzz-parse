(ns buzz-parse.html.tree.insertion-mode.in-table-body
  "The in table body insertion mode (lexbor insertion_mode/in_table_body.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- clear-stack!
  "Pops until the current node is tbody, tfoot, thead, template or html."
  [tree]
  (loop []
    (let [node (tree/open-elements-current tree)]
      (when (or (not (identical? :html (.-ns node)))
                (not (contains? #{:tbody :tfoot :thead :template :html} (.-tag node))))
        (tree/open-elements-pop! tree)
        (recur)))))

(defn- close-section!
  "Pops the current table section and returns to in-table; answers
  reprocess?."
  [tree reprocess?]
  (clear-stack! tree)
  (tree/open-elements-pop! tree)
  (tree/set-mode! tree :in-table)
  reprocess?)

(defmode in-table-body [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      (:tbody :tfoot :thead)
      (if (tree/element-in-scope tree (.-tag token) :html 64)
        (close-section! tree true)
        true)
      :table (if (tree/table-section-in-scope tree)
               (close-section! tree false)
               true)
      (:body :caption :col :colgroup :html :td :th :tr) true
      (tree/run-mode! :in-table tree token))
    (token-case token
      :tr (do (clear-stack! tree)
              (tree/insert-html-element! tree token)
              (tree/set-mode! tree :in-row)
              true)
      (:th :td) (do (clear-stack! tree)
                    (tree/insert-html-element! tree (tree/fake-tag-token :tr))
                    (tree/set-mode! tree :in-row)
                    false)
      (:caption :col :colgroup :tbody :tfoot :thead)
      (if (tree/table-section-in-scope tree)
        (close-section! tree false)
        true)
      (tree/run-mode! :in-table tree token))))
