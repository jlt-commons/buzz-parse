(ns buzz-parse.html.tree.insertion-mode.in-row
  "The in row insertion mode (lexbor insertion_mode/in_row.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- clear-stack!
  "Pops until the current node is tr, template or html."
  [tree]
  (loop []
    (let [node (tree/open-elements-current tree)]
      (when (or (not (identical? :html (.-ns node)))
                (not (contains? #{:tr :template :html} (.-tag node))))
        (tree/open-elements-pop! tree)
        (recur)))))

(defn- close-row!
  [tree reprocess?]
  (clear-stack! tree)
  (tree/open-elements-pop! tree)
  (tree/set-mode! tree :in-table-body)
  reprocess?)

(defmode in-row [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :tr (if (tree/element-in-scope tree :tr :html 64)
            (close-row! tree true)
            true)
      :table (if (tree/element-in-scope tree :tr :html 64)
               (close-row! tree false)
               true)
      (:tbody :tfoot :thead)
      (if (and (tree/element-in-scope tree (.-tag token) :html 64)
               (tree/element-in-scope tree :tr :html 64))
        (close-row! tree false)
        true)
      (:body :caption :col :colgroup :html :td :th) true
      (tree/run-mode! :in-table tree token))
    (token-case token
      (:th :td) (do (clear-stack! tree)
                    (tree/insert-html-element! tree token)
                    (tree/set-mode! tree :in-cell)
                    (tree/active-formatting-push-marker! tree)
                    true)
      (:caption :col :colgroup :tbody :tfoot :thead :tr)
      (if (tree/element-in-scope tree :tr :html 64)
        (close-row! tree false)
        true)
      (tree/run-mode! :in-table tree token))))
