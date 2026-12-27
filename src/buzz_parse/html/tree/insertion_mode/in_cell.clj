(ns buzz-parse.html.tree.insertion-mode.in-cell
  "The in cell insertion mode (lexbor insertion_mode/in_cell.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- close-cell!
  "Closes the open td or th and returns to in-row (lexbor close_cell)."
  [tree token]
  (tree/generate-implied-end-tags! tree)
  (let [current (tree/open-elements-current tree)]
    (when-not (or (tree/html-node? current :td) (tree/html-node? current :th))
      (tree/parse-error tree :unexpected-element-in-body token)))
  (tree/open-elements-pop-until-td-th! tree)
  (tree/active-formatting-up-to-last-marker! tree)
  (tree/set-mode! tree :in-row)
  false)

(defmode in-cell [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      (:td :th) (if (tree/element-in-scope tree (.-tag token) :html 64)
                  (do (tree/generate-implied-end-tags! tree)
                      (when-not (tree/html-node? (tree/open-elements-current tree) (.-tag token))
                        (tree/parse-error tree :unexpected-element-in-body token))
                      (tree/open-elements-pop-until-tag! tree (.-tag token) :html)
                      (tree/active-formatting-up-to-last-marker! tree)
                      (tree/set-mode! tree :in-row)
                      true)
                  true)
      (:body :caption :col :colgroup :html) true
      (:table :tbody :tfoot :thead :tr)
      (if (tree/element-in-scope tree (.-tag token) :html 64)
        (close-cell! tree token)
        true)
      (tree/run-mode! :in-body tree token))
    (token-case token
      (:caption :col :colgroup :tbody :td :tfoot :th :thead :tr)
      (if (tree/cell-in-scope tree)
        (close-cell! tree token)
        true)
      (tree/run-mode! :in-body tree token))))
