(ns buzz-parse.html.tree.insertion-mode.in-template
  "The in template insertion mode (lexbor insertion_mode/in_template.c)."
  (:require [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn- switch-template-mode!
  "Replaces the current template insertion mode with mode and switches to it
  (lexbor in_template_ct & co)."
  [tree mode]
  (tree/template-insertion-pop! tree)
  (tree/template-insertion-push! tree mode)
  (tree/set-mode! tree mode)
  false)

(defn- eof!
  [tree]
  (if (nil? (tree/open-elements-find-reverse tree :template :html))
    true
    (do (tree/open-elements-pop-until-tag! tree :template :html)
        (tree/active-formatting-up-to-last-marker! tree)
        (tree/template-insertion-pop! tree)
        (tree/reset-insertion-mode! tree)
        false)))

(defmode in-template [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :template (tree/run-mode! :in-head tree token)
      true)
    (token-case token
      (:text :comment :processing-instruction :doctype)
      (tree/run-mode! :in-body tree token)
      (:base :basefont :bgsound :link :meta :noframes :script :style :template :title)
      (tree/run-mode! :in-head tree token)
      (:caption :colgroup :tbody :tfoot :thead)
      (switch-template-mode! tree :in-table)
      :col (switch-template-mode! tree :in-column-group)
      :tr (switch-template-mode! tree :in-table-body)
      (:td :th) (switch-template-mode! tree :in-row)
      :eof (eof! tree)
      (switch-template-mode! tree :in-body))))
