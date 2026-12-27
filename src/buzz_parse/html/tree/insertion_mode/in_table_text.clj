(ns buzz-parse.html.tree.insertion-mode.in-table-text
  "The in table text insertion mode (lexbor insertion_mode/in_table_text.c):
  character tokens seen directly in a table are held until a token that is
  not text decides whether they were whitespace or have to be foster-parented."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.insertion-mode.in-body :as in-body]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defn text-open!
  "Starts collecting pending table text (lexbor in_table_text_open)."
  [tree]
  (set! (.-pending-table tree) [])
  (set! (.-pending-non-ws? tree) false)
  (tree/save-mode! tree)
  (tree/set-mode! tree :in-table-text)
  false)

(defmode in-table-text [tree token]
  (if (token/text? token)
    (let [s (if (pos? (.-nulls token))
              (tree/text-drop-nulls (.-data token))
              (.-data token))]
      (when (pos? (count s))
        (set! (.-pending-table tree) (conj (.-pending-table tree) s))
        (when-not (tree/text-whitespace-only? s)
          (set! (.-pending-non-ws? tree) true)))
      true)
    (let [texts (.-pending-table tree)]
      (if (.-pending-non-ws? tree)
        (do (set! (.-foster-parenting? tree) true)
            (doseq [s texts]
              (in-body/in-body-text-append! tree s))
            (set! (.-foster-parenting? tree) false))
        (doseq [s texts]
          (tree/insert-character! tree s)))
      (set! (.-pending-table tree) [])
      (set! (.-pending-non-ws? tree) false)
      (tree/restore-mode! tree)
      false)))
