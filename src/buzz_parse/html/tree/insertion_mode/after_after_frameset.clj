(ns buzz-parse.html.tree.insertion-mode.after-after-frameset
  "The after after frameset insertion mode (lexbor
  insertion_mode/after_after_frameset.c)."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.insertion-mode.in-body :as in-body]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(defmode after-after-frameset [tree token]
  (token-case token
    :comment (do (tree/insert-comment! tree (.-data token) (.-document tree)) true)
    :processing-instruction
    (do (tree/insert-processing-instruction! tree (.-target token) (.-data token)
                                             (.-document tree))
        true)
    (:doctype :html) (tree/run-mode! :in-body tree token)
    :eof true
    :noframes (tree/run-mode! :in-head tree token)
    :text (let [s (.-data token)
                ws (apply str (filter #(case % (\tab \newline \formfeed \return \space) true false) s))]
            (when-not (= (count ws) (count s))
              (tree/parse-error tree :non-whitespace-in-after-after-frameset token))
            (when (pos? (count ws))
              (in-body/in-body-text-append! tree ws))
            true)
    true))
