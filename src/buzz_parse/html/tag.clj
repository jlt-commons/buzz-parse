(ns buzz-parse.html.tag
  "Tag categories and names, over the tables in buzz-parse.html.tags (lexbor's
  html/tag.c). A category is a bit mask: special, formatting and the scope
  kinds an element closes over."
  (:require [buzz-parse.html.tags :as res]))

(defn category
  "The category mask of tag (a lowercase keyword) in ns (:html, :svg, :math);
  0 for unknown tags and namespaces."
  [tag ns]
  (or (get (case ns
             :html res/html-categories
             :svg  res/svg-categories
             :math res/math-categories
             nil)
           tag)
      0))

(defn special? [cat] (pos? (bit-and cat res/special)))
(defn formatting? [cat] (pos? (bit-and cat res/formatting)))
(defn in-scope? [cat scope] (pos? (bit-and cat scope)))

(defn void? [tag] (contains? res/void tag))

(defn fixname-svg
  "The camelCase SVG name lexbor gives a lowercased svg tag, or nil."
  [tag]
  (get res/fixname-svg tag))

(def h1-h6 #{:h1 :h2 :h3 :h4 :h5 :h6})

(def implied-end-tags
  "Elements whose end tag a later tag implies (lexbor generate_implied_end_tags)."
  #{:dd :dt :li :optgroup :option :p :rb :rp :rt :rtc})

(def all-implied-end-tags
  "The same, with the table elements (lexbor
  generate_all_implied_end_tags_thoroughly)."
  (conj implied-end-tags :caption :colgroup :tbody :td :tfoot :th :thead :tr))

(def check-scope-tags
  "Elements on the stack that make an element scope check succeed (lexbor
  lxb_html_tree_check_scope_element)."
  (conj all-implied-end-tags :body :html))
