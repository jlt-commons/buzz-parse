(ns buzz-parse.html.tree.insertion-mode.foreign-content
  "The rules for parsing tokens in foreign content (lexbor
  insertion_mode/foreign_content.c): SVG and MathML elements."
  (:require [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

(declare anything-else-closed!)

(defn- script-closed!
  "An end tag for script inside SVG: pop it if that is what is open."
  [tree token]
  (let [node (tree/open-elements-current tree)]
    (if (and (tree/html-node? node :script) (identical? :svg (.-ns node)))
      (do (tree/open-elements-pop! tree) true)
      (anything-else-closed! tree token))))

(defn- anything-else-closed!
  "An end tag in foreign content: pop to the foreign element of that name,
  unless an HTML element is reached first (lexbor
  foreign_content_anything_else_closed)."
  [tree token]
  (let [tag (.-tag token)]
    (if (zero? (tree/open-elements-count tree))
      ((.-mode tree) tree token)
      (let [n (tree/open-elements-count tree)]
        (when-not (= tag (.-tag (tree/open-elements-get tree (dec n))))
          (tree/parse-error tree :unexpected-element-in-body token))
        (loop [i (dec n)]
          (cond
            (zero? i) true

            (= tag (.-tag (tree/open-elements-get tree i)))
            (do (tree/open-elements-pop-until-node! tree (tree/open-elements-get tree i))
                true)

            :else
            (let [j (dec i)]
              (if (identical? :html (.-ns (tree/open-elements-get tree j)))
                ((.-mode tree) tree token)
                (recur j)))))))))

(defn- anything-else!
  "Any other start tag in foreign content: an element in the current foreign
  namespace, with its attributes adjusted."
  [tree token]
  (let [node (tree/adjusted-current-node tree)
        ns   (.-ns node)]
    (set! (.-before-append-attr tree)
          (case ns
            :math tree/adjust-attributes-mathml!
            :svg  tree/adjust-attributes-svg!
            nil))
    (tree/insert-foreign-element! tree token ns false)
    (set! (.-before-append-attr tree) nil)
    (if-not (.-self-closing? token)
      true
      (let [node (tree/open-elements-current tree)]
        (if (and (= :script (.-tag token)) (identical? :svg (.-ns node)))
          (script-closed! tree token)
          (do (tree/open-elements-pop! tree) true))))))

(defn- text!
  [tree token]
  (let [s (if (pos? (.-nulls token))
            (tree/text-replace-nulls (.-data token))
            (.-data token))]
    (when (pos? (count s))
      (when (.-frameset-ok? tree)
        (when-some [raw (.-data token)]
          (let [n (count raw)]
            (loop [i 0]
              (when (< i n)
                (let [c (nth raw i)]
                  (if (and (not= c \u0000)
                           (not (case c (\tab \newline \formfeed \return \space) true false)))
                    (set! (.-frameset-ok? tree) false)
                    (recur (inc i)))))))))
      (tree/insert-character! tree s)))
  true)

(defn- font-allowed?
  "A font tag with color, face or size stays in foreign content (lexbor
  foreign_content_all)."
  [token]
  (some (fn [a]
          (contains? #{:color :face :size} (.-name a)))
        (.-attrs token)))

(defn- all!
  "Start tags that break out of foreign content to the HTML rules: pop
  foreign elements until an HTML or integration point is current, then let the
  current mode have the token."
  [tree token]
  (if (and (= :font (.-tag token)) (not (font-allowed? token)))
    (anything-else! tree token)
    (do (loop []
          (let [node (tree/open-elements-current tree)]
            (when (and node
                       (not (tree/mathml-text-integration-point? node))
                       (not (tree/html-integration-point? node))
                       (not (identical? :html (.-ns node))))
              (tree/open-elements-pop! tree)
              (recur))))
        ((.-mode tree) tree token))))

(defmode foreign-content [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (token-case token
      :script (script-closed! tree token)
      (:p :br) (all! tree token)
      (anything-else-closed! tree token))
    (token-case token
      :text (text! tree token)
      :comment (do (tree/insert-comment! tree (.-data token) nil) true)
      :processing-instruction
      (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
          true)
      :doctype true
      (:b :big :blockquote :body :br :center :code :dd :div :dl :dt :em :embed
       :h1 :h2 :h3 :h4 :h5 :h6 :head :hr :i :img :li :listing :menu :meta :nobr
       :ol :p :pre :ruby :s :small :span :strong :strike :sub :table :tt :u :ul
       :var :font)
      (all! tree token)
      (anything-else! tree token))))
