(ns buzz-parse.html
  "HTML parsing with crouton's API. `parse` and `parse-string` return a tree
  compatible with clojure.xml/parse: maps with :tag, :attrs and :content, text
  as strings. `select` (CSS selectors) and `parse-fragment` are extras.

  The parser, tree builder, serializer and selector engine are native Clojure
  ports of lexbor."
  (:require [clojure.string :as str]
            [buzz-parse.dom :as dom]
            [buzz-parse.css.selectors :as css]
            [buzz-parse.html.parser :as parser]
            [buzz-parse.html.serialize :as serialize]))

;; jsoup keeps <script>/<style> contents verbatim (DataNode); other text goes
;; through TextNode.text(), which collapses whitespace runs to one space.
(def ^:private data-tags #{:script :style})

(defn- normalize-whitespace [s]
  (str/replace s #"[ \t\n\f\r]+" " "))

(defn- join-adjacent-strings [coll]
  (reduce (fn [acc x]
            (let [prev (peek acc)]
              (if (and (string? x) (string? prev))
                (conj (pop acc) (str prev x))
                (conj acc x))))
          []
          coll))

(defn- node-children
  "node's children in the clojure.xml sense: a template's content fragment's
  children are its children (lexbor dom_interface template content walk)."
  [node]
  (if (dom/template? node)
    (if-some [content (.-content node)]
      (dom/children content)
      [])
    (dom/children node)))

(defn- attr-key [a]
  (let [local (.-name a)]
    (case (.-ns a)
      :xml (keyword (str "xml:" (name local)))
      :xmlns (if (= :xmlns local)
               :xmlns
               (keyword (str "xmlns:" (name local))))
      :xlink (keyword (str "xlink:" (name local)))
      (if-some [qualified (.-qualified a)]
        (keyword (name qualified))
        local))))

(defn- attrs [node]
  (->> (dom/attrs node)
       (map (fn [a] [(attr-key a) (or (.-value a) "")]))
       (into {})))

(declare ->clj)

(defn- content [node parent-tag]
  (->> (node-children node)
       (keep #(->clj % parent-tag))
       join-adjacent-strings
       not-empty))

(defn- ->clj
  "Node as Clojure data: an element map, a string, or nil (comments, doctypes,
  processing instructions). parent-tag picks data vs text handling."
  [node parent-tag]
  (let [t (.-type node)]
    (cond
      (= t :element)
      (let [tag (.-tag node)]
        {:tag tag
         :attrs (not-empty (attrs node))
         :content (content node tag)})

      (or (= t :text) (= t :cdata))
      (let [s (or (.-data node) "")]
        (if (data-tags parent-tag) s (normalize-whitespace s)))

      :else nil)))

(defn parse-string
  "Reads and parses the HTML from a supplied source text."
  [string]
  (let [doc (parser/parse string)]
    (some #(when (dom/element? %) (->clj % nil))
          (dom/children doc))))

(defn parse
  "Reads and parses the HTML from the supplied source, which may be anything
  that can be consumed by clojure.core/slurp. Returns a tree compatible with
  that returned by clojure.xml/parse, i.e. a map that has the keys :tag, :attrs
  and :content."
  [source]
  (parse-string (slurp source)))

(defn parse-fragment
  "Parses an HTML fragment as the contents of a <body>, without synthesizing
  html/head/body. Returns a vector of the fragment's top-level nodes (element
  maps and strings), empty when there are none."
  [string]
  (let [root (parser/parse-fragment string :body)]
    (or (content root :body) [])))

(def ^:private renderers
  {:tree       #(->clj % nil)
   :html       serialize/outer-html
   :inner-html serialize/inner-html
   :text       dom/text-content})

(defn select
  "Parses html (a string) and returns a vector of the nodes matching the CSS
  selector, in document order, each node once. opts:

    :as  :tree (default) element maps like parse returns
         :html        outer HTML of each match
         :inner-html  HTML of each match's children
         :text        text content of each match (whitespace kept)

  Throws ex-info for a selector lexbor can't parse."
  ([html selector] (select html selector {}))
  ([html selector {:keys [as] :or {as :tree}}]
   (let [render (or (renderers as)
                    (throw (ex-info (str "unknown :as " (pr-str as))
                                    {:as as :expected (set (keys renderers))})))
         doc (parser/parse html)
         sels (css/parse selector)
         nodes (try
                 (css/find doc sels)
                 (catch Exception e
                   (if (:buzz-parse.css.selectors/match-error (ex-data e))
                     (throw (ex-info (str "invalid CSS selector: " selector)
                                     {:selector selector}))
                     (throw e))))]
     (mapv render nodes))))
