(ns buzz-parse.html.tree-test-support
  "Test helper: a document as lexbor's html5lib-test serialization (lexbor
  lxb_html_serialize_pretty_deep_str with LXB_HTML_SERIALIZE_OPT_HTML5TEST):
  two spaces of indent per level, elements as <name> with each attribute on
  its own indented line, sorted by name, text raw in double quotes, comments
  as <!-- text -->, a template's children under a `content` line. This is the
  WPT tree-construction format without its `| ` prefixes."
  (:require [buzz-parse.dom :as dom]
            [buzz-parse.html.tag :as tag]))

(defn- indent!
  [^StringBuilder sb n]
  (dotimes [_ n] (.append sb "  ")))

(defn- attribute-name
  "lexbor lxb_html_serialize_attr_name_build, with the html5lib-test splitter."
  [a]
  (case (.-ns a)
    (:html nil) (name (.-name a))
    :xml        (str "xml " (name (.-name a)))
    :xmlns      (if (= :xmlns (.-name a)) "xmlns" (str "xmlns " (name (.-name a))))
    :xlink      (str "xlink " (name (.-name a)))
    (name (or (.-qualified a) (.-name a)))))

(defn- element-name
  "lexbor lxb_dom_element_qualified_name: an SVG element's camelCase name when
  it has one, else its tag."
  [el]
  (name (or (some-> (.-extra el) :tag) (.-tag el))))

(defn- void?
  [node]
  (and (identical? :html (.-ns node)) (tag/void? (.-tag node))))

(declare write-node!)

(defn- write-level!
  [sb node deep]
  (loop [n node]
    (when n
      (write-node! sb n deep)
      (recur (.-next n)))))

(defn- write-node!
  [^StringBuilder sb node deep]
  (case (.-type node)
    :element
    (do (indent! sb deep)
        (.append sb "<")
        (when-not (identical? :html (.-ns node))
          (.append sb (case (.-ns node) :svg "svg" :math "math" ""))
          (.append sb " "))
        (.append sb (element-name node))
        (.append sb ">")
        (doseq [a (sort-by attribute-name (dom/attrs node))]
          (.append sb "\n")
          (indent! sb (inc deep))
          (.append sb (attribute-name a))
          (.append sb "=\"")
          (.append sb (.-value a))
          (.append sb "\""))
        (.append sb "\n")
        (if (dom/template? node)
          (do (indent! sb (inc deep))
              (.append sb "content\n")
              (write-level! sb (.-first-child (.-content node)) (+ deep 2)))
          (when-not (void? node)
            (write-level! sb (.-first-child node) (inc deep)))))

    :text
    (do (indent! sb deep)
        (.append sb "\"")
        (.append sb (.-data node))
        (.append sb "\"\n"))

    :comment
    (do (indent! sb deep)
        (.append sb "<!-- ")
        (.append sb (.-data node))
        (.append sb " -->\n"))

    :processing-instruction
    (do (indent! sb deep)
        (.append sb "<?")
        (.append sb (str (.-extra node)))
        (.append sb " ")
        (.append sb (.-data node))
        (.append sb "?>\n"))

    :document-type
    (let [{:keys [public-id system-id]} (.-extra node)]
      (indent! sb deep)
      (.append sb "<!DOCTYPE ")
      (.append sb (or (some-> (.-data node) name) ""))
      (when (or (seq public-id) (seq system-id))
        (.append sb " \"")
        (.append sb (or public-id ""))
        (.append sb "\" \"")
        (.append sb (or system-id ""))
        (.append sb "\""))
      (.append sb ">\n"))

    nil))

(defn dump
  "The children of node in the html5lib-test format."
  [node]
  (let [sb (StringBuilder.)]
    (write-level! sb (.-first-child node) 0)
    (.toString sb)))
