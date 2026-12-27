(ns buzz-parse.html.serialize
  "HTML serialization, a DOM back to markup: lexbor's html/serialize.c (the
  lxb_html_serialize_tree_* and lxb_html_serialize_deep_* functions) with the
  options of html/serialize_ext.c (lxb_html_serialize_ext_opt_t) as keyword
  arguments.

  (outer-html node) writes node and its subtree, (inner-html node) its
  children; write-tree and write-deep are the same into a StringBuilder the
  caller supplies. A document is written as its children, without the document
  node, so the outer HTML of a document is its doctype followed by
  <html>...</html>.

  Text is written as lexbor writes it: & < > and U+00A0 as entities (and \" in
  attribute values), except the text of script, style, xmp, iframe, noembed,
  noframes and plaintext elements, which is written as is. A template's content
  is written in place, between its tags. Void elements get no end tag and
  their children, if a DOM gives them any, are not written. Comments, cdata
  and processing instruction data are written as is.

  The options are lexbor's ext flags:

    :skip-ws-nodes?    drop text nodes that are all whitespace
    :skip-comment?     drop comments
    :replace-newline?  write LF and CR in text as spaces
    :raw?              write text and attribute values without entities
    :without-closing?  write start tags only
    :tag-with-ns?      prefix foreign element names with their namespace:
                       <svg:rect>, <math:mn>
    :full-doctype?     write the doctype's public and system identifiers
    :pretty?           lexbor's debug layout: one node per line, indented by
                       :indent (one space), text in quotes
  "
  (:require [buzz-parse.dom :as dom]
            [buzz-parse.html.tag :as tag]))

;; --- tables -------------------------------------------------------------------

(def ^:private void-tags
  "lexbor lxb_html_node_is_void: the HTML elements written without an end tag,
  whose children are not written. lexbor's list is wider than the spec's void
  elements: basefont, bgsound, frame, keygen and param are in it too."
  #{:area :base :basefont :bgsound :br :col :embed :frame :hr :img :input
    :keygen :link :meta :param :source :track :wbr})

(def ^:private raw-text-tags
  "HTML elements whose text is written as is (lexbor
  lxb_html_serialize_text_cb). lexbor lists noscript too, when the document has
  scripting enabled; this DOM has no scripting flag, so noscript text is
  escaped, as lexbor writes it with scripting off."
  #{:style :script :xmp :iframe :noembed :noframes :plaintext})

(def ^:private tag-prefixes
  "The prefix written before a foreign element's name with :tag-with-ns?
  (lexbor lxb_ns_prefix_res_data)."
  {:svg "svg" :math "math"})

(def ^:private option-keys
  "The options outer-html, inner-html, write-tree and write-deep take."
  #{:skip-ws-nodes? :skip-comment? :replace-newline? :raw? :without-closing?
    :tag-with-ns? :full-doctype? :pretty? :indent})

(deftype Opts [skip-ws skip-comment replace-newline raw without-closing
               tag-with-ns full-doctype pretty indent])

(defn- options
  "The keyword arguments of outer-html and inner-html (the map write-tree and
  write-deep take) as an Opts."
  [m]
  (if (nil? m)
    (Opts. false false false false false false false false " ")
    (do
      (doseq [k (keys m)]
        (when-not (contains? option-keys k)
          (throw (ex-info (str "unknown serialization option " (pr-str k))
                          {:option k :expected option-keys}))))
      (let [indent (:indent m)]
        (when (and (some? indent) (not (string? indent)))
          (throw (ex-info "the :indent option must be a string" {:indent indent})))
        ;; lexbor's default indent is one space; an empty one is replaced by it
        (Opts. (boolean (:skip-ws-nodes? m))
               (boolean (:skip-comment? m))
               (boolean (:replace-newline? m))
               (boolean (:raw? m))
               (boolean (:without-closing? m))
               (boolean (:tag-with-ns? m))
               (boolean (:full-doctype? m))
               (boolean (:pretty? m))
               (if (and (string? indent) (pos? (.length ^String indent))) indent " "))))))

;; --- names --------------------------------------------------------------------

(defn- void?
  "lexbor lxb_html_node_is_void."
  [node]
  (and (identical? :html (.-ns node))
       (contains? void-tags (.-tag node))))

(defn- tag-name
  "The element's name as written: lexbor lxb_dom_element_qualified_name, which
  is the adjusted camelCase name for an SVG element (lxb_html_tag_fixname_svg),
  the local name otherwise."
  [node]
  (let [t (.-tag node)]
    (name (if (identical? :svg (.-ns node))
            (or (tag/fixname-svg t) t)
            t))))

(defn- attr-name
  "The attribute's name as written (lexbor lxb_html_serialize_attribute_cb):
  the prefix lexbor gives xml, xmlns and xlink attributes followed by the local
  name, xmlns itself bare; any other attribute's qualified name when the DOM
  has one, else its name."
  [a]
  (let [local (name (.-name a))]
    (case (.-ns a)
      :xml (str "xml:" local)
      :xmlns (if (identical? :xmlns (.-name a)) "xmlns" (str "xmlns:" local))
      :xlink (str "xlink:" local)
      (or (when-some [prefix (.-prefix a)]
            (when (pos? (count prefix)) (str prefix ":" local)))
          (if-some [qualified (.-qualified a)] (name qualified) local)))))

;; --- writing ------------------------------------------------------------------

(defn- append-escaped!
  "Appends s to sb with lexbor's escaping (lxb_html_serialize_ext_escaping_
  attribute and _string): & < > and U+00A0 as entities, \" too when attr?, a
  space in place of LF and CR when replace-newline? (lexbor
  lxb_html_serialize_ext_opt_string), which it never does in attribute values."
  [^StringBuilder sb ^String s attr? replace-newline?]
  (let [n (.length s)]
    (loop [i 0 start 0]
      (if (= i n)
        (when (< start i)
          (.append sb (subs s start i)))
        (case (.charAt s i)
          \& (do (when (< start i) (.append sb (subs s start i)))
                 (.append sb "&amp;")
                 (recur (inc i) (inc i)))
          \< (do (when (< start i) (.append sb (subs s start i)))
                 (.append sb "&lt;")
                 (recur (inc i) (inc i)))
          \> (do (when (< start i) (.append sb (subs s start i)))
                 (.append sb "&gt;")
                 (recur (inc i) (inc i)))
          \u00a0 (do (when (< start i) (.append sb (subs s start i)))
                     (.append sb "&nbsp;")
                     (recur (inc i) (inc i)))
          \" (if attr?
               (do (when (< start i) (.append sb (subs s start i)))
                   (.append sb "&quot;")
                   (recur (inc i) (inc i)))
               (recur (inc i) start))
          (\newline \return) (if replace-newline?
                               (do (when (< start i) (.append sb (subs s start i)))
                                   (.append sb \space)
                                   (recur (inc i) (inc i)))
                               (recur (inc i) start))
          (recur (inc i) start)))))
    nil))

(defn- ws-only?
  "Whether s is all whitespace (lexbor lexbor_tokenizer_chars_map's
  whitespace: tab, LF, FF, CR and space)."
  [^String s]
  (let [n (.length s)]
    (loop [i 0]
      (if (< i n)
        (case (.charAt s i)
          (\tab \newline \formfeed \return \space) (recur (inc i))
          false)
        true))))

(defn- raw-text?
  "Whether node's parent is an HTML element whose text lexbor writes as is."
  [node]
  (when-some [parent (.-parent node)]
    (and (identical? :html (.-ns parent))
         (contains? raw-text-tags (.-tag parent)))))

(defn- indent!
  "Writes the indent once per level (lexbor lxb_html_serialize_ext_indent)."
  [^StringBuilder sb level indent]
  (loop [i 0]
    (when (< i level)
      (.append sb indent)
      (recur (inc i))))
  nil)

(defn- write-attributes!
  [^StringBuilder sb attrs opts]
  (loop [i 0]
    (when (< i (count attrs))
      (let [a (nth attrs i)]
        (.append sb \space)
        (.append sb (attr-name a))
        (.append sb "=\"")
        (if (.-raw opts)
          (.append sb (or (.-value a) ""))
          (append-escaped! sb (or (.-value a) "") true false))
        (.append sb \")
        (recur (inc i)))))
  nil)

(declare write-node!)

(defn- open-element!
  "Writes node's start tag (lexbor lxb_html_serialize_ext_element_cb_h)."
  [^StringBuilder sb node level opts]
  (when (.-pretty opts)
    (indent! sb level (.-indent opts)))
  (.append sb \<)
  (when (and (.-tag-with-ns opts)
             (not (identical? :html (.-ns node))))
    (when-some [prefix (tag-prefixes (.-ns node))]
      (.append sb prefix)
      (.append sb \:)))
  (.append sb (tag-name node))
  (when-some [attrs (.-attrs node)]
    (write-attributes! sb attrs opts))
  (.append sb \>)
  nil)

(defn- close-element!
  "Writes node's end tag (lexbor
  lxb_html_serialize_ext_element_wo_attr_cb_h, is_close true)."
  [^StringBuilder sb node level opts]
  (when (.-pretty opts)
    (indent! sb level (.-indent opts)))
  (.append sb "</")
  (when (and (.-tag-with-ns opts)
             (not (identical? :html (.-ns node))))
    (when-some [prefix (tag-prefixes (.-ns node))]
      (.append sb prefix)
      (.append sb \:)))
  (.append sb (tag-name node))
  (.append sb \>)
  (when (.-pretty opts)
    (.append sb \newline))
  nil)

(defn- write-text!
  "Writes a text node (lexbor lxb_html_serialize_text_cb and
  lxb_html_serialize_ext_text_cb_h); answers true when skipped."
  [^StringBuilder sb node level opts]
  (let [data (or (.-data node) "")]
    (if (and (.-skip-ws opts) (ws-only? data))
      true
      (do
        (when (.-pretty opts)
          (indent! sb level (.-indent opts))
          (.append sb \"))
        (if (or (raw-text? node) (.-raw opts))
          (if (and (.-replace-newline opts) (not (.-raw opts)))
            (append-escaped! sb data false true) ; only the newlines go
            (.append sb data))
          (append-escaped! sb data false (.-replace-newline opts)))
        (when (.-pretty opts)
          (.append sb \"))
        false))))

(defn- write-comment!
  [^StringBuilder sb node level opts]
  (if (.-skip-comment opts)
    true
    (do
      (when (.-pretty opts)
        (indent! sb level (.-indent opts)))
      (.append sb "<!--")
      (.append sb (or (.-data node) ""))
      (.append sb "-->")
      false)))

(defn- write-processing-instruction!
  "Writes <?target data?> (lexbor
  lxb_html_serialize_processing_instruction_cb): the space is always there."
  [^StringBuilder sb node level opts]
  (when (.-pretty opts)
    (indent! sb level (.-indent opts)))
  (.append sb "<?")
  (.append sb (or (.-extra node) ""))
  (.append sb \space)
  (.append sb (or (.-data node) ""))
  (.append sb "?>")
  nil)

(defn- write-document-type!
  "Writes a doctype: <!DOCTYPE name> (lexbor
  lxb_html_serialize_document_type_cb), or with the identifiers (lexbor
  lxb_html_serialize_ext_document_type_full_cb): <!DOCTYPE name PUBLIC \"public\"
  \"system\">, <!DOCTYPE name SYSTEM \"system\"> or <!DOCTYPE name PUBLIC
  \"public\">."
  [^StringBuilder sb node level opts]
  (when (.-pretty opts)
    (indent! sb level (.-indent opts)))
  (.append sb "<!DOCTYPE")
  (let [tname (or (.-data node) "")
        {:keys [public-id system-id]} (or (.-extra node) {})
        public-id  (or public-id "")
        system-id (or system-id "")
        has-name   (pos? (.length ^String tname))
        has-public (pos? (.length ^String public-id))
        has-system (pos? (.length ^String system-id))]
    (when has-name
      (.append sb \space)
      (.append sb tname))
    (when (and (.-full-doctype opts) has-public)
      (.append sb " PUBLIC \"")
      (.append sb public-id)
      (.append sb \"))
    (when (and (.-full-doctype opts) has-system)
      (.append sb (if has-public " \"" " SYSTEM \""))
      (.append sb system-id)
      (.append sb \"))
    (.append sb \>)
    nil))

(defn- write-node!
  "Writes node itself, not its children (lexbor
  lxb_html_serialize_ext_node_cb_h); answers true when the options skip it."
  [^StringBuilder sb node level opts]
  (case (.-type node)
    :element (do (open-element! sb node level opts) false)
    :text (write-text! sb node level opts)
    :comment (write-comment! sb node level opts)
    :processing-instruction (write-processing-instruction! sb node level opts)
    :document-type (write-document-type! sb node level opts)
    :cdata (do (when (.-pretty opts)
                 (indent! sb level (.-indent opts)))
               (.append sb "<![CDATA[")
               (.append sb (or (.-data node) ""))
               (.append sb "]]>")
               (when (.-pretty opts) (.append sb \newline))
               false)
    :document (do (when (.-pretty opts)
                    (indent! sb level (.-indent opts))
                    (.append sb "<#document>")
                    (.append sb \newline))
                  false)
    (throw (ex-info (str "cannot serialize a " (.-type node) " node")
                    {:type (.-type node) :node node}))))

;; --- the walk -----------------------------------------------------------------

(defn- first-descendant
  "The first node written inside node with its level and the templates whose
  content it is nested in, or nil when node has no content to write: a void
  element has none, a template is written through its content (lexbor
  lxb_html_serialize_ext_walk, lxb_html_serialize_subtree_node)."
  [^StringBuilder sb node level opts frames]
  (if (void? node)
    nil
    (if (dom/template? node)
      (when-some [child (some-> (.-content node) .-first-child)]
        (when (.-pretty opts)
          (indent! sb (inc level) (.-indent opts))
          (.append sb "<#document-fragment>")
          (.append sb \newline))
        ;; lexbor steps two levels into a template's content when pretty
        [child (+ level (if (.-pretty opts) 2 1)) (conj frames node)])
      (when-some [child (.-first-child node)]
        [child (inc level) frames]))))

(defn- close-upto!
  "Closes node and its ancestors back to root, then answers the next node to
  write with its level and frames, or nil when root is closed (lexbor the
  for(;;) loop of lxb_html_serialize_ext_walk and
  lxb_html_serialize_subtree_parent). frames are the templates whose content
  the walk is inside, innermost first: a template's content is a document
  fragment, and leaving it returns to the template."
  [^StringBuilder sb node root level opts frames]
  (let [step (if (.-pretty opts) 2 1)]
    (loop [node node level level frames frames]
      (when (and (identical? :element (.-type node))
                 (not (.-without-closing opts))
                 (not (void? node)))
        (close-element! sb node level opts))
      (if (identical? node root)
        nil
        (if-some [sibling (.-next node)]
          [sibling level frames]
          (if-some [parent (.-parent node)]
            (if (and (seq frames)
                     (identical? :document-fragment (.-type parent))
                     (identical? parent (.-content (first frames))))
              (let [template (first frames)]
                (recur template (- level step) (next frames)))
              (recur parent (dec level) frames))
            ;; no parent: the content of the template on top of frames
            (if-some [template (first frames)]
              (recur template (- level step) (next frames))
              nil)))))))

(declare write-walk!)

(defn- write-walk!
  "Writes root and its subtree (lexbor lxb_html_serialize_ext_walk)."
  [^StringBuilder sb root level opts frames]
  (loop [node root level level frames frames]
    (let [skipped? (write-node! sb node level opts)]
      (when (and (.-pretty opts) (not skipped?))
        (.append sb \newline))
      (if-some [[child level' frames'] (first-descendant sb node level opts frames)]
        (recur child level' frames')
        (when-some [[sibling level' frames'] (close-upto! sb node root level opts frames)]
          (recur sibling level' frames')))))
  nil)

;; --- API ----------------------------------------------------------------------

(defn write-tree
  "Writes node and its subtree to sb (lexbor lxb_html_serialize_tree_str):
  the fast path behind outer-html. A document is written as its children.
  opts is the options map outer-html takes as keyword arguments. Throws for a
  document fragment, which has no markup (lexbor answers an error status)."
  ([^StringBuilder sb node]
   (write-tree sb node nil))
  ([^StringBuilder sb node opts]
   (let [opts (options opts)]
     (if (nil? node)
       (throw (ex-info "cannot serialize nil" {}))
       (if (identical? :document (.-type node))
         (loop [child (.-first-child node)]
           (when-some [n child]
             (write-walk! sb n 0 opts nil)
             (recur (.-next n))))
         (write-walk! sb node 0 opts nil))))
   sb))

(defn write-deep
  "Writes node's children to sb, each with its subtree (lexbor
  lxb_html_serialize_deep_str): the fast path behind inner-html. A template's
  children are its content's; a void element's are not written."
  ([^StringBuilder sb node]
   (write-deep sb node nil))
  ([^StringBuilder sb node opts]
   (let [opts (options opts)]
     (when (nil? node)
       (throw (ex-info "cannot serialize nil" {})))
     (let [child (if (dom/template? node)
                   (some-> (.-content node) .-first-child)
                   (when-not (void? node) (.-first-child node)))]
       (loop [n child]
         (when-some [n n]
           (write-walk! sb n 0 opts nil)
           (recur (.-next n))))))
   sb))

(defn outer-html
  "node and its subtree as HTML (lexbor lxb_html_serialize_tree_str). A
  document is written as its children: its doctype followed by <html>. See the
  namespace doc for the options."
  {:arglists '([node & {:keys [skip-ws-nodes? skip-comment? replace-newline? raw?
                               without-closing? tag-with-ns? full-doctype? pretty? indent]}])}
  ([node]
   (let [sb (StringBuilder.)]
     (write-tree sb node)
     (.toString sb)))
  ([node & {:as opts}]
   (let [sb (StringBuilder.)]
     (write-tree sb node opts)
     (.toString sb))))

(defn inner-html
  "node's children as HTML (lexbor lxb_html_serialize_deep_str): the markup
  between node's tags. See the namespace doc for the options."
  {:arglists '([node & {:keys [skip-ws-nodes? skip-comment? replace-newline? raw?
                               without-closing? tag-with-ns? full-doctype? pretty? indent]}])}
  ([node]
   (let [sb (StringBuilder.)]
     (write-deep sb node)
     (.toString sb)))
  ([node & {:as opts}]
   (let [sb (StringBuilder.)]
     (write-deep sb node opts)
     (.toString sb))))

(defn text-content
  "The text of node and its descendants, concatenated in tree order (lexbor
  lxb_dom_node_text_content)."
  [node]
  (dom/text-content node))
