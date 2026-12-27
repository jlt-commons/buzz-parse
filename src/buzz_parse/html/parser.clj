(ns buzz-parse.html.parser
  "Parses HTML into a DOM: the composition root that wires the tokenizer, its
  states and the tree builder together (lexbor html/parser.c).

  (parse html) answers the document node; (parse-fragment html tag) parses html
  as the contents of a tag element and answers the root element whose children
  are the fragment's nodes. Options: :scripting? (whether scripting is enabled,
  which changes how noscript elements parse) and :collect-errors? (gather the
  tokenizer's parse errors)."
  (:require [clojure.string :as str]
            [buzz-parse.dom :as dom]
            [buzz-parse.html.token :as token]
            [buzz-parse.html.tokenizer.base :as base]
            [buzz-parse.html.tokenizer :as tokenizer]
            [buzz-parse.html.tree :as tree]
            ;; loading these registers the states and the insertion modes
            [buzz-parse.html.tokenizer.comment]
            [buzz-parse.html.tokenizer.doctype]
            [buzz-parse.html.tokenizer.rawtext]
            [buzz-parse.html.tokenizer.rcdata]
            [buzz-parse.html.tokenizer.script]
            [buzz-parse.html.tree.insertion-mode]))

(defn- tokenizer-for
  "A tokenizer over html feeding tr (lexbor lxb_html_tree_init's callback)."
  [html tr {:keys [collect-errors?] :or {collect-errors? false}}]
  (let [tkz (base/tokenizer html
                            (fn [tkz token] (tree/process-token! tr token))
                            (fn [] (some-> (tree/adjusted-current-node tr) .-ns))
                            collect-errors?)]
    (set! (.-token tkz) (token/token))
    (base/go! tkz :data-before)
    tkz))

(defn parse-with-tree
  "Parses html as a document (lexbor lxb_html_parse); answers
  [document tree]."
  ([html] (parse-with-tree html {}))
  ([html {:keys [scripting?] :or {scripting? false} :as opts}]
   (let [document (dom/document)
         tr       (tree/tree document nil scripting?)
         tkz      (tokenizer-for html tr opts)]
     (set! (.-tkz tr) tkz)
     (tokenizer/tokenize! tkz)
     (tree/open-elements-pop-all! tr)
     [document tr])))

(defn parse
  "Parses html as a document and answers the document node."
  ([html] (parse html {}))
  ([html opts]
   (first (parse-with-tree html opts))))

(defn parse-fragment
  "Parses html as the contents of an element named tag in ns (lexbor
  lxb_html_parse_fragment_chunk_begin). Answers the root html element, whose
  children are the fragment's top-level nodes."
  ([html tag] (parse-fragment html tag :html {}))
  ([html tag ns] (parse-fragment html tag ns {}))
  ([html tag ns {:keys [scripting?] :or {scripting? false} :as opts}]
   (let [tag      (keyword (str/lower-case (name tag)))
         document (dom/document)
         ;; lexbor's lxb_html_document_parse_fragment clones the context
         ;; document's compatibility mode; the empty document the API parses
         ;; first is in quirks mode
         _        (set! (.-extra document) :quirks)
         root     (tree/create-element nil :html :html)
         fragment (tree/create-element nil tag ns)
         tr       (tree/tree document nil scripting?)
         tkz      (tokenizer-for html tr opts)]
     (set! (.-tkz tr) tkz)
     (dom/insert-child! document root)
     (set! (.-fragment tr) fragment)
     (tree/open-elements-push! tr root)
     (when (and (= :html ns) (= :template tag))
       (tree/template-insertion-push! tr :in-template))
     (tree/reset-insertion-mode! tr)
     (when (and (= :html ns) (= :form tag))
       (set! (.-form tr) fragment))
     (tokenizer/set-state-by-tag! tkz scripting? tag ns)
     (set! (.-tmp-tag tkz) nil)
     (tokenizer/tokenize! tkz)
     ;; lexbor's fragment end does not pop the stack of open elements
     ;; (lxb_html_parse_fragment_chunk_end), so pop callbacks don't run
     root)))
