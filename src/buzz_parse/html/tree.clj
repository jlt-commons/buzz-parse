(ns buzz-parse.html.tree
  "The HTML tree builder's state and the operations its insertion modes share
  (lexbor html/tree.c, tree/open_elements.c, tree/active_formatting.c and
  tree/template_insertion.c). The insertion modes are in
  buzz-parse.html.tree.insertion-mode.*; parser.clj drives the whole thing.

  The tree holds the document being built, the stacks of open elements and of
  active formatting elements, the stack of template insertion modes, the
  current insertion mode and the flags the algorithm keeps. Nodes are
  buzz-parse.dom nodes, moved around as the algorithm demands."
  (:require [clojure.string :as str]
            [buzz-parse.dom :as dom]
            [buzz-parse.html.token :as token]
            [buzz-parse.html.tag :as tag]
            [buzz-parse.html.tags :as tags]
            [buzz-parse.html.select :as select]
            [buzz-parse.html.tokenizer :as tokenizer]
            [buzz-parse.html.tree.registry :as registry]))

(declare insert-html-element! popped!)

;; An object array that grows: lexbor's lexbor_array_t. Field and array reads
;; are the cheapest access Jolt offers, and the open elements stack is read
;; several times per token.
(deftype Stack [^:unsynchronized-mutable items ^:unsynchronized-mutable size])

(defn stack
  ([] (Stack. (make-array Object 8) 0))
  ([coll] (let [v (vec coll)] (Stack. (object-array v) (count v)))))

(defn stack-count [s] (.-size s))

(defn stack-get
  [s i]
  (aget (.-items s) i))

(defn stack-push!
  [s x]
  (let [n (.-size s)
        a (.-items s)]
    (if (== n (alength a))
      (let [b (make-array Object (* 2 n))]
        (System/arraycopy a 0 b 0 n)
        (aset b n x)
        (set! (.-items s) b))
      (aset a n x))
    (set! (.-size s) (inc n))
    x))

(defn stack-pop!
  [s]
  (let [n (.-size s)]
    (when (pos? n)
      (let [x (aget (.-items s) (dec n))]
        (set! (.-size s) (dec n))
        x))))

(defn stack-remove-at!
  [s i]
  (let [n (.-size s)
        a (.-items s)]
    (when (< i n)
      (System/arraycopy a (inc i) a i (- n (inc i)))
      (aset a (dec n) nil)
      (set! (.-size s) (dec n))))
  nil)

(defn stack-insert-at!
  [s i x]
  (let [n (.-size s)]
    (stack-push! s nil)
    (let [a (.-items s)]
      (System/arraycopy a i a (inc i) (- n i))
      (aset a i x)))
  x)

(defn stack-vec
  "The stack's items, bottom first."
  [s]
  (let [n (.-size s)
        a (.-items s)]
    (loop [i 0 v []]
      (if (< i n)
        (recur (inc i) (conj v (aget a i)))
        v))))

(defn truncate!
  "Sets a stack's size: shrinking drops the top items."
  [s n]
  (set! (.-size s) n)
  nil)

;; The marker on the list of active formatting elements (lexbor
;; lxb_html_tree_active_formatting_marker).
(def ^:private marker ::marker)

(deftype Tree [document
               ^:unsynchronized-mutable fragment
               ^:unsynchronized-mutable form
               open-elements
               active-formatting
               template-modes
               ^:unsynchronized-mutable pending-table
               ^:unsynchronized-mutable pending-non-ws?
               ^:unsynchronized-mutable foster-parenting?
               ^:unsynchronized-mutable frameset-ok?
               scripting?
               ^:unsynchronized-mutable mode
               ^:unsynchronized-mutable mode-name
               ^:unsynchronized-mutable original-mode
               ^:unsynchronized-mutable original-mode-name
               ^:unsynchronized-mutable status
               ^:unsynchronized-mutable before-append-attr
               ^:unsynchronized-mutable tkz])

(defn set-mode!
  [tree mode]
  (set! (.-mode tree) (registry/mode mode))
  (set! (.-mode-name tree) mode)
  nil)

(defn tree
  "A tree builder building document with tkz (lexbor lxb_html_tree_init)."
  [document tkz scripting?]
  (let [t (Tree. document nil nil (stack) (stack) (stack) nil false false true
                 scripting? nil :initial nil nil nil nil tkz)]
    (set-mode! t :initial)
    t))

(defn save-mode!
  "Records the current mode in original-mode (lexbor tree->original_mode =
  tree->mode)."
  [tree]
  (set! (.-original-mode tree) (.-mode tree))
  (set! (.-original-mode-name tree) (.-mode-name tree))
  nil)

(defn restore-mode!
  "Makes original-mode the current mode."
  [tree]
  (set! (.-mode tree) (.-original-mode tree))
  (set! (.-mode-name tree) (.-original-mode-name tree))
  nil)

(defn mode-name [tree] (.-mode-name tree))

(defn parse-error
  "A tree construction parse error (lexbor lxb_html_tree_parse_error). Errors
  are not collected, so this only names the spot in the algorithm."
  [_tree _code _token]
  nil)

(defn process-abort!
  "Stops parsing for good (lexbor lxb_html_tree_process_abort)."
  [tree]
  (when (nil? (.-status tree))
    (set! (.-status tree) :aborted))
  (truncate! (.-open-elements tree) 0)
  false)

(defn fragment? [tree] (some? (.-fragment tree)))

;; --- open elements (lexbor tree/open_elements.c) --------------------------------

(defn open-elements-count
  [tree]
  (.-size (.-open-elements tree)))

(defn open-elements-first
  [tree]
  (stack-get (.-open-elements tree) 0))

(defn open-elements-get
  [tree i]
  (stack-get (.-open-elements tree) i))

(defn open-elements-push!
  [tree node]
  (stack-push! (.-open-elements tree) node)
  nil)

(defn open-elements-pop!
  [tree]
  (let [node (stack-pop! (.-open-elements tree))]
    (when node (popped! node))
    node))

(defn open-elements-current
  "The node at the top of the stack of open elements, or nil (lexbor
  lxb_html_tree_current_node)."
  [tree]
  (let [s (.-open-elements tree)
        n (.-size s)]
    (if (pos? n)
      (aget (.-items s) (dec n))
      nil)))

(defn- popped!
  "The pop callback for an element leaving the stack of open elements: an
  option may clone itself into its select's selectedcontent (lexbor
  lxb_html_tree_open_elements_pop_cb)."
  [node]
  (when (select/option-node? node)
    (select/option-popped! node))
  nil)

(defn- pop-until-tags!
  [tree match]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop []
      (let [n (.-size s)]
        (when (pos? n)
          (let [node (aget a (dec n))]
            (set! (.-size s) (dec n))
            (when-not (match node)
              (popped! node)
              (recur)))))))
  nil)

(defn open-elements-pop-until-tag!
  "Pops until an element named tag in ns has been popped (lexbor
  pop_until_tag_id with exclude); an exhausted stack ends it too."
  [tree tag ns]
  (pop-until-tags! tree #(and (identical? tag (.-tag %)) (identical? ns (.-ns %)))))

(defn open-elements-pop-until-h123456!
  [tree]
  (pop-until-tags! tree #(and (contains? tag/h1-h6 (.-tag %)) (identical? :html (.-ns %)))))

(defn open-elements-pop-until-td-th!
  [tree]
  (pop-until-tags! tree #(and (contains? #{:td :th} (.-tag %)) (identical? :html (.-ns %)))))

(defn open-elements-pop-until-node!
  "Pops until node has been popped (lexbor pop_until_node with exclude)."
  [tree node]
  (pop-until-tags! tree #(identical? node %)))

(defn open-elements-pop-all!
  "Pops every open element, running the pop callbacks (lexbor
  lxb_html_tree_open_elements_pop_all)."
  [tree]
  (let [s (.-open-elements tree)]
    (loop []
      (when-some [node (stack-pop! s)]
        (popped! node)
        (recur))))
  nil)

(defn open-elements-index-of
  "The index of the element named tag in ns, from the bottom, or -1 (lexbor
  open_elements_find)."
  [tree tag ns]
  (let [s (.-open-elements tree)
        a (.-items s)
        n (.-size s)]
    (loop [i 0]
      (cond
        (>= i n) -1
        (let [node (aget a i)]
          (and (identical? tag (.-tag node)) (identical? ns (.-ns node))))
        i
        :else (recur (inc i))))))

(defn open-elements-index-of-reverse
  "As open-elements-index-of, from the top (lexbor open_elements_find_reverse)."
  [tree tag ns]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (cond
        (neg? i) -1
        (let [node (aget a i)]
          (and (identical? tag (.-tag node)) (identical? ns (.-ns node))))
        i
        :else (recur (dec i))))))

(defn open-elements-node-index-of
  "The index of node itself, from the bottom, or -1."
  [tree node]
  (let [s (.-open-elements tree)
        a (.-items s)
        n (.-size s)]
    (loop [i 0]
      (cond
        (>= i n) -1
        (identical? node (aget a i)) i
        :else (recur (inc i))))))

(defn open-elements-node-index-of-reverse
  "The index of node itself, from the top, or -1."
  [tree node]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (cond
        (neg? i) -1
        (identical? node (aget a i)) i
        :else (recur (dec i))))))

(defn open-elements-find-reverse
  "The topmost element named tag in ns, or nil."
  [tree tag ns]
  (let [i (open-elements-index-of-reverse tree tag ns)]
    (if (neg? i) nil (open-elements-get tree i))))

(defn open-elements-remove-node!
  "Removes node from the stack, if it is on it (lexbor
  lxb_html_tree_open_elements_remove_by_node)."
  [tree node]
  (let [i (open-elements-node-index-of tree node)]
    (when-not (neg? i)
      (stack-remove-at! (.-open-elements tree) i)))
  nil)

(defn open-elements-insert-after!
  [tree node i]
  (stack-insert-at! (.-open-elements tree) (inc i) node)
  nil)

(defn p-in-button-scope?
  "Whether a p element is in button scope (lexbor
  lxb_html_tree_open_elements_p_in_button_scope, without its cache)."
  [tree]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (if (neg? i)
        false
        (let [node (aget a i)]
          (cond
            (identical? :p (.-tag node)) true
            (tag/in-scope? (.-cat node) tags/scope-button) false
            :else (recur (dec i))))))))

;; --- active formatting (lexbor tree/active_formatting.c) ------------------------

(defn active-formatting-current
  [tree]
  (let [s (.-active-formatting tree)
        n (.-size s)]
    (if (pos? n) (aget (.-items s) (dec n)) nil)))

(defn active-formatting-get
  [tree i]
  (stack-get (.-active-formatting tree) i))

(defn active-formatting-count
  [tree]
  (.-size (.-active-formatting tree)))

(defn active-formatting-push!
  [tree node]
  (stack-push! (.-active-formatting tree) node)
  nil)

(defn active-formatting-pop!
  [tree]
  (stack-pop! (.-active-formatting tree)))

(defn active-formatting-push-marker!
  [tree]
  (stack-push! (.-active-formatting tree) marker)
  nil)

(defn active-formatting-insert!
  [tree node i]
  (stack-insert-at! (.-active-formatting tree) i node)
  nil)

(defn active-formatting-remove!
  [tree i]
  (stack-remove-at! (.-active-formatting tree) i)
  nil)

(defn active-formatting-up-to-last-marker!
  "Clears the list back to and including the last marker."
  [tree]
  (let [s (.-active-formatting tree)
        a (.-items s)]
    (loop []
      (let [n (.-size s)]
        (when (pos? n)
          (let [x (aget a (dec n))]
            (set! (.-size s) (dec n))
            (when-not (identical? x marker)
              (recur)))))))
  nil)

(defn active-formatting-index-of
  "The index of node on the list, from the bottom, or -1."
  [tree node]
  (let [s (.-active-formatting tree)
        a (.-items s)
        n (.-size s)]
    (loop [i 0]
      (cond
        (>= i n) -1
        (identical? node (aget a i)) i
        :else (recur (inc i))))))

(defn active-formatting-index-of-reverse
  "The index of node on the list, from the top, or -1."
  [tree node]
  (let [s (.-active-formatting tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (cond
        (neg? i) -1
        (identical? node (aget a i)) i
        :else (recur (dec i))))))

(defn active-formatting-remove-node!
  [tree node]
  (let [i (active-formatting-index-of tree node)]
    (when-not (neg? i)
      (stack-remove-at! (.-active-formatting tree) i)))
  nil)

(defn active-formatting-between-last-marker
  "The last entry named tag in the HTML namespace after the last marker, as
  [index node], or nil (lexbor active_formatting_between_last_marker)."
  [tree tag]
  (let [s (.-active-formatting tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (cond
        (neg? i) nil
        (identical? marker (aget a i)) nil
        (let [node (aget a i)]
          (and (identical? tag (.-tag node)) (identical? :html (.-ns node))))
        [i (aget a i)]
        :else (recur (dec i))))))

(defn- same-attributes?
  "Whether two elements carry the same attributes (lexbor
  lxb_dom_element_compare)."
  [a b]
  (let [as (.-attrs a)
        bs (.-attrs b)]
    (and (= (count as) (count bs))
         (loop [i 0]
           (or (>= i (count as))
               (let [x (nth as i)
                     y (nth bs i)]
                 (and (identical? (.-name x) (.-name y))
                      (identical? (.-ns x) (.-ns y))
                      (= (.-value x) (.-value y))
                      (recur (inc i)))))))))

(defn active-formatting-push-with-check-dupl!
  "Pushes node, first dropping the earliest of three earlier entries after the
  last marker with its name and attributes: the Noah's Ark clause."
  [tree node]
  (let [s (.-active-formatting tree)
        a (.-items s)]
    (loop [i (dec (.-size s))
           count 0
           earliest 0]
      (if (neg? i)
        (when (>= count 3)
          (stack-remove-at! s earliest))
        (let [x (aget a i)]
          (cond
            (identical? x marker)
            (when (>= count 3)
              (stack-remove-at! s earliest))

            (and (identical? (.-tag x) (.-tag node))
                 (identical? (.-ns x) (.-ns node))
                 (same-attributes? x node))
            (recur (dec i) (inc count) i)

            :else (recur (dec i) count earliest)))))
    (stack-push! s node)
    nil))

(defn fake-token
  "A start tag token for an element that already exists: it copies node's
  attributes instead of carrying any (lexbor's fake_token with base_element)."
  [node]
  (let [t (token/token)]
    (set! (.-kind t) :tag)
    (set! (.-tag t) (.-tag node))
    (set! (.-cat t) (.-cat node))
    (set! (.-base-element t) node)
    t))

(defn reconstruct-active-formatting!
  "Re-creates the active formatting elements that are no longer open (lexbor
  active_formatting_reconstruct_elements)."
  [tree]
  (let [af (.-active-formatting tree)
        a  (.-items af)
        n  (.-size af)]
    (when (pos? n)
      (let [open-or-marker? (fn [i]
                              (let [x (aget a i)]
                                (or (identical? x marker)
                                    (not (neg? (open-elements-node-index-of tree x))))))]
        (when-not (open-or-marker? (dec n))
          ;; rewind to the entry after the last one that is open or a marker
          (let [start (loop [i (- n 2)]
                        (if (or (neg? i) (open-or-marker? i))
                          (inc i)
                          (recur (dec i))))]
            (loop [i start]
              (when (< i n)
                (aset a i (insert-html-element! tree (fake-token (aget a i))))
                (recur (inc i)))))))))
  nil)

;; --- template insertion modes (lexbor tree/template_insertion.c) ----------------

(defn template-insertion-current
  [tree]
  (let [s (.-template-modes tree)
        n (.-size s)]
    (if (pos? n) (aget (.-items s) (dec n)) nil)))

(defn template-insertion-first
  [tree]
  (stack-get (.-template-modes tree) 0))

(defn template-insertion-push!
  [tree mode]
  (stack-push! (.-template-modes tree) mode)
  nil)

(defn template-insertion-pop!
  [tree]
  (stack-pop! (.-template-modes tree)))

(defn parsing-template-contents?
  [tree]
  (boolean
   (or (open-elements-find-reverse tree :template :html)
       (and (fragment? tree)
            (identical? :template (.-tag (.-fragment tree)))
            (identical? :html (.-ns (.-fragment tree)))))))

;; --- inserting ------------------------------------------------------------------

(defn create-element
  "An element node for tag in ns, with a template's content fragment and an
  SVG tag's qualified name in place (lexbor lxb_html_interface_create)."
  [_tree tag ns]
  (let [el (dom/element tag ns (tag/category tag ns))]
    (cond
      (identical? ns :svg)
      (when-some [fixed (tag/fixname-svg tag)]
        (set! (.-extra el) {:tag fixed}))

      (dom/template? el)
      (let [content (dom/document-fragment)]
        (set! (.-ns content) :html)
        (set! (.-content el) content)))
    el))

(defn insertion-point
  "Where a node is inserted, as [node before?]: after the last child of node,
  or before node (lexbor lxb_html_tree_appropriate_place_inserting_node)."
  [tree override-target]
  (let [target (or override-target (open-elements-current tree))]
    (if (and (.-foster-parenting? tree)
             target
             (identical? :html (.-ns target))
             (contains? #{:table :tbody :tfoot :thead :tr} (.-tag target)))
      (let [temp-i   (open-elements-index-of-reverse tree :template :html)
            table-i  (open-elements-index-of-reverse tree :table :html)
            table    (when-not (neg? table-i) (open-elements-get tree table-i))]
        (cond
          (and (not (neg? temp-i))
               (or (nil? table) (> temp-i table-i)))
          [(.-content (open-elements-get tree temp-i)) false]

          (nil? table)
          [(open-elements-first tree) false]

          (some? (.-parent table))
          [table true]

          :else
          [(open-elements-get tree (dec table-i)) false]))
      (if target
        [target false]
        nil))))

(defn resolve-point
  "An insertion point with a template replaced by its content fragment."
  [[pos before?]]
  (if (dom/template? pos)
    [(.-content pos) false]
    [pos before?]))

(defn insert-at-point!
  "Inserts node at a resolved insertion point (lexbor lxb_html_tree_insert_node).
  A child insertion runs the inserted steps an option has."
  [[pos before?] node]
  (if before?
    (dom/insert-before! pos node)
    (do (dom/insert-child! pos node)
        (when (select/option-node? node)
          (select/option-inserted! node))))
  node)

(defn insert-node!
  "Inserts node at the appropriate place, or under override-target. Inside a
  template that is the template's content fragment."
  [tree node override-target]
  (when-some [point (some-> (insertion-point tree override-target) resolve-point)]
    (insert-at-point! point node)))

(defn- adjust-attribute!
  "Applies the tree's attribute adjustment hook, if any (lexbor
  tree->before_append_attr)."
  [tree a]
  (when-some [f (.-before-append-attr tree)]
    (f tree a))
  a)

(defn append-attribute!
  "Adds the token attribute to element (lexbor lxb_html_tree_append_attribute)."
  [tree element token-attr ns]
  (let [a (dom/Attr. (.-name token-attr) (or (.-value token-attr) "") ns nil nil)]
    (adjust-attribute! tree a)
    (dom/append-attr! element a)
    (when (and (select/option-node? element) (identical? :selected (.-name a)))
      (select/option-selected-attribute! element))
    a))

(defn create-element-for-token
  "An element for a start tag token, with its attributes (lexbor
  lxb_html_tree_create_element_for_token). A fake token copies the attributes
  of its base element."
  [tree token ns]
  (let [element (create-element tree (.-tag token) ns)]
    (if-some [base (.-base-element token)]
      (doseq [a (dom/attrs base)]
        (let [copy (dom/Attr. (.-name a) (.-value a) (.-ns a) (.-prefix a) (.-qualified a))]
          (adjust-attribute! tree copy)
          (dom/append-attr! element copy)))
      (doseq [a (.-attrs token)]
        (append-attribute! tree element a ns)))
    element))

(defn insert-foreign-element!
  "Creates the element for a start tag token in ns, inserts it unless
  only-stack?, and pushes it on the stack of open elements (lexbor
  lxb_html_tree_insert_foreign_element). Answers the element."
  [tree token ns only-stack?]
  (let [element (create-element-for-token tree token ns)]
    (when-not only-stack?
      (insert-node! tree element nil))
    (open-elements-push! tree element)
    element))

(defn insert-html-element!
  [tree token]
  (insert-foreign-element! tree token :html false))

(defn append-attributes!
  "Adds token's attributes to an existing element, keeping the values it
  already has for a name (lexbor lxb_html_tree_append_attributes)."
  [tree element token ns]
  (doseq [a (.-attrs token)]
    (when-not (dom/attr element (.-name a) ns)
      (append-attribute! tree element a ns)))
  nil)

;; --- attribute adjustments for foreign content (lexbor tree.c) -----------------

(defn adjust-mathml-attribute!
  [_tree a]
  (when (identical? :definitionurl (.-name a))
    (set! (.-qualified a) :definitionURL))
  nil)

(defn adjust-svg-attribute!
  [_tree a]
  (when-some [fixed (get tags/adjust-svg-attributes (.-name a))]
    (set! (.-qualified a) fixed))
  nil)

(defn adjust-foreign-attribute!
  [_tree a]
  (when-some [{:keys [prefix local ns]} (get tags/adjust-foreign-attributes (.-name a))]
    (if (str/blank? prefix)
      (set! (.-ns a) ns)
      (do (set! (.-qualified a) (keyword (str prefix ":" (name local))))
          (set! (.-name a) local)
          (set! (.-prefix a) prefix)
          (set! (.-ns a) ns))))
  nil)

(defn adjust-attributes-mathml!
  [tree a]
  (adjust-mathml-attribute! tree a)
  (adjust-foreign-attribute! tree a))

(defn adjust-attributes-svg!
  [tree a]
  (adjust-svg-attribute! tree a)
  (adjust-foreign-attribute! tree a))

;; --- characters, comments, document types ---------------------------------------

(defn insert-character!
  "Inserts text at the appropriate place: appended to the previous text node
  when there is one, as a new text node otherwise. Answers the text node, or
  nil when the text is dropped (lexbor
  lxb_html_tree_insert_character_for_data)."
  [tree data]
  (if-some [[pos before?] (insertion-point tree nil)]
    (let [pos (if (dom/template? pos) (.-content pos) pos)]
      (if (identical? :document (.-type pos))
        nil
        (let [previous (if before? (.-prev pos) (.-last-child pos))]
          (if (and previous (dom/text-node? previous))
            (dom/append-text! previous data)
            (let [t (dom/text-node data)]
              (if before?
                (dom/insert-before! pos t)
                (dom/insert-child! pos t))
              t)))))
    nil))

(defn insert-comment!
  "Inserts a comment at the appropriate place, or as a child of pos
  (lexbor lxb_html_tree_insert_comment)."
  [tree data pos]
  (if pos
    (dom/insert-child! pos (dom/comment-node data))
    (insert-node! tree (dom/comment-node data) nil))
  nil)

(defn insert-processing-instruction!
  [tree target data pos]
  (insert-node! tree (dom/processing-instruction-node target data) pos)
  nil)

(defn create-document-type!
  "A document type from a doctype token, whose attributes are the name (the
  first attribute's name), then :public and :system (lexbor
  lxb_html_token_doctype_parse)."
  [_tree token]
  (let [[name-attr second third] (.-attrs token)
        name    (some-> name-attr .-name name)
        id      (fn [a kw] (when (and a (identical? kw (.-name a))) (.-value a)))
        public  (or (id second :public) "")
        system  (or (id second :system) (id third :system) "")]
    (dom/document-type-node name public system)))

;; --- text helpers for the insertion modes (lexbor token.c) ----------------------

(defn whitespace-end
  "The index of the first character of s that is not tab, LF, FF, CR or space."
  [s]
  (let [n (count s)]
    (loop [i 0]
      (if (< i n)
        (case (nth s i)
          (\tab \newline \formfeed \return \space) (recur (inc i))
          i)
        n))))

(defn text-skip-whitespace
  "s without its leading whitespace (lexbor lxb_html_token_data_skip_ws_begin)."
  [s]
  (let [i (whitespace-end s)]
    (if (zero? i) s (subs s i))))

(defn text-whitespace-only?
  [s]
  (= (count s) (whitespace-end s)))

(defn- replace-nulls
  [s replacement]
  (loop [i 0]
    (if (< i (count s))
      (if (= \u0000 (nth s i))
        (let [sb (StringBuilder.)]
          (.append sb (subs s 0 i))
          (loop [j i]
            (if (< j (count s))
              (let [c (nth s j)]
                (when (= c \u0000)
                  (.append sb replacement))
                (when-not (= c \u0000)
                  (.append sb c))
                (recur (inc j)))
              (.toString sb))))
        (recur (inc i)))
      s)))

(defn text-drop-nulls
  "s without its NULs (lexbor lxb_html_token_make_text_drop_null)."
  [s]
  (replace-nulls s ""))

(defn text-replace-nulls
  "s with each NUL replaced by U+FFFD (lexbor make_text_replace_null)."
  [s]
  (replace-nulls s "\uFFFD"))

;; --- scope (lexbor tree.c) --------------------------------------------------------

(defn html-node?
  "Whether node is an element named tag in the HTML namespace (lexbor
  lxb_html_tree_node_is)."
  [node tag]
  (and (identical? tag (.-tag node)) (identical? :html (.-ns node))))

(defn element-in-scope
  "The lowest element named tag in ns before the first scope boundary of
  category scope, or nil (lexbor lxb_html_tree_element_in_scope)."
  [tree tag ns scope]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (if (neg? i)
        nil
        (let [node (aget a i)]
          (if (and (identical? tag (.-tag node)) (identical? ns (.-ns node)))
            node
            (when-not (tag/in-scope? (.-cat node) scope)
              (recur (dec i)))))))))

(defn element-in-scope-by-node
  "node if it is before the first scope boundary, else nil."
  [tree node scope]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (if (neg? i)
        nil
        (let [x (aget a i)]
          (if (identical? x node)
            node
            (when-not (tag/in-scope? (.-cat x) scope)
              (recur (dec i)))))))))

(defn- element-in-scope-among
  [tree names scope]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (if (neg? i)
        nil
        (let [node (aget a i)]
          (if (and (contains? names (.-tag node)) (identical? :html (.-ns node)))
            node
            (when-not (tag/in-scope? (.-cat node) scope)
              (recur (dec i)))))))))

(defn heading-in-scope
  "The lowest h1..h6 element in default scope."
  [tree]
  (element-in-scope-among tree tag/h1-h6 tags/scope))

(defn table-section-in-scope
  "The lowest tbody, thead or tfoot element in table scope."
  [tree]
  (element-in-scope-among tree #{:tbody :thead :tfoot} tags/scope-table))

(defn cell-in-scope
  "The lowest td or th element in table scope."
  [tree]
  (element-in-scope-among tree #{:td :th} tags/scope-table))

(defn option-in-scope
  "The lowest option or optgroup element in default scope."
  [tree]
  (element-in-scope-among tree #{:option :optgroup} tags/scope))

(defn check-scope-element
  "Whether the stack of open elements holds one of the elements that make
  lexbor's scope checks succeed (lxb_html_tree_check_scope_element)."
  [tree]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i 0]
      (if (< i (.-size s))
        (if (contains? tag/check-scope-tags (.-tag (aget a i)))
          true
          (recur (inc i)))
        false))))

(defn special-index-after
  "The index of the first special element at or above i on the stack of open
  elements, or -1: the adoption agency's furthest block."
  [tree i]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [j i]
      (if (< j (.-size s))
        (if (tag/special? (.-cat (aget a j)))
          j
          (recur (inc j)))
        -1))))

(defn- pop-implied!
  [tree names except]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop []
      (let [n (.-size s)]
        (when (pos? n)
          (let [node (aget a (dec n))]
            (when (and (contains? names (.-tag node))
                       (identical? :html (.-ns node))
                       (not (identical? except (.-tag node))))
              (set! (.-size s) (dec n))
              (popped! node)
              (recur)))))))
  nil)

(defn generate-implied-end-tags!
  "Pops dd, dt, li, optgroup, option, p, rb, rp, rt and rtc, but not an
  element named except (lexbor lxb_html_tree_generate_implied_end_tags)."
  ([tree] (pop-implied! tree tag/implied-end-tags nil))
  ([tree except] (pop-implied! tree tag/implied-end-tags except)))

(defn generate-all-implied-end-tags!
  "Pops every element whose end tag may be implied, but not except (lexbor
  lxb_html_tree_generate_all_implied_end_tags_thoroughly)."
  ([tree] (pop-implied! tree tag/all-implied-end-tags nil))
  ([tree except] (pop-implied! tree tag/all-implied-end-tags except)))

(defn reset-insertion-mode!
  "Sets the insertion mode from the stack of open elements (lexbor
  lxb_html_tree_reset_insertion_mode_appropriately)."
  [tree]
  (let [s (.-open-elements tree)
        a (.-items s)]
    (loop [i (dec (.-size s))]
      (when-not (neg? i)
        (let [last? (zero? i)
              node  (if (and last? (fragment? tree)) (.-fragment tree) (aget a i))
              t     (.-tag node)
              html? (identical? :html (.-ns node))]
          (cond
            (not html?)
            (if last? (set-mode! tree :in-body) (recur (dec i)))

            (contains? #{:td :th} t)
            (if last?
              (do (set-mode! tree :in-body) nil)
              (do (set-mode! tree :in-cell) nil))

            (= :tr t)          (set-mode! tree :in-row)
            (contains? #{:tbody :tfoot :thead} t) (set-mode! tree :in-table-body)
            (= :caption t)     (set-mode! tree :in-caption)
            (= :colgroup t)    (set-mode! tree :in-column-group)
            (= :table t)       (set-mode! tree :in-table)
            (= :template t)    (set-mode! tree (template-insertion-current tree))
            (= :head t)        (if last? (set-mode! tree :in-body) (set-mode! tree :in-head))
            (= :body t)        (set-mode! tree :in-body)
            (= :frameset t)    (set-mode! tree :in-frameset)
            (= :html t)        (set-mode! tree (if (.-head (.-document tree)) :after-head :before-head))
            :else              (if last? (set-mode! tree :in-body) (recur (dec i))))))))
    nil)

(defn close-p-element!
  [tree token]
  (generate-implied-end-tags! tree :p)
  (when-not (html-node? (open-elements-current tree) :p)
    (parse-error tree :unexpected-element-in-body token))
  (open-elements-pop-until-tag! tree :p :html)
  nil)

(defn mathml-text-integration-point?
  [node]
  (and (identical? :math (.-ns node))
       (contains? #{:mi :mo :mn :ms :mtext} (.-tag node))))

(defn html-integration-point?
  [node]
  (cond
    (and (identical? :math (.-ns node)) (= :annotation-xml (.-tag node)))
    (when-some [value (dom/attr-value node :encoding)]
      (let [v (str/lower-case value)]
        (or (= v "text/html") (= v "application/xhtml+xml"))))

    (and (identical? :svg (.-ns node))
         (contains? #{:foreignobject :desc :title} (.-tag node)))
    true

    :else false))

(defn adjusted-current-node
  "The node the tokenizer and the dispatcher see as current: the fragment's
  context while the stack holds only the root (lexbor
  lxb_html_tree_adjusted_current_node)."
  [tree]
  (if (and (fragment? tree) (= 1 (open-elements-count tree)))
    (.-fragment tree)
    (open-elements-current tree)))

(defn construction-dispatcher
  "Runs the current insertion mode, or the foreign content rules (lexbor
  lxb_html_tree_construction_dispatcher). Answers true when the token was
  processed."
  [tree token]
  (let [adjusted (adjusted-current-node tree)
        tag-token? (token/tag-token? token)
        end-tag?    (and tag-token? (.-end-tag? token))
        t           (.-tag token)]
    (if (or (nil? adjusted) (identical? :html (.-ns adjusted)))
      ((.-mode tree) tree token)
      (cond
        (and (mathml-text-integration-point? adjusted)
             (or (not tag-token?)
                 (and (not end-tag?)
                      (not (= :mglyph t)) (not (= :malignmark t)))))
        ((.-mode tree) tree token)

        (and (= :math (.-ns adjusted)) (= :annotation-xml (.-tag adjusted))
             (not end-tag?) (= :svg t))
        ((.-mode tree) tree token)

        (and (html-integration-point? adjusted)
             (or (not end-tag?) (token/text? token)))
        ((.-mode tree) tree token)

        (= :eof t)
        ((.-mode tree) tree token)

        :else
        ((registry/mode :foreign-content) tree token)))))

(def ^:private reprocess-limit 1000)

(defn process-token!
  "Hands a token to the tree builder, processing it again while the insertion
  mode asks for it (lexbor lxb_html_tree_insertion_mode). Answers nil when
  parsing stopped."
  [tree token]
  (loop [n 0]
    (cond
      (.-status tree) nil
      (> n reprocess-limit) (do (set! (.-status tree) :error) nil)
      (construction-dispatcher tree token) token
      :else (recur (inc n)))))

(defn acknowledge-self-closing
  "A parse error when a non-void element was closed by a solidus (lexbor
  lxb_html_tree_acknowledge_token_self_closing)."
  [tree token]
  (when (and (.-self-closing? token)
             (not (tag/void? (.-tag token))))
    (parse-error tree :non-void-html-element-start-tag-with-trailing-solidus token))
  nil)

(defn generic-rawtext-parsing!
  "Inserts the element and switches the tokenizer to RAWTEXT for it (lexbor
  lxb_html_tree_generic_rawtext_parsing)."
  [tree token]
  (let [element (insert-html-element! tree token)]
    (tokenizer/set-state! (.-tkz tree) :rawtext-before (.-tag token))
    (save-mode! tree)
    (set-mode! tree :text)
    element))

(defn generic-rcdata-parsing!
  [tree token]
  (let [element (insert-html-element! tree token)]
    (tokenizer/set-state! (.-tkz tree) :rcdata-before (.-tag token))
    (save-mode! tree)
    (set-mode! tree :text)
    element))

(defn- adoption-inner-loop!
  "Steps 14 to 20 of the adoption agency: walks the stack from above the
  formatting element to the furthest block, then reparents and re-creates.
  Answers :again for another turn of the outer loop."
  [tree oel afe furthest ancestor fmt-node fb-i fmt-i]
  (loop [inner    1
         node-idx (dec fb-i)
         last     furthest
         bookmark fmt-i
         fmt-i    fmt-i]
    (let [node (aget oel node-idx)]
      (if (identical? node fmt-node)
        ;; the walk ends at the formatting element
        (let [new (create-element-for-token tree (fake-token fmt-node) :html)]
          (dom/remove! last)
          ;; 15.
          (insert-node! tree last ancestor)
          ;; 17. the furthest block's children move into the new element
          (loop [child (.-first-child furthest)]
            (when child
              (let [more (.-next child)]
                (dom/remove! child)
                (dom/insert-child! new child)
                (recur more))))
          ;; 18.
          (dom/insert-child! furthest new)
          ;; 19.
          (active-formatting-remove! tree fmt-i)
          (active-formatting-insert! tree new (if (> bookmark fmt-i) (dec bookmark) bookmark))
          ;; 20.
          (open-elements-remove-node! tree fmt-node)
          (open-elements-insert-after! tree new (open-elements-node-index-of tree furthest))
          :again)
        (let [afe-i (active-formatting-index-of tree node)]
          (if (neg? afe-i)
            ;; 14.6: not a formatting element, so only leave the stack
            (do (open-elements-remove-node! tree node)
                (recur (inc inner) (dec node-idx) last bookmark fmt-i))
            (if (> inner 3)
              ;; 14.5: past the third turn, leave both lists
              (do (active-formatting-remove! tree afe-i)
                  (open-elements-remove-node! tree node)
                  (recur (inc inner)
                         (dec node-idx)
                         last
                         (if (< afe-i bookmark) (dec bookmark) bookmark)
                         (if (< afe-i fmt-i) (dec fmt-i) fmt-i)))
              ;; 14.7: a new element takes node's place on both lists and
              ;; adopts `last`
              (let [new (create-element-for-token tree (fake-token node) :html)]
                (aset afe afe-i new)
                (aset oel node-idx new)
                ;; 14.9, 14.10
                (dom/remove! last)
                (dom/insert-child! new last)
                ;; 14.8
                (recur (inc inner)
                       (dec node-idx)
                       new
                       (if (identical? last furthest) (inc afe-i) bookmark)
                       fmt-i)))))))))

(defn adoption-agency!
  "Runs the adoption agency algorithm for token's end tag (lexbor
  lxb_html_tree_adoption_agency_algorithm). Answers true when there was no
  formatting element to adopt, so the caller should run the any-other-end-tag
  rule."
  [tree token]
  (let [subject (.-tag token)
        oel     (.-items (.-open-elements tree))
        afe     (.-items (.-active-formatting tree))
        current (open-elements-current tree)]
    (when (and current
               (html-node? current subject)
               (neg? (active-formatting-index-of tree current)))
      ;; 2. the current node is the subject but not a formatting element:
      ;;    pop it and stop
      (open-elements-pop! tree)
      false)
    ;; 4. the outer loop, at most eight times
    (loop [outer 0]
      (if (< outer 8)
        (let [;; 6. the last formatting element named by the token
              fmt (loop [i (dec (.-size (.-active-formatting tree)))]
                    (cond
                      (neg? i) nil
                      (identical? marker (aget afe i)) nil
                      (= subject (.-tag (aget afe i))) [i (aget afe i)]
                      :else (recur (dec i))))]
          (if (nil? fmt)
            ;; no formatting element: the caller runs the any-other-end-tag rule
            true
            (let [[fmt-i fmt-node] fmt
                  fmt-oel-i (open-elements-node-index-of tree fmt-node)]
              (cond
                ;; 7. not on the stack of open elements: forget it, stop
                (neg? fmt-oel-i)
                (do (parse-error tree :misplaced-end-tag-token token)
                    (active-formatting-remove-node! tree fmt-node)
                    false)

                ;; 8. not in scope: stop
                (nil? (element-in-scope-by-node tree fmt-node tags/scope))
                (do (parse-error tree :misplaced-end-tag-token token) false)

                :else
                (let [current (open-elements-current tree)
                      fb-i    (special-index-after tree fmt-oel-i)]
                  ;; 9.
                  (when-not (identical? fmt-node current)
                    (parse-error tree :unexpected-element-in-body token))
                  (if (neg? fb-i)
                    ;; 11. no furthest block: pop to it, forget it, stop
                    (do (open-elements-pop-until-node! tree fmt-node)
                        (active-formatting-remove-node! tree fmt-node)
                        false)
                    ;; 12. the common ancestor is the element below it
                    (let [furthest (open-elements-get tree fb-i)
                          ancestor (open-elements-get tree (dec fmt-oel-i))]
                      (if (= :again (adoption-inner-loop! tree oel afe furthest ancestor
                                                          fmt-node fb-i fmt-i))
                        (recur (inc outer))
                        false))))))))
        false))))

;; --- small helpers the insertion modes share -------------------------------------

(defn fake-tag-token
  "A start tag token for a tag with no attributes."
  [tag]
  (let [t (token/token)]
    (set! (.-kind t) :tag)
    (set! (.-tag t) tag)
    (set! (.-cat t) (tag/category tag :html))
    t))

(defn set-quirks!
  "Records the document's compatibility mode: :quirks, :limited-quirks or
  :no-quirks (lexbor document->compat_mode)."
  [tree mode]
  (set! (.-extra (.-document tree)) mode)
  nil)

(defn quirks-mode [tree] (or (.-extra (.-document tree)) :no-quirks))

(defn run-mode!
  "Runs the insertion mode named mode on token (lexbor calling
  lxb_html_tree_insertion_mode_* directly)."
  [mode tree token]
  ((registry/mode mode) tree token))

(defn insert-leading-whitespace!
  "Inserts the leading whitespace of a text token's data as characters and
  leaves the rest in token->data (lexbor
  lxb_html_token_data_split_ws_begin and insert_character). Answers true when
  nothing but whitespace was left."
  [tree token]
  (let [s (.-data token)
        i (whitespace-end s)]
    (when (pos? i)
      (insert-character! tree (subs s 0 i)))
    (set! (.-data token) (subs s i))
    (= i (count s))))
