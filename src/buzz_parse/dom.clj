(ns buzz-parse.dom
  "The DOM the parser builds. Nodes are mutable and linked into a tree the way
  lexbor's lxb_dom_node_t is (parent, first-child, last-child, prev, next): the
  HTML tree construction algorithm moves nodes around, so a persistent tree
  would only add cost. The parser owns the nodes while it builds; consumers
  read them afterwards.

  A node's type is one of :element, :text, :cdata, :comment,
  :processing-instruction, :document, :document-type or :document-fragment.
  Elements carry a namespace (:html, :svg or :math), a lowercase tag keyword
  and the tag's category mask (buzz-parse.html.tags). Text, comment, cdata and
  processing-instruction nodes carry their data; a document-type its name with
  its public and system ids in extra; a template its content fragment; a
  document its head and body elements."
  (:refer-clojure :exclude [descendants]))

(deftype Attr [^:unsynchronized-mutable name
               ^:unsynchronized-mutable value
               ^:unsynchronized-mutable ns
               ^:unsynchronized-mutable prefix
               ^:unsynchronized-mutable qualified]
  Object
  (toString [_] (str name "=" (pr-str value))))

(deftype Node [^:unsynchronized-mutable type
               ^:unsynchronized-mutable ns
               ^:unsynchronized-mutable tag
               ^:unsynchronized-mutable cat
               ^:unsynchronized-mutable parent
               ^:unsynchronized-mutable first-child
               ^:unsynchronized-mutable last-child
               ^:unsynchronized-mutable prev
               ^:unsynchronized-mutable next
               ^:unsynchronized-mutable attrs
               ^:unsynchronized-mutable data
               ^:unsynchronized-mutable content
               ^:unsynchronized-mutable head
               ^:unsynchronized-mutable body
               ^:unsynchronized-mutable extra])

(defn node
  ([type] (Node. type nil nil 0 nil nil nil nil nil nil nil nil nil nil nil))
  ([type tag ns cat]
   (let [n (node type)]
     (set! (.-tag n) tag)
     (set! (.-ns n) ns)
     (set! (.-cat n) cat)
     n)))

(defn document [] (node :document))
(defn document-fragment [] (node :document-fragment))

(defn text-node
  [data]
  (let [n (node :text)] (set! (.-data n) data) n))

(defn comment-node
  [data]
  (let [n (node :comment)] (set! (.-data n) data) n))

(defn cdata-node
  [data]
  (let [n (node :cdata)] (set! (.-data n) data) n))

(defn processing-instruction-node
  [target data]
  (let [n (node :processing-instruction)]
    (set! (.-data n) data)
    (set! (.-extra n) target)
    n))

(defn document-type-node
  [name public-id system-id]
  (let [n (node :document-type)]
    (set! (.-data n) name)
    (set! (.-extra n) {:public-id public-id :system-id system-id})
    n))

(defn element
  "An element node; ns is :html, :svg or :math and cat the tag's category mask
  in that namespace (buzz-parse.html.tag/category)."
  [tag ns cat]
  (node :element tag ns cat))

(defn element? [node] (identical? :element (.-type node)))
(defn text-node? [node] (identical? :text (.-type node)))
(defn template? [node] (and (identical? :template (.-tag node)) (identical? :html (.-ns node))))

;; --- structure ---------------------------------------------------------------

(defn insert-child!
  "Appends node as to's last child. node must be detached (lexbor
  lxb_dom_node_insert_child)."
  [to node]
  (if-some [last (.-last-child to)]
    (do (set! (.-next last) node)
        (set! (.-prev node) last))
    (set! (.-first-child to) node))
  (set! (.-parent node) to)
  (set! (.-last-child to) node)
  node)

(defn insert-before!
  "Inserts node before to, under to's parent."
  [to node]
  (set! (.-next node) to)
  (set! (.-prev node) (.-prev to))
  (set! (.-parent node) (.-parent to))
  (if-some [prev (.-prev to)]
    (set! (.-next prev) node)
    (when-some [parent (.-parent to)]
      (set! (.-first-child parent) node)))
  (set! (.-prev to) node)
  node)

(defn insert-after!
  [to node]
  (set! (.-next node) (.-next to))
  (set! (.-prev node) to)
  (set! (.-parent node) (.-parent to))
  (if-some [next (.-next to)]
    (set! (.-prev next) node)
    (when-some [parent (.-parent to)]
      (set! (.-last-child parent) node)))
  (set! (.-next to) node)
  node)

(defn remove!
  "Detaches node from its parent and siblings."
  [node]
  (let [prev (.-prev node)
        next (.-next node)]
    (if prev
      (set! (.-next prev) next)
      (when-some [parent (.-parent node)]
        (set! (.-first-child parent) next)))
    (if next
      (set! (.-prev next) prev)
      (when-some [parent (.-parent node)]
        (set! (.-last-child parent) prev))))
  (set! (.-parent node) nil)
  (set! (.-next node) nil)
  (set! (.-prev node) nil)
  node)

(defn replace!
  "Puts node in old's place; old is detached."
  [old node]
  (insert-before! old node)
  (remove! old)
  node)

(defn children
  "node's children as a vector, in order."
  [node]
  (loop [n (.-first-child node) v []]
    (if n
      (recur (.-next n) (conj v n))
      v)))

(defn child-seq
  "A lazy seq of node's children, in order."
  [node]
  (loop [n (.-first-child node) acc '()]
    (if n
      (recur (.-next n) (cons n acc))
      (seq (reverse acc)))))

(defn descendants
  "node's descendants in tree order, without node itself."
  [node]
  (loop [stack (if-some [first (.-first-child node)] [first] [])
         acc   (transient [])]
    (if-some [n (peek stack)]
      (recur (cond-> (pop stack)
               (.-next n)         (conj (.-next n))
               (.-first-child n)  (conj (.-first-child n)))
             (conj! acc n))
      (persistent! acc))))

;; --- attributes --------------------------------------------------------------

(defn attrs
  "node's attributes as a vector of Attr, in source order; empty when none."
  [node]
  (or (.-attrs node) []))

(defn attr
  "The Attr named name (a keyword), or nil. With one name argument the lookup
  is by local name whatever the attribute's namespace; given ns it must match
  too."
  ([node name]
   (loop [as (.-attrs node) i 0]
     (if (< i (count as))
       (let [a (nth as i)]
         (if (identical? name (.-name a))
           a
           (recur as (inc i))))
       nil)))
  ([node name ns]
   (loop [as (.-attrs node) i 0]
     (if (< i (count as))
       (let [a (nth as i)]
         (if (and (identical? name (.-name a)) (identical? ns (.-ns a)))
           a
           (recur as (inc i))))
       nil))))

(defn attr-value
  "The value of the attribute named name, or nil when it is absent."
  ([node name] (some-> (attr node name) .-value))
  ([node name ns] (some-> (attr node name ns) .-value)))

(defn append-attr!
  [node a]
  (set! (.-attrs node) (conj (or (.-attrs node) []) a))
  a)

(defn set-attr!
  "Sets the attribute name to value, replacing an existing one or appending."
  ([node name value] (set-attr! node name value :html nil nil))
  ([node name value ns prefix qualified]
   (if-some [a (attr node name ns)]
     (do (set! (.-value a) value)
         (when qualified (set! (.-qualified a) qualified))
         a)
     (append-attr! node (Attr. name (or value "") ns prefix qualified)))))

;; --- text --------------------------------------------------------------------

(defn append-text!
  "Appends s to a text node's data."
  [node s]
  (set! (.-data node) (str (.-data node) s))
  node)

(defn text-content
  "The text of node and its descendants, concatenated in tree order."
  [node]
  (loop [stack (list node) out (StringBuilder.)]
    (if-let [[n & more] (seq stack)]
      (if (text-node? n)
        (recur more (.append out (.-data n)))
        (recur (concat (children n) more) out))
      (.toString out))))
