(ns buzz-parse.html.select
  "The option/select/selectedcontent behaviour the parser runs into: an
  option's selectedness, the selectedness setting algorithm, and the clone of
  the selected option into a select's selectedcontent element (lexbor
  html/interfaces/select_element.c, option_element.c, selectedcontent_element.c)."
  (:require [clojure.string :as str]
            [buzz-parse.dom :as dom]))

(defn option-node? [node]
  (and (identical? :element (.-type node))
       (identical? :option (.-tag node))
       (identical? :html (.-ns node))))

(defn- select-element? [node]
  (and node (identical? :select (.-tag node)) (identical? :html (.-ns node))))

(defn- selectedcontent-element? [node]
  (and (identical? :selectedcontent (.-tag node)) (identical? :html (.-ns node))))

(defn option-selectedness?
  "Whether option is selected (its selectedness, kept in node.extra)."
  [option]
  (boolean (some-> (.-extra option) :selectedness)))

(defn- set-selectedness!
  [option v]
  (set! (.-extra option) (assoc (or (.-extra option) {}) :selectedness v))
  nil)

(defn- selected-attribute?
  [option]
  (some? (dom/attr option :selected)))

(defn- nearest-ancestor-select
  "The select an option belongs to, or nil (lexbor
  lxb_html_option_element_nearest_ancestor_select)."
  [option]
  (loop [node (.-parent option)
         optgroup nil]
    (when node
      (let [tag (.-tag node)
            html? (identical? :html (.-ns node))]
        (cond
          (and html? (contains? #{:datalist :hr :option} tag)) nil

          (and html? (identical? :optgroup tag) optgroup) nil

          (and html? (identical? :optgroup tag))
          (recur (.-parent node) node)

          (and html? (identical? :select tag)) node

          :else (recur (.-parent node) optgroup))))))

(defn- option-disabled?
  "lexbor lxb_html_option_is_disabled."
  [option]
  (if (some? (dom/attr option :disabled))
    true
    (loop [node (.-parent option)]
      (when node
        (let [tag (.-tag node)
              html? (identical? :html (.-ns node))]
          (cond
            (and html? (contains? #{:select :datalist :hr :option} tag)) false
            (and html? (identical? :optgroup tag)) (some? (dom/attr node :disabled))
            :else (recur (.-parent node))))))))

(defn- display-size
  "lexbor lxb_html_select_selectedness_display_size."
  [select]
  (let [default (if (some? (dom/attr select :multiple)) 4 1)]
    (if-some [v (dom/attr-value select :size)]
      (let [v (str/trim v)]
        (if (and (pos? (count v)) (every? #(<= 48 (int %) 57) v))
          (parse-long v)
          default))
      default)))

(defn- walk-next
  "The next node in lexbor's lxb_dom_node_simple_walk order, or nil."
  [root node skip?]
  (if (and (some? (.-first-child node)) skip?)
    (.-first-child node)
    (loop [n node]
      (cond
        (identical? n root) nil
        (some? (.-next n)) (.-next n)
        :else (recur (.-parent n))))))

(defn- select-list-of-options
  "Calls f with each option element in select's list of options, in tree order
  (lexbor lxb_html_select_list_of_options)."
  [select f]
  (let [root select
        optgroup-inside-other? (fn [node]
                                 (loop [anc (.-parent node)]
                                   (cond
                                     (or (nil? anc) (identical? anc root)) false
                                     (and (not= :optgroup (.-tag anc))
                                          (identical? :html (.-ns anc))) true
                                     :else (recur (.-parent anc)))))]
    (loop [node (.-first-child select)]
      (when node
        (when (option-node? node)
          (f node))
        (let [html? (identical? :html (.-ns node))
              tag   (.-tag node)
              skip? (and html?
                         (or (contains? #{:select :datalist :hr :option} tag)
                             (and (= :optgroup tag)
                                  (optgroup-inside-other? node))))]
          (when-some [next-node (walk-next root node skip?)]
            (recur next-node)))))))

(defn- parse-long
  [s]
  (try (Long/parseLong s) (catch Exception _ nil)))

(defn selectedness-setting-algorithm!
  "lexbor lxb_html_select_selectedness_setting_algorithm: without a multiple
  attribute, no option being selected selects the first non-disabled one, and
  several selected options leave only the last."
  [select]
  (when-not (some? (dom/attr select :multiple))
    (let [state (atom {:first nil :last nil :selected 0})]
      (select-list-of-options
       select
       (fn [option]
         (when (option-selectedness? option)
           (swap! state (fn [s] (-> s (update :selected inc) (assoc :last option)))))
         (when (nil? (:first @state))
           (when-not (option-disabled? option)
             (swap! state assoc :first option)))))
      (let [{:keys [first last selected]} @state]
        (cond
          (zero? selected)
          (when (and (= 1 (display-size select)) first)
            (set-selectedness! first true))

          (>= selected 2)
          (select-list-of-options
           select
           (fn [option]
             (when (and (option-selectedness? option) (not (identical? option last)))
               (set-selectedness! option false))))))))
  nil)

(defn- find-selectedcontent
  "The first selectedcontent element in select's subtree, or nil."
  [select]
  (some #(when (selectedcontent-element? %) %) (dom/descendants select)))

(defn- enabled-selectedcontent
  "lexbor lxb_html_select_get_enabled_selectedcontent."
  [select]
  (when-not (some? (dom/attr select :multiple))
    (let [sc (find-selectedcontent select)]
      (when (and sc (not (:disabled (.-extra sc))))
        sc))))

(defn- clone-node
  "A deep copy of node (lexbor lxb_dom_node_clone(node, true))."
  [node]
  (let [copy (dom/node (.-type node))]
    (set! (.-ns copy) (.-ns node))
    (set! (.-tag copy) (.-tag node))
    (set! (.-cat copy) (.-cat node))
    (set! (.-data copy) (.-data node))
    (set! (.-extra copy) (.-extra node))
    (doseq [a (dom/attrs node)]
      (dom/append-attr! copy (dom/Attr. (.-name a) (.-value a) (.-ns a)
                                        (.-prefix a) (.-qualified a))))
    (doseq [child (dom/children node)]
      (dom/insert-child! copy (clone-node child)))
    copy))

(defn- clone-option-into!
  "lexbor lxb_html_selectedcontent_clone_option: replaces sc's children with
  deep copies of option's children."
  [sc option]
  (doseq [child (dom/children sc)]
    (dom/remove! child))
  (doseq [child (dom/children option)]
    (dom/insert-child! sc (clone-node child)))
  nil)

(defn option-popped!
  "The option left the stack of open elements: if it is selected, its select
  has an enabled selectedcontent, the selectedcontent gets a copy of its
  children (lexbor lxb_html_option_maybe_clone_to_selectedcontent)."
  [option]
  (when (option-selectedness? option)
    (when-some [select (nearest-ancestor-select option)]
      (when-some [sc (enabled-selectedcontent select)]
        (clone-option-into! sc option))))
  nil)

(defn option-inserted!
  "An option was inserted into the tree (lexbor
  lxb_html_option_element_insert_steps)."
  [option]
  (when-some [select (nearest-ancestor-select option)]
    (selectedness-setting-algorithm! select))
  nil)

(defn option-selected-attribute!
  "The selected attribute was appended to option: it is selected (lexbor
  lxb_html_option_attr_steps_change)."
  [option]
  (set-selectedness! option true)
  nil)
