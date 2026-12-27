;; Regenerates the data namespaces under src/buzz_parse from lexbor's tables:
;;
;;   jolt dev/generate.clj /path/to/lexbor
;;
;; lexbor is Apache 2.0; these tables are copied from its generated headers.
;; The output is committed, so a checkout is only needed to regenerate.
(ns buzz-parse.dev.generate
  "Reads lexbor's tag/res.h, html/tag_res.h, html/tree_res.h and
  html/tokenizer/res.h and writes the equivalent Clojure data."
  (:require [clojure.string :as str]
            [clojure.java.io :as io]))

(def ^:private cat-names
  {"LXB_HTML_TAG_CATEGORY__UNDEF"          0
   "LXB_HTML_TAG_CATEGORY_ORDINARY"        1
   "LXB_HTML_TAG_CATEGORY_SPECIAL"         2
   "LXB_HTML_TAG_CATEGORY_FORMATTING"      4
   "LXB_HTML_TAG_CATEGORY_SCOPE"           8
   "LXB_HTML_TAG_CATEGORY_SCOPE_LIST_ITEM" 16
   "LXB_HTML_TAG_CATEGORY_SCOPE_BUTTON"    32
   "LXB_HTML_TAG_CATEGORY_SCOPE_TABLE"     64})

;; column order of the category rows, from ns/const.h
(def ^:private ns-order ["undef" "any" "html" "math" "svg" "xlink" "xml" "xmlns"])

(defn- slurp-src [lexbor & parts]
  (slurp (io/file lexbor "source/lexbor" (str/join "/" parts))))

(defn- table-body
  "The initializer of the C array declared at `decl` in src, up to its `};`."
  [src decl]
  (let [start (str/index-of src decl)
        open  (str/index-of src "{" start)]
    (subs src (inc open) (str/index-of src "};" open))))

(defn- tagged-blocks
  "The blocks of an initializer preceded by a /* LXB_TAG_X */ comment:
  ([block tag-id] ...)."
  [body]
  (map (fn [[_ id block]] [block id])
       (re-seq #"/\*\s*(LXB_TAG_[A-Z_0-9]+)\s*\*/\s*(\{[^}]*\})" body)))

(defn- tag-names [lexbor]
  ;; {{.u.short_str = "a", .length = 1, .next = NULL}, LXB_TAG_A, 1, true},
  (let [src (table-body (slurp-src lexbor "tag" "res.h") "lxb_tag_res_data_default")]
    (into {}
          (for [[_ short lname id] (re-seq #"\{\{\.u\.(?:short_str = \"([^\"]*)\"|long_str = \(lxb_char_t \*\) \"([^\"]*)\"), \.length = \d+, \.next = NULL\}, (LXB_TAG_[A-Z_0-9]+)," src)]
            [id (or short lname)]))))

(defn- mask
  [expr]
  (->> (str/split expr #"\|")
       (reduce (fn [m part]
                 (let [part (str/trim part)]
                   (if (str/blank? part)
                     m
                     (if-let [c (cat-names part)]
                       (bit-or m c)
                       (throw (ex-info "unknown category" {:part part}))))))
               0)))

(defn- tag-categories [lexbor]
  (let [body (table-body (slurp-src lexbor "html" "tag_res.h") "lxb_html_tag_res_cats")
        tags (tag-names lexbor)
        row  (fn [block] (mapv mask (str/split (str/replace block #"[{}]" "") #",\s*")))]
    (into {}
          (keep (fn [[block id]]
                  (let [name (get tags id)
                        r    (row block)]
                    (when (nil? name)
                      (throw (ex-info (str "no name for " id) {})))
                    (when (and (re-matches #"[a-z][a-z0-9-]*" name) (= (count r) 8))
                      [(keyword name) (zipmap (map keyword ns-order) r)])))
                (tagged-blocks body)))))

(defn- fixname-svg [lexbor]
  (let [body (table-body (slurp-src lexbor "html" "tag_res.h") "lxb_html_tag_res_fixname_svg")
        tags (tag-names lexbor)]
    (into {}
          (for [[block id] (tagged-blocks body)
                :when (str/includes? block "\"")
                :let [to (second (re-find #"\{(?:\(const lxb_char_t \*\) )?\"([^\"]+)\", \d+\}" block))]]
            [(keyword (tags id)) (keyword to)]))))

(defn- attr-adjust
  "The rows of one of lexbor's attribute adjustment tables, each as a map from
  keys to the row's cells, unquoted; an :ns cell becomes a keyword."
  [lexbor decl keys]
  (let [body (table-body (slurp-src lexbor "html" "tree_res.h") decl)]
    (vec (for [[_ row] (re-seq #"\{([^}]*)\}" body)
               :let [cells (->> (str/split row #",\s*")
                                (map #(str/replace (str/trim %) "\"" "")))]]
           (zipmap keys (map (fn [k c] (if (= k :ns) (keyword (str/lower-case (subs c 7))) c))
                             keys cells))))))

(defn- unescape-utf8
  "The string a C literal of UTF-8 bytes stands for: \"\\xe2\\x88\\xa0\" is ∠. A C
  hex escape runs to the last hex digit, so \"\\xa\" is one byte."
  [s]
  (let [n       (count s)
        hex?    (fn [k] (and (< k n)
                             (let [c (int (nth s k))]
                               (or (<= 48 c 57) (<= 97 c 102) (<= 65 c 70)))))
        hex     (fn [k] (Long/parseLong (subs s k (inc k)) 16))
        byte-at (fn [i] (if (hex? (+ i 3))
                          (+ (* 16 (hex (+ i 2))) (hex (+ i 3)))
                          (hex (+ i 2))))]
    (loop [i 0
           out (StringBuilder.)]
      (if (>= i n)
        (.toString out)
        (if (and (= (.charAt s i) \\) (< (+ i 2) n) (= (.charAt s (inc i)) \x))
          (let [b (byte-at i)]
            (if (zero? (bit-and b 0x80))
              (recur (+ i (if (hex? (+ i 3)) 4 3)) (.append out (char b)))
              (let [need (cond (= (bit-and b 0xE0) 0xC0) 2
                               (= (bit-and b 0xF0) 0xE0) 3
                               :else 4)
                    cp   (reduce (fn [cp k]
                                   (bit-or (bit-shift-left cp 6)
                                           (bit-and (byte-at (+ i (* 4 k))) 0x3F)))
                                 (bit-and b (case need 2 0x1F 3 0x0F 0x07))
                                 (range 1 need))]
                (recur (+ i (* 4 need)) (.append out (char cp))))))
          (recur (inc i) (.append out (.charAt s i))))))))

(defn- entities [lexbor]
  (let [src (slurp-src lexbor "html" "tokenizer" "res.h")]
    (vec (for [[_ key value _ left right next]
               (re-seq #"\{0x([0-9a-f]+), \"((?:[^\"\\]|\\.)*)\", (\d+), (\d+), (\d+), (\d+)\}" src)]
           [(Long/parseLong key 16) (unescape-utf8 value)
            (Long/parseLong left) (Long/parseLong right) (Long/parseLong next)]))))

(defn- emit-ns [path ns-name doc body]
  (spit path (format "(ns %s\n  \"%s\")\n\n%s" ns-name doc body)))

(defn -main [lexbor & _]
  (let [cats      (tag-categories lexbor)
        fix       (fixname-svg lexbor)
        svg-attrs (attr-adjust lexbor "lxb_html_tree_res_attr_adjust_svg_map" [:from :to])
        foreign   (attr-adjust lexbor "lxb_html_tree_res_attr_adjust_foreign_map" [:name :prefix :local-name :name-len :prefix-len :ns])
        ent       (entities lexbor)
        kw        #(str ":" (if (keyword? %) (name %) %))]

    (emit-ns "src/buzz_parse/html/tags.clj" 'buzz-parse.html.tags
             (str "Tag data copied from lexbor's html/tag_res.h and html/tree_res.h (Apache 2.0)\n"
                  "  by dev/generate.clj. A tag's category is a bit mask: ordinary, special,\n"
                  "  formatting and the scope kinds, per namespace.")
             (str
              "(def ordinary 1)\n(def special 2)\n(def formatting 4)\n(def scope 8)\n"
              "(def scope-list-item 16)\n(def scope-button 32)\n(def scope-table 64)\n\n"
              (str/join
               (for [ns ["html" "svg" "math"]]
                 (format "(def %s-categories\n  {%s})\n\n" ns
                         (str/join " " (for [[tag m] (sort-by key cats)
                                             :when (pos? (m (keyword ns)))]
                                         (format "%s %d" (kw tag) (m (keyword ns))))))))
              "(def void\n  #{:area :base :br :col :embed :hr :img :input :link :meta\n"
              "    :source :track :wbr})\n\n"
              "(def fixname-svg\n  {" (str/join " " (for [[k v] (sort-by key fix)] (format "%s %s" (kw k) (kw v)))) "})\n\n"
              "(def adjust-svg-attributes\n  {" (str/join "\n   " (for [{:keys [from to]} svg-attrs] (format "%s %s" (kw from) (kw to)))) "})\n\n"
              "(def adjust-foreign-attributes\n  {" (str/join "\n   " (for [{:keys [name prefix local-name ns]} foreign]
                                                                    (format "%s {:prefix %s :local %s :ns %s}" (kw name) (pr-str prefix) (kw local-name) (kw ns)))) "})\n"))

    (emit-ns "src/buzz_parse/html/entities.clj" 'buzz-parse.html.entities
             (str "Named character references as a search tree, copied from lexbor's\n"
                  "  html/tokenizer/res.h (Apache 2.0) by dev/generate.clj. Node i has a key,\n"
                  "  (entity-keys i); (entity-left i) and (entity-right i) lead to the siblings\n"
                  "  with a smaller and a larger key, (entity-next i) to the subtree for the\n"
                  "  following character and (entity-values i) to the decoded text when a name\n"
                  "  ends at i. Node 0 ends a walk\n"
                  "  and node 1 is the root.")
             (format "(def entity-keys\n  %s)\n\n(def entity-left\n  %s)\n\n(def entity-right\n  %s)\n\n(def entity-next\n  %s)\n\n(def entity-values\n  %s)\n"
                     (vec (map first ent)) (vec (map #(nth % 2) ent)) (vec (map #(nth % 3) ent))
                     (vec (map #(nth % 4) ent)) (vec (map second ent))))
    (println "tags:" (count cats) "svg fixes:" (count fix) "svg attrs:" (count svg-attrs)
             "foreign attrs:" (count foreign) "entities:" (count ent))))

(when (seq *command-line-args*)
  (apply -main *command-line-args*))
