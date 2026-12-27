(ns buzz-parse.html.token
  "A token as the tokenizer hands it to the tree builder (lexbor's
  lxb_html_token_t and lxb_html_token_attr_t). The tokenizer reuses one Token
  and fills it in; the tree builder consumes it before the next one.

  kind is :tag, :text, :comment, :doctype, :cdata, :processing-instruction or
  :eof. Tag tokens carry the lowercase tag keyword and its HTML category mask,
  end-tag? and self-closing?, and attributes as a vector of Attr in source
  order, without duplicates. Text-like tokens carry their data and, while
  being collected, stop: the input position their text ended at; doctype tokens
  carry :name, :public and :system attributes and force-quirks?. A fake token
  (adoption agency) copies base-element's attributes instead of attrs."
  (:refer-clojure :exclude [clean]))

(deftype Attr [^:unsynchronized-mutable name
               ^:unsynchronized-mutable value])

(defn attr
  ([name] (Attr. name nil))
  ([name value] (Attr. name (or value ""))))

(deftype Token [^:unsynchronized-mutable kind
                ^:unsynchronized-mutable tag
                ^:unsynchronized-mutable cat
                ^:unsynchronized-mutable end-tag?
                ^:unsynchronized-mutable self-closing?
                ^:unsynchronized-mutable attrs
                ^:unsynchronized-mutable data
                ^:unsynchronized-mutable stop
                ^:unsynchronized-mutable nulls
                ^:unsynchronized-mutable force-quirks?
                ^:unsynchronized-mutable target
                ^:unsynchronized-mutable base-element])

(defn token [] (Token. nil nil 0 false false nil nil 0 0 false nil nil))

(defn clean!
  "Clears token for reuse (lxb_html_token_clean)."
  [token]
  (set! (.-kind token) nil)
  (set! (.-tag token) nil)
  (set! (.-cat token) 0)
  (set! (.-end-tag? token) false)
  (set! (.-self-closing? token) false)
  (set! (.-attrs token) nil)
  (set! (.-data token) nil)
  (set! (.-stop token) 0)
  (set! (.-nulls token) 0)
  (set! (.-force-quirks? token) false)
  (set! (.-target token) nil)
  (set! (.-base-element token) nil)
  token)

(defn text? [token] (identical? :text (.-kind token)))

(defn tag-token?
  [token]
  (identical? :tag (.-kind token)))

(defn attr-value
  "The value of the attribute named name on token, or nil."
  [token name]
  (loop [attrs (.-attrs token) i 0]
    (if (< i (count attrs))
      (let [a (nth attrs i)]
        (if (identical? name (.-name a))
          (.-value a)
          (recur attrs (inc i))))
      nil)))

(def ^:private kind-keys #{:text :comment :doctype :processing-instruction :eof})

(defmacro token-case
  "Like lexbor's switch over a token's tag id: dispatches on the tag keyword
  for tag tokens and on the kind keyword (:text, :comment, :doctype,
  :processing-instruction, :eof) otherwise. Each key is a keyword or a list of
  keywords; an odd trailing form is the default."
  [token & clauses]
  (let [default (when (odd? (count clauses)) (last clauses))
        pairs   (partition 2 (if default (butlast clauses) clauses))
        [tp kp] (reduce (fn [[tp kp] [ks expr]]
                          (let [ks    (if (seq? ks) ks [ks])
                                kinds (filter kind-keys ks)
                                tags  (filterv #(not (kind-keys %)) ks)]
                            [(if (seq tags)
                               (conj tp [(if (= 1 (count tags)) (first tags) (apply list tags)) expr])
                               tp)
                             (if (seq kinds)
                               (conj kp [(if (= 1 (count kinds)) (first kinds) (apply list kinds)) expr])
                               kp)]))
                        [[] []]
                        pairs)]
    `(let [t# ~token]
       (case (.-kind t#)
         :tag (case (.-tag t#) ~@(apply concat tp) ~default)
         ~@(apply concat kp)
         ~default))))
