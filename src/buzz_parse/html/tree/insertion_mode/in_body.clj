(ns buzz-parse.html.tree.insertion-mode.in-body
  "The in body insertion mode (lexbor insertion_mode/in_body.c), the bulk of
  HTML tree construction, with the two modes that skip the newline after pre,
  listing and textarea."
  (:require [buzz-parse.dom :as dom]
            [buzz-parse.html.tag :as tag]
            [buzz-parse.html.tags :as tags]
            [buzz-parse.html.token :as token :refer [token-case]]
            [buzz-parse.html.tokenizer.base :as base]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

;; --- helpers (lexbor in_body_*.c helpers) ---------------------------------------

(defn skip-one-newline!
  "Drops a leading LF from token's text and answers the remaining text
  (lexbor lxb_html_token_data_skip_one_newline_begin)."
  [token]
  (let [s (.-data token)]
    (when (and (pos? (count s)) (= \newline (nth s 0)))
      (let [s (subs s 1)]
        (set! (.-data token) s)
        s))))

(defn in-body-text-append!
  "Inserts text the in-body way: formatting elements are reconstructed and
  non-whitespace text turns frameset-ok off (lexbor
  in_body_text_append)."
  [tree s]
  (tree/reconstruct-active-formatting! tree)
  (when (.-frameset-ok? tree)
    (when-not (tree/text-whitespace-only? s)
      (set! (.-frameset-ok? tree) false)))
  (tree/insert-character! tree s)
  nil)

(defn- text!
  [tree token]
  (let [s (if (pos? (.-nulls token))
            (tree/text-drop-nulls (.-data token))
            (.-data token))]
    (when (pos? (count s))
      (in-body-text-append! tree s)))
  true)

(defn- in-head!
  [tree token]
  (tree/run-mode! :in-head tree token))

(defn- anything-else!
  "Any other start tag: reconstruct formatting, insert (lexbor
  in_body_anything_else)."
  [tree token]
  (tree/reconstruct-active-formatting! tree)
  (tree/insert-html-element! tree token)
  true)

(defn- require-special?
  [node]
  (pos? (bit-and (.-cat node) 2)))

(defn- anything-else-closed!
  "Any other end tag: pop to the matching element if no special element
  stands above it (lexbor in_body_anything_else_closed)."
  [tree token]
  (let [tag (.-tag token)
        s (.-open-elements tree)]
    (loop [i (dec (tree/open-elements-count tree))]
      (if (neg? i)
        true
        (let [node (tree/open-elements-get tree i)]
          (cond
            (tree/html-node? node tag)
            (do (tree/generate-implied-end-tags! tree tag)
                (when-not (identical? node (tree/open-elements-current tree))
                  (tree/parse-error tree :unexpected-element-in-body token))
                (tree/open-elements-pop-until-node! tree node)
                true)

            (require-special? node)
            true

            :else (recur (dec i))))))))

;; --- start tags ------------------------------------------------------------------

(defn- html!
  "A second <html> start tag: merge its attributes into the root element
  unless a template is open."
  [tree token]
  (when (nil? (tree/open-elements-find-reverse tree :template :html))
    (let [html (tree/open-elements-first tree)]
      (tree/append-attributes! tree html token (.-ns html))))
  true)

(defn- body!
  [tree token]
  (let [node (when (> (tree/open-elements-count tree) 1)
               (tree/open-elements-get tree 1))]
    (when (and node
               (tree/html-node? node :body)
               (nil? (tree/open-elements-find-reverse tree :template :html)))
      (set! (.-frameset-ok? tree) false)
      (tree/append-attributes! tree node token (.-ns node)))
    true))

(defn- frameset!
  [tree token]
  (let [node (when (> (tree/open-elements-count tree) 1)
               (tree/open-elements-get tree 1))]
    (if (and node (tree/html-node? node :body) (.-frameset-ok? tree))
      (do (dom/remove! node)
          (let [html (tree/open-elements-get tree 0)]
            (loop []
              (when-not (identical? html (tree/open-elements-current tree))
                (tree/open-elements-pop! tree)
                (recur))))
          (tree/insert-html-element! tree token)
          (tree/set-mode! tree :in-frameset)
          true)
      true)))

(defn- eof!
  [tree token]
  (if (pos? (tree/stack-count (.-template-modes tree)))
    (tree/run-mode! :in-template tree token)
    (do (when-not (tree/check-scope-element tree)
          (tree/parse-error tree :expected-closing-tag-but-got-eof token))
        true)))

(defn- formatting-start!
  "b, big, code, em, font, i, s, small, strike, strong, tt, u (lexbor
  in_body_bcefistu)."
  [tree token]
  (tree/reconstruct-active-formatting! tree)
  (let [element (tree/insert-html-element! tree token)]
    (tree/active-formatting-push-with-check-dupl! tree element))
  true)

(defn- a!
  [tree token]
  (when-some [[_ node] (tree/active-formatting-between-last-marker tree :a)]
    (tree/adoption-agency! tree token)
    (tree/active-formatting-remove-node! tree node)
    (tree/open-elements-remove-node! tree node))
  (tree/reconstruct-active-formatting! tree)
  (let [element (tree/insert-html-element! tree token)]
    (tree/active-formatting-push-with-check-dupl! tree element))
  true)

(defn- nobr!
  [tree token]
  (tree/reconstruct-active-formatting! tree)
  (when (tree/element-in-scope tree :nobr :html tags/scope)
    (when (tree/adoption-agency! tree token)
      (anything-else-closed! tree token))
    (tree/reconstruct-active-formatting! tree))
  (let [element (tree/insert-html-element! tree token)]
    (tree/active-formatting-push-with-check-dupl! tree element))
  true)

(defn- block-start!
  "address, article, ..., p, ul: close a p in button scope, insert."
  [tree token]
  (when (tree/element-in-scope tree :p :html tags/scope-button)
    (tree/close-p-element! tree token))
  (tree/insert-html-element! tree token)
  true)

(defn- heading!
  [tree token]
  (when (tree/element-in-scope tree :p :html tags/scope-button)
    (tree/close-p-element! tree token))
  (when-some [node (tree/open-elements-current tree)]
    (when (contains? #{:h1 :h2 :h3 :h4 :h5 :h6} (.-tag node))
      (tree/open-elements-pop! tree)))
  (tree/insert-html-element! tree token)
  true)

(defn- pre-listing!
  [tree token]
  (when (tree/element-in-scope tree :p :html tags/scope-button)
    (tree/close-p-element! tree token))
  (tree/insert-html-element! tree token)
  (tree/save-mode! tree)
  (tree/set-mode! tree :in-body-skip-new-line)
  (set! (.-frameset-ok? tree) false)
  true)

(defn- form!
  [tree token]
  (let [in-template? (tree/parsing-template-contents? tree)]
    (if (and (some? (.-form tree)) (not in-template?))
      true
      (do (when (tree/element-in-scope tree :p :html tags/scope-button)
            (tree/close-p-element! tree token))
          (let [element (tree/insert-html-element! tree token)]
            (when-not in-template?
              (set! (.-form tree) element)))
          true))))

(defn- list-item-start!
  "li and dd/dt: close an open item of the same kind above the nearest block."
  [tree token]
  (set! (.-frameset-ok? tree) false)
  (let [n (tree/open-elements-count tree)
        item-tag (.-tag token)
        close-item (fn [tag]
                     (tree/generate-implied-end-tags! tree tag)
                     (when-not (tree/html-node? (tree/open-elements-current tree) tag)
                       (tree/parse-error tree :unexpected-element-in-body token))
                     (tree/open-elements-pop-until-tag! tree tag :html))]
    (loop [i (dec n)]
      (when-not (neg? i)
        (let [node (tree/open-elements-get tree i)]
          (cond
            (tree/html-node? node item-tag)
            (close-item item-tag)

            (and (not= :li item-tag) (tree/html-node? node :dd))
            (close-item :dd)

            (and (not= :li item-tag) (tree/html-node? node :dt))
            (close-item :dt)

            (and (require-special? node)
                 (not (tree/html-node? node :address))
                 (not (tree/html-node? node :div))
                 (not (tree/html-node? node :p)))
            nil

            :else (recur (dec i)))))))
  (when (tree/element-in-scope tree :p :html tags/scope-button)
    (tree/close-p-element! tree token))
  (tree/insert-html-element! tree token)
  true)

(defn- plaintext!
  [tree token]
  (when (tree/element-in-scope tree :p :html tags/scope-button)
    (tree/close-p-element! tree token))
  (tree/insert-html-element! tree token)
  (base/go! (.-tkz tree) :plaintext-before)
  true)

(defn- button!
  [tree token]
  (when (tree/element-in-scope tree :button :html tags/scope)
    (tree/generate-implied-end-tags! tree)
    (tree/open-elements-pop-until-tag! tree :button :html))
  (tree/reconstruct-active-formatting! tree)
  (tree/insert-html-element! tree token)
  (set! (.-frameset-ok? tree) false)
  true)

(defn- amo!
  "applet, marquee, object: insert, add a formatting marker."
  [tree token]
  (tree/reconstruct-active-formatting! tree)
  (tree/insert-html-element! tree token)
  (tree/active-formatting-push-marker! tree)
  (set! (.-frameset-ok? tree) false)
  true)

(defn- table!
  [tree token]
  (when-not (identical? :quirks (tree/quirks-mode tree))
    (when (tree/element-in-scope tree :p :html tags/scope-button)
      (tree/close-p-element! tree token)))
  (tree/insert-html-element! tree token)
  (set! (.-frameset-ok? tree) false)
  (tree/set-mode! tree :in-table)
  true)

(defn- a-be-i-k-w!
  "area, br, embed, img, keygen, wbr: insert and pop at once."
  [tree token]
  (tree/reconstruct-active-formatting! tree)
  (tree/insert-html-element! tree token)
  (tree/open-elements-pop! tree)
  (tree/acknowledge-self-closing tree token)
  (set! (.-frameset-ok? tree) false)
  true)

(defn- input!
  [tree token]
  (let [is-select-fragment? (and (tree/fragment? tree)
                                 (tree/html-node? (.-fragment tree) :select))]
    (if is-select-fragment?
      true
      (do (when-some [node (tree/element-in-scope tree :select :html tags/scope)]
            (tree/open-elements-pop-until-node! tree node))
          (tree/reconstruct-active-formatting! tree)
          (let [element (tree/insert-html-element! tree token)]
            (tree/open-elements-pop! tree)
            (tree/acknowledge-self-closing tree token)
            (when-not (= "hidden" (some-> (dom/attr element :type) .-value))
              (set! (.-frameset-ok? tree) false)))
          true))))

(defn- pst!
  "param, source, track: inserted and popped at once."
  [tree token]
  (tree/insert-html-element! tree token)
  (tree/open-elements-pop! tree)
  (tree/acknowledge-self-closing tree token)
  true)

(defn- hr!
  [tree token]
  (when (tree/element-in-scope tree :p :html tags/scope-button)
    (tree/close-p-element! tree token))
  (when (tree/element-in-scope tree :select :html tags/scope)
    (tree/generate-implied-end-tags! tree)
    (when (tree/option-in-scope tree)
      (tree/parse-error tree :hr-p-as-select-in-select token)))
  (tree/insert-html-element! tree token)
  (tree/open-elements-pop! tree)
  (tree/acknowledge-self-closing tree token)
  (set! (.-frameset-ok? tree) false)
  true)

(defn- textarea!
  [tree token]
  (tree/insert-html-element! tree token)
  (base/go! (.-tkz tree) :rcdata-before)
  (set! (.-tmp-tag (.-tkz tree)) :textarea)
  (set! (.-frameset-ok? tree) false)
  (tree/save-mode! tree)
  (tree/set-mode! tree :in-body-skip-new-line-textarea)
  true)

(defn- xmp!
  [tree token]
  (when (tree/element-in-scope tree :p :html tags/scope-button)
    (tree/close-p-element! tree token))
  (tree/reconstruct-active-formatting! tree)
  (set! (.-frameset-ok? tree) false)
  (tree/generic-rawtext-parsing! tree token)
  true)

(defn- select!
  [tree token]
  (let [is-select-fragment? (and (tree/fragment? tree)
                                 (tree/html-node? (.-fragment tree) :select))]
    (cond
      is-select-fragment? true

      (some? (tree/element-in-scope tree :select :html tags/scope))
      (do (tree/open-elements-pop-until-node!
           tree (tree/element-in-scope tree :select :html tags/scope))
          true)

      :else
      (do (tree/reconstruct-active-formatting! tree)
          (tree/insert-html-element! tree token)
          (set! (.-frameset-ok? tree) false)
          true))))

(defn- option!
  [tree token]
  (if (tree/element-in-scope tree :select :html tags/scope)
    (do (tree/generate-implied-end-tags! tree :optgroup)
        (when (tree/element-in-scope tree :option :html tags/scope)
          (tree/parse-error tree :option-p-as-select-in-select token)))
    (when (some-> (tree/open-elements-current tree) (tree/html-node? :option))
      (tree/open-elements-pop! tree)))
  (tree/reconstruct-active-formatting! tree)
  (tree/insert-html-element! tree token)
  true)

(defn- optgroup!
  [tree token]
  (if (tree/element-in-scope tree :select :html tags/scope)
    (do (tree/generate-implied-end-tags! tree)
        (when (tree/option-in-scope tree)
          (tree/parse-error tree :option-p-as-select-in-select token)))
    (when (some-> (tree/open-elements-current tree) (tree/html-node? :option))
      (tree/open-elements-pop! tree)))
  (tree/reconstruct-active-formatting! tree)
  (tree/insert-html-element! tree token)
  true)

(defn- ruby-child!
  "rb, rtc and rp, rt: close the ruby's implied end tags first."
  [tree token except allowed-current]
  (when (tree/element-in-scope tree :ruby :html tags/scope)
    (tree/generate-implied-end-tags! tree except))
  (let [current (tree/open-elements-current tree)]
    (when-not (some #(tree/html-node? current %) allowed-current)
      (tree/parse-error tree :unexpected-element-in-body token)))
  (tree/insert-html-element! tree token)
  true)

(defn- foreign!
  "math and svg start tags: adjusted attributes, foreign namespace."
  [tree token ns]
  (tree/reconstruct-active-formatting! tree)
  (set! (.-before-append-attr tree)
        (if (= ns :math)
          tree/adjust-attributes-mathml!
          tree/adjust-attributes-svg!))
  (tree/insert-foreign-element! tree token ns false)
  (set! (.-before-append-attr tree) nil)
  (when (.-self-closing? token)
    (tree/open-elements-pop! tree)
    (tree/acknowledge-self-closing tree token))
  true)

;; --- end tags --------------------------------------------------------------------

(defn- in-body-closed! [tree token]
  (token-case token
    :template (in-head! tree token)
    :body (if (tree/element-in-scope tree :body :html tags/scope)
            (do (tree/set-mode! tree :after-body) true)
            true)
    :html (if (tree/element-in-scope tree :body :html tags/scope)
            (do (tree/set-mode! tree :after-body) false)
            true)
    (:address :article :aside :blockquote :button :center :details :dialog :dir :div
     :dl :fieldset :figcaption :figure :footer :header :hgroup :listing :main :menu
     :nav :ol :pre :search :section :select :summary :ul)
    (if (tree/element-in-scope tree (.-tag token) :html tags/scope)
      (do (tree/generate-implied-end-tags! tree)
          (when-not (tree/html-node? (tree/open-elements-current tree) (.-tag token))
            (tree/parse-error tree :unexpected-element-in-body token))
          (tree/open-elements-pop-until-tag! tree (.-tag token) :html)
          true)
      true)
    :form (if (tree/parsing-template-contents? tree)
            (if (tree/element-in-scope tree :form :html tags/scope)
              (do (tree/generate-implied-end-tags! tree)
                  (when-not (tree/html-node? (tree/open-elements-current tree) :form)
                    (tree/parse-error tree :unexpected-element-in-body token))
                  (tree/open-elements-pop-until-tag! tree :form :html)
                  true)
              true)
            (let [node (.-form tree)]
              (set! (.-form tree) nil)
              (if (or (nil? node)
                      (nil? (tree/element-in-scope-by-node tree node tags/scope)))
                true
                (do (tree/generate-implied-end-tags! tree)
                    (when-not (identical? node (tree/open-elements-current tree))
                      (tree/parse-error tree :unexpected-element-in-body token))
                    (tree/open-elements-remove-node! tree node)
                    true))))
    :p (do (when (nil? (tree/element-in-scope tree :p :html tags/scope-button))
             (tree/insert-html-element! tree (tree/fake-tag-token :p)))
           (tree/close-p-element! tree token)
           true)
    :li (if (tree/element-in-scope tree :li :html tags/scope-list-item)
          (do (tree/generate-implied-end-tags! tree :li)
              (when-not (tree/html-node? (tree/open-elements-current tree) :li)
                (tree/parse-error tree :unexpected-element-in-body token))
              (tree/open-elements-pop-until-tag! tree :li :html)
              true)
          true)
    (:dd :dt) (if (tree/element-in-scope tree (.-tag token) :html tags/scope)
                (do (tree/generate-implied-end-tags! tree (.-tag token))
                    (when-not (tree/html-node? (tree/open-elements-current tree) (.-tag token))
                      (tree/parse-error tree :unexpected-element-in-body token))
                    (tree/open-elements-pop-until-tag! tree (.-tag token) :html)
                    true)
                true)
    (:h1 :h2 :h3 :h4 :h5 :h6)
    (if (tree/heading-in-scope tree)
      (do (tree/generate-implied-end-tags! tree)
          (when-not (tree/html-node? (tree/open-elements-current tree) (.-tag token))
            (tree/parse-error tree :unexpected-element-in-body token))
          (tree/open-elements-pop-until-h123456! tree)
          true)
      true)
    (:a :b :big :code :em :font :i :nobr :s :small :strike :strong :tt :u)
    (if (tree/adoption-agency! tree token)
      (anything-else-closed! tree token)
      true)
    (:applet :marquee :object)
    (if (tree/element-in-scope tree (.-tag token) :html tags/scope)
      (do (tree/generate-implied-end-tags! tree)
          (when-not (tree/html-node? (tree/open-elements-current tree) (.-tag token))
            (tree/parse-error tree :unexpected-element-in-body token))
          (tree/open-elements-pop-until-tag! tree (.-tag token) :html)
          (tree/active-formatting-up-to-last-marker! tree)
          true)
      true)
    :br (do (set! (.-end-tag? token) false)
            (set! (.-attrs token) nil)
            (a-be-i-k-w! tree token))
    (anything-else-closed! tree token)))

(defn- in-body-open! [tree token]
  (token-case token
    :text (text! tree token)
    :comment (do (tree/insert-comment! tree (.-data token) nil) true)
    :processing-instruction
    (do (tree/insert-processing-instruction! tree (.-target token) (.-data token) nil)
        true)
    :doctype true
    :html (html! tree token)
    (:base :basefont :bgsound :link :meta :noframes :script :style :template :title)
    (in-head! tree token)
    :body (body! tree token)
    :frameset (frameset! tree token)
    :eof (eof! tree token)
    (:address :article :aside :blockquote :center :details :dialog :dir :div :dl
     :fieldset :figcaption :figure :footer :header :hgroup :main :menu :nav :ol :p
     :search :section :summary :ul)
    (block-start! tree token)
    (:h1 :h2 :h3 :h4 :h5 :h6) (heading! tree token)
    (:pre :listing) (pre-listing! tree token)
    :form (form! tree token)
    (:li :dd :dt) (list-item-start! tree token)
    :plaintext (plaintext! tree token)
    :button (button! tree token)
    :a (a! tree token)
    (:b :big :code :em :font :i :s :small :strike :strong :tt :u)
    (formatting-start! tree token)
    :nobr (nobr! tree token)
    (:applet :marquee :object) (amo! tree token)
    :table (table! tree token)
    (:area :br :embed :img :keygen :wbr) (a-be-i-k-w! tree token)
    :input (input! tree token)
    (:param :source :track) (pst! tree token)
    :hr (hr! tree token)
    :image (do (set! (.-tag token) :img)
               (set! (.-cat token) (tag/category :img :html))
               false)
    :textarea (textarea! tree token)
    :xmp (xmp! tree token)
    :iframe (do (set! (.-frameset-ok? tree) false)
                (tree/generic-rawtext-parsing! tree token)
                true)
    :noembed (do (tree/generic-rawtext-parsing! tree token) true)
    :noscript (if (.-scripting? tree)
                (do (tree/generic-rawtext-parsing! tree token) true)
                (anything-else! tree token))
    :select (select! tree token)
    :option (option! tree token)
    :optgroup (optgroup! tree token)
    (:rb :rtc) (ruby-child! tree token nil [:ruby])
    (:rp :rt) (ruby-child! tree token :rtc [:rtc :ruby])
    :math (foreign! tree token :math)
    :svg (foreign! tree token :svg)
    (:caption :col :colgroup :frame :head :tbody :td :tfoot :th :thead :tr) true
    (anything-else! tree token)))

(defmode in-body [tree token]
  (if (and (= :tag (.-kind token)) (.-end-tag? token))
    (in-body-closed! tree token)
    (in-body-open! tree token)))

;; The modes pre/listing and textarea switch to: skip one leading newline,
;; then reprocess in the saved mode (or the text mode for textarea).
(defmode in-body-skip-new-line [tree token]
  (tree/restore-mode! tree)
  (if-not (token/text? token)
    false
    (let [s (skip-one-newline! token)]
      (boolean (and s (empty? s))))))

(defmode in-body-skip-new-line-textarea [tree token]
  (tree/set-mode! tree :text)
  (if-not (token/text? token)
    false
    (let [s (skip-one-newline! token)]
      (boolean (and s (empty? s))))))
