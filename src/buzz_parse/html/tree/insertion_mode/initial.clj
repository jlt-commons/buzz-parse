(ns buzz-parse.html.tree.insertion-mode.initial
  "The initial insertion mode (lexbor insertion_mode/initial.c), including
  the doctype checks that decide the document's quirks mode."
  (:require [clojure.string :as str]
            [buzz-parse.dom :as dom]
            [buzz-parse.html.token :refer [token-case]]
            [buzz-parse.html.tree :as tree]
            [buzz-parse.html.tree.registry :refer [defmode]]))

;; Public identifiers (ASCII lowercase) whose exact value forces quirks mode.
(def ^:private quirks-public-exact
  #{"-//w3o//dtd w3 html strict 3.0//en//" "-/w3c/dtd html 4.0 transitional/en" "html"})

;; Public identifier prefixes that force quirks mode.
(def ^:private quirks-public-prefix
  ["+//silmaril//dtd html pro v0r11 19970101//"
   "-//as//dtd html 3.0 aswedit + extensions//"
   "-//advasoft ltd//dtd html 3.0 aswedit + extensions//"
   "-//ietf//dtd html 2.0 level 1//"
   "-//ietf//dtd html 2.0 level 2//"
   "-//ietf//dtd html 2.0 strict level 1//"
   "-//ietf//dtd html 2.0 strict level 2//"
   "-//ietf//dtd html 2.0 strict//"
   "-//ietf//dtd html 2.0//"
   "-//ietf//dtd html 2.1e//"
   "-//ietf//dtd html 3.0//"
   "-//ietf//dtd html 3.2 final//"
   "-//ietf//dtd html 3.2//"
   "-//ietf//dtd html 3//"
   "-//ietf//dtd html level 0//"
   "-//ietf//dtd html level 1//"
   "-//ietf//dtd html level 2//"
   "-//ietf//dtd html level 3//"
   "-//ietf//dtd html strict level 0//"
   "-//ietf//dtd html strict level 1//"
   "-//ietf//dtd html strict level 2//"
   "-//ietf//dtd html strict level 3//"
   "-//ietf//dtd html strict//"
   "-//ietf//dtd html//"
   "-//metrius//dtd metrius presentational//"
   "-//microsoft//dtd internet explorer 2.0 html strict//"
   "-//microsoft//dtd internet explorer 2.0 html//"
   "-//microsoft//dtd internet explorer 2.0 tables//"
   "-//microsoft//dtd internet explorer 3.0 html strict//"
   "-//microsoft//dtd internet explorer 3.0 html//"
   "-//microsoft//dtd internet explorer 3.0 tables//"
   "-//netscape comm. corp.//dtd html//"
   "-//netscape comm. corp.//dtd strict html//"
   "-//o'reilly and associates//dtd html 2.0//"
   "-//o'reilly and associates//dtd html extended 1.0//"
   "-//o'reilly and associates//dtd html extended relaxed 1.0//"
   "-//sq//dtd html 2.0 hotmetal + extensions//"
   "-//softquad software//dtd hotmetal pro 6.0::19990601::extensions to html 4.0//"
   "-//softquad//dtd hotmetal pro 4.0::19971010::extensions to html 4.0//"
   "-//spyglass//dtd html 2.0 extended//"
   "-//sun microsystems corp.//dtd hotjava html//"
   "-//sun microsystems corp.//dtd hotjava strict html//"
   "-//w3c//dtd html 3 1995-03-24//"
   "-//w3c//dtd html 3.2 draft//"
   "-//w3c//dtd html 3.2 final//"
   "-//w3c//dtd html 3.2//"
   "-//w3c//dtd html 3.2s draft//"
   "-//w3c//dtd html 4.0 frameset//"
   "-//w3c//dtd html 4.0 transitional//"
   "-//w3c//dtd html experimental 19960712//"
   "-//w3c//dtd html experimental 970421//"
   "-//w3c//dtd w3 html//"
   "-//w3o//dtd w3 html 3.0//"
   "-//webtechs//dtd mozilla html 2.0//"
   "-//webtechs//dtd mozilla html//"])

(def ^:private quirks-system-exact
  #{"http://www.ibm.com/data/dtd/v11/ibmxhtml1-transitional.dtd"})

;; Prefixes that force quirks mode when the public id is present and the
;; system id is not.
(def ^:private quirks-public-no-system-prefix
  ["-//w3c//dtd html 4.01 frameset//" "-//w3c//dtd html 4.01 transitional//"])

;; Prefixes that put the document in limited-quirks mode.
(def ^:private limited-quirks-public-prefix
  ["-//w3c//dtd xhtml 1.0 frameset//" "-//w3c//dtd xhtml 1.0 transitional//"])

(defn- prefix-of?
  [s prefixes]
  (some #(str/starts-with? s %) prefixes))

(defn- quirks-mode
  "The compatibility mode a doctype token and its name give the document
  (lexbor insertion_mode_initial_doctype_ckeck)."
  [token name public system]
  (cond
    (.-force-quirks? token) :quirks
    (not= "html" name) :quirks
    (and (seq public)
         (or (contains? quirks-public-exact public)
             (prefix-of? public quirks-public-prefix)))
    :quirks
    (and (seq system) (contains? quirks-system-exact system)) :quirks
    (and (seq public) (not (seq system))
         (prefix-of? public quirks-public-no-system-prefix))
    :quirks
    (seq public)
    (if (or (and (seq system) (prefix-of? public quirks-public-no-system-prefix))
            (prefix-of? public limited-quirks-public-prefix))
      :limited-quirks
      :no-quirks)
    :else :no-quirks))

(defn- doctype!
  [tree token]
  (let [doc-type (tree/create-document-type! tree token)
        {:keys [public-id system-id]} (.-extra doc-type)
        mode (quirks-mode token
                          (some-> (.-data doc-type) name)
                          (str/lower-case (or public-id ""))
                          (str/lower-case (or system-id "")))]
    (tree/set-quirks! tree mode)
    (dom/insert-child! (.-document tree) doc-type)
    true))

(defmode initial [tree token]
  (token-case token
    :comment (do (tree/insert-comment! tree (.-data token) (.-document tree)) true)
    :processing-instruction
    (do (tree/insert-processing-instruction! tree (.-target token) (.-data token)
                                             (.-document tree))
        true)
    :doctype (do (tree/set-mode! tree :before-html)
                 (doctype! tree token))
    :text
    (let [s (tree/text-skip-whitespace (.-data token))]
      (set! (.-data token) s)
      (if (empty? s)
        true
        (do (tree/set-quirks! tree :quirks)
            (tree/set-mode! tree :before-html)
            false)))
    (do (tree/set-quirks! tree :quirks)
        (tree/set-mode! tree :before-html)
        false)))
