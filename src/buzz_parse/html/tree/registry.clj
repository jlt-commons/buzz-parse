(ns buzz-parse.html.tree.registry
  "The insertion modes and how they refer to each other. A mode is a fn of
  [tree token] answering true once it has processed the token and false when
  the token must be processed again, in whatever mode is then current (lexbor's
  lxb_html_tree_insertion_mode_f). Modes live in several namespaces and call
  each other both ways, so, like the tokenizer's states, they are registered
  by keyword instead of required."
  (:refer-clojure :exclude [mode]))

(def ^:private modes (atom {}))

(defn register!
  "Registers the mode named mode. For defmode."
  [mode f]
  (swap! modes assoc mode f)
  nil)

(defmacro defmode
  "Defines an insertion mode and registers it under its name."
  [name [tree token] & body]
  `(do
     (defn ~name [~tree ~token] ~@body)
     (register! ~(keyword name) ~name)
     nil))

(defn mode
  "The fn of the insertion mode named mode; throws when it is not registered."
  [mode]
  (or (get @modes mode)
      (throw (ex-info (str "unknown insertion mode " mode) {:mode mode}))))
