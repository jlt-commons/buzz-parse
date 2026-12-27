(ns buzz-parse.css.selectors-test
  (:require [clojure.test :refer [deftest testing is]]
            [buzz-parse.dom :as dom]
            [buzz-parse.css.selectors :as css]
            [buzz-parse.html.parser :as parser]))

(defn- find-nodes [html selector]
  (css/find (parser/parse html) (css/parse selector)))

(defn- ids [html selector]
  (mapv #(dom/attr-value % :id) (find-nodes html selector)))

(defn- tags [html selector]
  (mapv #(.-tag %) (find-nodes html selector)))

(deftest test-parse
  (testing "valid selector lists parse"
    (is (vector? (css/parse "div.a #b[href^='x']:first-child")))
    (is (= 2 (count (css/parse "li, div")))))
  (testing "invalid selectors throw ex-info with the selector"
    (doseq [bad ["" " " "li[" "p," ",p" "p,,q" "p]" ":foo" ":lang(en)"
                 ":dir(rtl)" ":nth-col(1)" "::before" "p::before" ":is()"
                 ":not()" ":has()" "div||p" "[a=1]" ".123" "div." "> a"
                 "a >" ":nth-child(foo)" ":nth-child(2n+-1)" "/*a*/"]]
      (let [e (try (css/parse bad) nil (catch Exception e e))]
        (is (some? e) bad)
        (is (re-find #"invalid CSS selector" (str (.getMessage e))) bad)
        (is (= {:selector bad} (ex-data e)) bad))))
  (testing "forgiving functions drop invalid entries"
    (is (= 1 (count (:list (first (:simples (first (:compounds
                                                   (first (css/parse ":is(p, :bogus)"))))))))))
    (is (= ["p"] (ids "<!DOCTYPE html><div id=a><p id=p></p></div>" ":is(p, :bogus)")))
    (is (= ["p"] (ids "<!DOCTYPE html><div id=a><p id=p></p></div>" ":where(p, :bogus)")))
    (is (= ["a"] (ids "<!DOCTYPE html><div id=a><p id=p></p></div>" "div:has(p, )")))
    (is (= ["a"] (ids "<!DOCTYPE html><div id=a><p id=p></p></div>" "div:has(, p)")))))

(deftest test-basic-selectors
  (let [page "<!DOCTYPE html><ul id=\"nav\"><li class=\"a\" id=\"l1\">One</li><li class=\"b\" id=\"l2\">Two <b id=\"b2\">2</b></li></ul><p class=\"a\" id=\"p1\">Para</p>"]
    (is (= [:html :head :body :ul :li :li :b :p] (tags page "*")))
    (is (= ["l1" "l2"] (ids page "LI")))
    (is (= ["l1" "l2" "b2"] (ids page "ul *")) "descendants")
    (is (= ["l1" "p1"] (ids page ".a")))
    (is (= ["l2"] (ids page "#l2")))
    (is (= ["l1" "l2"] (ids page "li, #nav li, li.b")))
    (is (= ["b2"] (ids page "ul > li:nth-child(2) b")))
    (is (= [] (ids page "table")))
    (is (= [] (ids page ".A")))))

(deftest test-quirks-mode
  (testing "class and id comparisons are case-insensitive in quirks mode"
    (let [quirks "<div id=d class=FOO></div>"]
      (is (= ["d"] (ids quirks ".foo")))
      (is (= ["d"] (ids quirks ".FOO")))
      (is (= ["d"] (ids quirks "#D"))))
    (let [standards "<!DOCTYPE html><div id=d class=FOO></div>"]
      (is (= [] (ids standards ".foo")))
      (is (= ["d"] (ids standards ".FOO")))
      (is (= [] (ids standards "#D")))
      (is (= ["d"] (ids standards "#d"))))))

(deftest test-combinators-and-has
  (let [doc "<!DOCTYPE html><div id=a><p id=p1></p><span id=s1></span><p id=p2></p></div><div id=b></div>"]
    (is (= ["p1" "p2"] (ids doc "div > p")))
    (is (= ["s1"] (ids doc "p + span")))
    (is (= ["p2"] (ids doc "p ~ p")))
    (is (= ["p1" "p2"] (ids doc "div p")))
    (is (= ["b"] (ids doc "div + div")))
    (is (= ["a"] (ids doc "div:has(> p)")))
    (is (= ["a"] (ids doc "div:has(p)")))
    (is (= ["a"] (ids doc "div#a:has(+ div)")))
    (is (= ["a"] (ids doc "div:has(~ div)")))
    (is (= [] (ids doc "div#b:has(~ div)")))
    (is (= ["a"] (ids doc "div:has(> p, ~ div)"))))
  (let [doc "<!DOCTYPE html><div id=a><p id=p><span id=s></span></p></div>"]
    (is (= ["a"] (ids doc "div:has(> p > span)")))
    (is (= ["a"] (ids doc "div:has(p > span)")))
    (is (= ["a"] (ids doc "div:has(span)")))
    (is (= [] (ids doc "div:has(> span)")))
    (is (= ["p"] (ids doc "p:has(> span)")))))

(deftest test-attribute-selectors
  (let [doc "<!DOCTYPE html><div id=a class=\"a b\" lang=\"EN\" data-x=\"Foo\" type=\"TEXT\"></div>"]
    (is (= ["a"] (ids doc "[class]")))
    (is (= ["a"] (ids doc "[CLASS]")))
    (is (= [] (ids doc "[class=a]")) "class attribute value is one string")
    (is (= ["a"] (ids doc "[class~=a]")))
    (is (= ["a"] (ids doc "[class~=b]")))
    (is (= [] (ids doc "[class~=c]")))
    (is (= ["a"] (ids doc "[class^=a]")))
    (is (= ["a"] (ids doc "[class$=b]")))
    (is (= ["a"] (ids doc "[class*=b]")))
    (is (= ["a"] (ids doc "[class='a b']")))
    (is (= ["a"] (ids doc "[class='A B' i]")))
    (is (= [] (ids doc "[class='A B' s]")))
    (is (= ["a"] (ids doc "[lang=en]")))
    (is (= [] (ids doc "[lang=en s]")))
    (is (= [] (ids doc "[data-x=foo]")))
    (is (= ["a"] (ids doc "[data-x=foo i]")))
    (is (= ["a"] (ids doc "[type=text]")))
    (is (= ["a"] (ids doc "[type=TEXT s]")))
    (is (= [] (ids doc "[class=a i]"))))
  (testing "quoted and escaped values"
    (let [doc "<!DOCTYPE html><div id=a class=\"a b\"></div>"]
      (is (= ["a"] (ids doc "[class=\"a b\"]")))
      (is (= ["a"] (ids doc "[class=\"a b\"i]")))))
  (testing "SVG adjusted attribute names match case-insensitively"
    (let [doc "<!DOCTYPE html><svg viewBox=\"0 0 1 1\"><linearGradient id=g gradientUnits=\"u\"></linearGradient></svg>"]
      (is (= [:svg] (tags doc "[viewBox]")))
      (is (= [:svg] (tags doc "[viewbox]")))
      (is (= ["g"] (ids doc "linearGradient")))
      (is (= ["g"] (ids doc "lineargradient")))
      (is (= ["g"] (ids doc "[gradientUnits]")))
      (is (= ["g"] (ids doc "[gradientunits]"))))))

(deftest test-structural-pseudos
  (let [doc "<!DOCTYPE html><div id=d><p id=p1></p><span id=s1></span><p id=p2></p><span id=s2></span></div>"]
    (is (= ["p1"] (ids doc "p:first-child")))
    (is (= ["s2"] (ids doc "span:last-child")))
    (is (= [] (ids doc "p:last-child")))
    (is (= ["p1"] (ids doc "div > p:nth-child(1)")))
    (is (= ["p2"] (ids doc "div > p:nth-child(3)")))
    (is (= ["s1"] (ids doc "div > :nth-child(2)")))
    (is (= ["p1" "p2"] (ids doc "div > :nth-child(odd)")))
    (is (= ["s1" "s2"] (ids doc "div > :nth-child(even)")))
    (is (= ["p1" "p2"] (ids doc "div > :nth-child(2n+1)")))
    (is (= ["p1" "s1"] (ids doc "div > :nth-child(-n+2)")))
    (is (= ["s1"] (ids doc "div > :nth-last-child(3)")))
    (is (= ["p2"] (ids doc "p:nth-child(2 of p)")))
    (is (= ["p1"] (ids doc "p:nth-child(1 of p)")))
    (is (= ["p2"] (ids doc ":nth-last-child(1 of p)")))
    (is (= ["s2"] (ids doc ":nth-last-child(1 of p, span)")))
    (is (= [] (ids doc "p:nth-child(1 of span)")))
    (is (= ["p1"] (ids doc "div > p:nth-of-type(1)")))
    (is (= ["p2"] (ids doc "div > p:nth-of-type(2)")))
    (is (= ["p2"] (ids doc "div > p:nth-last-of-type(1)")))
    (is (= ["s1"] (ids doc "div > span:nth-last-of-type(2)")))
    (is (= ["p1" "s1" "p2" "s2"] (ids doc "div > :nth-child(n)"))))
  (testing "first-child counts document-type siblings under the document"
    (is (= [] (ids "<!DOCTYPE html><div id=a></div>" "html:first-child")))
    (is (= ["a"] (ids "<!DOCTYPE html><div id=a></div>" "body > :first-child")))
    (is (= [:head] (tags "<!DOCTYPE html><div id=a></div>" "html > :first-child")))))

(deftest test-empty-blank-and-state-pseudos
  (testing ":empty ignores comments, :blank also allows whitespace text"
    (let [doc "<!DOCTYPE html><div id=a></div><div id=b> </div><div id=c><!--x--></div><div id=d><span id=s></span></div><div id=e>x</div>"]
      (is (= [nil "a" "c" "s"] (ids doc ":empty")))
      (is (= [nil "a" "b" "c" "s"] (ids doc ":blank")))
      (is (= ["a" "c"] (ids doc "div:empty")))
      (is (= ["a" "b" "c"] (ids doc "div:blank")))))
  (testing "root"
    (is (= [:html] (tags "<!DOCTYPE html><p>x</p>" ":root"))))
  (testing "disabled and enabled follow lexbor's fieldset/legend rules"
    (let [doc "<!DOCTYPE html><form><fieldset disabled><legend><input id=a></legend><input id=b></fieldset><input id=d disabled><div id=e disabled></div></form>"]
      (is (= ["d"] (ids doc ":disabled")))
      (is (= ["a" "b"] (ids doc "input:enabled")))
      (is (= ["d"] (ids doc "input:disabled")))
      (is (= [] (ids doc "div:disabled"))))
    (is (= ["x"] (ids "<!DOCTYPE html><my-el id=x disabled></my-el>" ":disabled"))))
  (testing "checked"
    (let [doc "<!DOCTYPE html><input id=a type=checkbox checked><input id=b type=radio><input id=c type=radio checked><input id=d type=text checked><option id=o selected></option><input id=k type=CHECKBOX checked>"]
      (is (= ["a" "c" "o" "k"] (ids doc ":checked")))))
  (testing "read-write, read-only"
    (let [doc "<!DOCTYPE html><input id=a type=checkbox><input id=b readonly><input id=c disabled><textarea id=t></textarea><textarea id=tr readonly></textarea><div id=d></div>"]
      (is (= ["a" "t"] (ids doc ":read-write")))
      (is (= ["b" "c" "tr"] (ids doc "input:read-only, textarea:read-only")))))
  (testing "required, optional, placeholder-shown"
    (let [doc "<!DOCTYPE html><input id=r required><input id=o><input id=p placeholder=x><textarea id=t required></textarea>"]
      (is (= ["r" "t"] (ids doc ":required")))
      (is (= ["o" "p"] (ids doc ":optional")))
      (is (= ["p"] (ids doc ":placeholder-shown")))))
  (testing "link, any-link and state attributes"
    (let [doc "<!DOCTYPE html><a id=a href=x></a><link id=l href=x><map id=m href=x></map><area id=ar href=x><p id=p hover active focus></p><a id=nh></a>"]
      (is (= ["a" "l" "ar"] (ids doc ":link")))
      (is (= ["a" "m" "ar"] (ids doc ":any-link")))
      (is (= ["p"] (ids doc ":hover")))
      (is (= ["p"] (ids doc ":active")))
      (is (= ["p"] (ids doc ":focus"))))))

(deftest test-functional-pseudos
  (let [doc "<!DOCTYPE html><div id=d><p id=p class=x><span id=s></span></p><span id=sp></span></div>"]
    (is (= ["p" "s" "sp"] (ids doc ":is(p, span)")))
    (is (= ["p" "s"] (ids doc ":is(div > p, p > span)")))
    (is (= ["p" "s"] (ids doc ":where(p, p > span)")))
    (is (= ["p"] (ids doc ":current(p)")))
    (is (= ["sp"] (ids doc "#d > :not(p)")))
    (is (= [] (ids doc "#d > :not(p, span)")))
    (is (= ["p" "s" "sp"] (ids doc ":is(p, :is(span))")))
    (is (= ["d"] (ids doc "div:has(span)")))
    (is (= ["p"] (ids doc "#d :has(> span)"))))
  (testing ":lexbor-contains checks direct text children"
    (let [doc "<!DOCTYPE html><p id=p>hello <b id=b>World</b></p>"]
      (is (= ["p"] (ids doc "p:lexbor-contains(hello)")))
      (is (= [] (ids doc "b:lexbor-contains(world)")))
      (is (= [] (ids doc "p:lexbor-contains('WORLD' i)")))
      (is (= ["b"] (ids doc "b:lexbor-contains('WORLD' i)")))
      (is (= ["b"] (ids doc "b:lexbor-contains(World)"))))))

(deftest test-find-root-semantics
  (let [doc (parser/parse "<!DOCTYPE html><div id=a><p id=p></p></div>")
        html (first (filter #(and (dom/element? %) (= :html (.-tag %)))
                            (dom/descendants doc)))]
    (testing "root itself is not matched, only its descendants"
      (is (= [:head :body :div :p]
             (mapv #(.-tag %) (css/find html (css/parse "*")))))
      (is (= [] (css/find html (css/parse "html")))))
    (testing "find accepts a selector string too"
      (is (= ["p"] (mapv #(dom/attr-value % :id)
                         (css/find html "p")))))))
