(ns buzz-parse.html.serialize-test
  (:require [clojure.test :refer [deftest testing is]]
            [buzz-parse.dom :as dom]
            [buzz-parse.html.parser :as parser]
            [buzz-parse.html.serialize :as serialize]))

(defn- body [doc]
  (first (filter #(and (= :element (.-type %)) (= :body (.-tag %)))
                 (dom/descendants doc))))

(defn- element [doc tag]
  (first (filter #(and (= :element (.-type %)) (= tag (.-tag %)))
                 (dom/descendants doc))))

(deftest test-outer-html
  (testing "a document serializes as its children, doctype then html"
    (is (= "<!DOCTYPE html><html><head><title>T</title></head><body><p>Hi &amp; &lt;x&gt; &nbsp; \"q\"</p></body></html>"
           (serialize/outer-html
            (parser/parse "<!DOCTYPE html><html><head><title>T</title></head><body><p>Hi &amp; &lt;x&gt; &nbsp; \"q\"</p></body></html>")))))
  (testing "attributes are double quoted and escaped"
    (is (= "<html><head></head><body><div a=\"1\" b=\"x y\" c=\"q&amp;r\">text<br><img src=\"x\">tail</div></body></html>"
           (serialize/outer-html
            (parser/parse "<div a=1 b='x y' c=\"q&r\">text<br><img src=x>tail</div>")))))
  (testing "void elements have no end tag and never write children"
    (is (= "<html><head></head><body><br><img src=\"x\"></body></html>"
           (serialize/outer-html (parser/parse "<br><img src=x>"))))
    (is (= "<html><head></head><body><p>a<br>b</p></body></html>"
           (serialize/outer-html (parser/parse "<p>a<br>b</p>")))))
  (testing "script, style, xmp and friends keep their text unescaped"
    (is (= "<html><head><script>if (a < b && c > d) { x = \"&amp;\"; }</script><style>a > b { content: '&'; }</style></head><body></body></html>"
           (serialize/outer-html
            (parser/parse "<script>if (a < b && c > d) { x = \"&amp;\"; }</script><style>a > b { content: '&'; }</style>"))))
    (is (= "<html><head></head><body><xmp><b>&amp;</b></xmp></body></html>"
           (serialize/outer-html (parser/parse "<xmp><b>&amp;</b></xmp>")))))
  (testing "textarea text is escaped"
    (is (= "<textarea>a &lt; b &amp; c</textarea>"
           (serialize/outer-html (element (parser/parse "<textarea>a < b & c</textarea>") :textarea)))))
  (testing "template content is written between its tags"
    (is (= "<html><head><template><p>inside</p></template></head><body></body></html>"
           (serialize/outer-html (parser/parse "<template><p>inside</p></template>")))))
  (testing "foreign elements and attributes use their adjusted names"
    (is (= "<html><head></head><body><svg viewBox=\"0 0 1 1\"><linearGradient id=\"g\" gradientUnits=\"userSpaceOnUse\"><rect></rect></linearGradient></svg></body></html>"
           (serialize/outer-html
            (parser/parse "<svg viewBox='0 0 1 1'><linearGradient id=g gradientUnits='userSpaceOnUse'><rect/></linearGradient></svg>")))))
  (testing "options"
    (let [doc (parser/parse "<!DOCTYPE html><svg><rect/></svg>")]
      (is (= "<!DOCTYPE html><html><head></head><body><svg:svg><svg:rect></svg:rect></svg:svg></body></html>"
             (serialize/outer-html doc :tag-with-ns? true))))
    (let [doc (parser/parse "<html><head></head><body><p>a</p></body></html>")
          html (element doc :html)]
      (is (= "<html><head><body><p>a"
             (serialize/outer-html html :without-closing? true))))))

(deftest test-inner-html-and-text
  (let [doc (parser/parse "<!DOCTYPE html><p>  a   b  <!-- c --> <b>x</b></p>")
        p (element doc :p)
        b (body doc)]
    (testing "inner-html writes children, templates through their content"
      (is (= "<p>  a   b  <!-- c --> <b>x</b></p>" (serialize/inner-html b)))
      (is (= "<!DOCTYPE html><html><head></head><body><p>  a   b  <!-- c --> <b>x</b></p></body></html>"
             (serialize/outer-html doc)))
      (is (= "<html><head><template><p>inside</p></template></head><body></body></html>"
             (serialize/outer-html (parser/parse "<template><p>inside</p></template>")))))
    (testing "text-content concatenates descendant text"
      (is (= "  a   b   x" (dom/text-content p)))
      (is (= "  a   b   x" (serialize/text-content b))))
    (testing "write options"
      (let [sb (StringBuilder.)]
        (serialize/write-tree sb b {:skip-ws-nodes? false :skip-comment? true})
        (is (= "<body><p>  a   b   <b>x</b></p></body>" (str sb))))
      (let [sb (StringBuilder.)]
        (serialize/write-deep sb p {:pretty? true :indent "  "})
        (is (= "\"  a   b  \"\n<!-- c -->\n\" \"\n<b>\n  \"x\"\n</b>\n" (str sb))))
      (let [sb (StringBuilder.)]
        (serialize/write-tree sb (parser/parse "<!DOCTYPE html><p>x</p>")
                              {:full-doctype? true})
        (is (= "<!DOCTYPE html><html><head></head><body><p>x</p></body></html>"
               (str sb)))))))
