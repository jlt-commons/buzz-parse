(ns buzz-parse.html.parser-test
  (:require [clojure.test :refer [deftest testing is]]
            [buzz-parse.html :as html]))

(deftest test-parse-fragment-quirks-mode
  (testing "fragment parsing uses the context document's quirks mode"
    (is (= [{:tag :p :attrs nil
             :content [{:tag :table :attrs nil :content nil}]}]
           (html/parse-fragment "<p><table></table>"))))
  (testing "fragment end does not pop open elements, so option pop callbacks
            that clone into selectedcontent do not run"
    (is (= [{:tag :select :attrs nil
             :content [{:tag :button :attrs nil
                        :content [{:tag :selectedcontent :attrs nil
                                   :content nil}]}
                       {:tag :option :attrs nil :content ["X"]}]}]
           (html/parse-fragment
            "<select><button><selectedcontent></button><option>X"))))
  (testing "document parsing does run the pop callbacks"
    (is (= ["X"]
           (-> (html/parse-string
                "<!DOCTYPE html><select><button><selectedcontent></button><option>X")
               :content second :content first :content first :content first
               :content)))))

(deftest test-template-and-foreign-content
  (testing "nested template content is walked"
    (is (= [{:tag :template :attrs nil
             :content [{:tag :p :attrs nil :content ["inside"]}
                       {:tag :template :attrs nil
                        :content [{:tag :b :attrs nil :content ["nested"]}]}]}]
           (html/parse-fragment
            "<template><p>inside</p><template><b>nested</b></template></template>"))))
  (testing "SVG attributes use adjusted qualified names"
    (let [[svg] (html/parse-fragment
                 "<svg viewBox=\"0 0 1 1\"><a xlink:href=\"u\" xml:lang=\"en\">x</a></svg>")
          [a] (:content svg)]
      (is (= {:viewBox "0 0 1 1"} (:attrs svg)))
      (is (= {:xlink:href "u" :xml:lang "en"} (:attrs a))))))
