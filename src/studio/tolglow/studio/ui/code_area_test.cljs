(ns tolglow.studio.ui.code-area-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [tolglow.studio.ui.code-area :as code-area]))

(deftest known-languages-get-token-markup-and-the-rest-stays-escaped-text
  (let [html (code-area/highlight-html "(defn f [x] \"s\") ; c" "clojure")]
    (is (str/includes? html "hljs-string"))
    (is (str/includes? html "hljs-comment")))
  (is (str/includes? (code-area/highlight-html "{:a 1}" "edn") "hljs-"))
  (is (= "&lt;b&gt; &amp; x" (code-area/highlight-html "<b> & x" "text")))
  (is (= "&lt;b&gt;" (code-area/highlight-html "<b>" nil)))
  (let [long (apply str (repeat (inc code-area/max-highlighted) "x"))]
    (is (= long (code-area/highlight-html long "clojure")))))
