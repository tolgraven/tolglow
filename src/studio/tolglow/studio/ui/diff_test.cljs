(ns tolglow.studio.ui.diff-test
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [tolglow.studio.ui.diff :as diff]))

(def sample
  (str/join "\n"
            ["diff --git a/src/core.clj b/src/core.clj"
             "index 1111111..2222222 100644"
             "--- a/src/core.clj"
             "+++ b/src/core.clj"
             "@@ -1,3 +1,4 @@"
             " (ns fixture.core)"
             "-(def value 1)"
             "+(def value 2)"
             "+(def brightness 0.5)"
             " "
             "\\ No newline at end of file"
             "diff --git a/new.txt b/new.txt"
             "new file mode 100644"
             "--- /dev/null"
             "+++ b/new.txt"
             "@@ -0,0 +1 @@"
             "+hello"
             "diff --git a/old.txt b/old.txt"
             "deleted file mode 100644"
             "--- a/old.txt"
             "+++ /dev/null"
             "@@ -1 +0,0 @@"
             "-bye"
             "diff --git a/img.png b/img.png"
             "Binary files a/img.png and b/img.png differ"]))

(deftest parse-splits-files-and-numbers-lines
  (let [[core added deleted binary] (diff/parse sample)]
    (testing "a modified file keeps both paths, counts and line numbers"
      (is (= ["src/core.clj" "src/core.clj" :modified] [(:old core) (:new core) (:status core)]))
      (is (= [2 1] [(:added core) (:removed core)]))
      (is (= [[:context 1 1] [:del 2 nil] [:add nil 2] [:add nil 3] [:context 3 4] [:meta nil nil]]
             (map (juxt :kind :old :new) (-> core :hunks first :lines))))
      (is (= "(def brightness 0.5)" (-> core :hunks first :lines (nth 3) :text))))
    (testing "added, deleted and binary files"
      (is (= [nil "new.txt" :added 1] [(:old added) (:new added) (:status added) (:added added)]))
      (is (= ["old.txt" nil :deleted 1] [(:old deleted) (:new deleted) (:status deleted) (:removed deleted)]))
      (is (:binary? binary))
      (is (empty? (:hunks binary))))))

(deftest parse-handles-renames-and-empty-input
  (is (= [] (diff/parse nil)))
  (is (= [] (diff/parse "")))
  (let [[file] (diff/parse "diff --git a/a.clj b/b.clj\nsimilarity index 100%\nrename from a.clj\nrename to b.clj")]
    (is (= ["a.clj" "b.clj" :renamed] [(:old file) (:new file) (:status file)]))))

(deftest quoted-paths-decode
  (is (= "café" (diff/unquote-path "\"caf\\303\\251\"")))
  (is (= "a\tb \"c\"" (diff/unquote-path "\"a\\tb \\\"c\\\"\"")))
  (is (= "plain/path" (diff/unquote-path "plain/path")))
  (let [[file] (diff/parse (str/join "\n" ["diff --git \"a/caf\\303\\251.bin\" \"b/caf\\303\\251.bin\""
                                           "index 1..2 100644"
                                           "Binary files \"a/caf\\303\\251.bin\" and \"b/caf\\303\\251.bin\" differ"]))]
    (is (= ["café.bin" "café.bin"] [(:old file) (:new file)]))
    (is (:binary? file)))
  (testing "a path containing \" b/\" splits at the first separator only until ---/+++ correct it"
    (let [[file] (diff/parse "diff --git a/x b/y b/x b/y\nold mode 100644\nnew mode 100755")]
      (is (string? (:new file))))))
