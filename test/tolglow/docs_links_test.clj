(ns tolglow.docs-links-test
  "Relative links in the repository's Markdown must name a file inside this
  repository. A link into a sibling checkout (../afterglow/...) only resolves
  in one workspace layout and is broken on GitHub; link it by URL instead."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private skipped-dirs
  #{".git" "checkouts" "node_modules" "target" "build" ".shadow-cljs" ".cpcache"})

(defn- markdown-files [^java.io.File dir]
  (mapcat (fn [^java.io.File f]
            (cond
              (.isDirectory f) (when-not (skipped-dirs (.getName f)) (markdown-files f))
              (str/ends-with? (.getName f) ".md") [f]))
          (.listFiles dir)))

(defn- link-targets
  "Relative link targets of inline Markdown links outside fenced code."
  [text]
  (let [prose (str/replace text #"(?s)```.*?```" "")]
    (for [[_ target] (re-seq #"\]\(<?([^)\s>]+)>?(?:\s+\"[^\"]*\")?\)" prose)
          :when (not (re-find #"^(?:[a-zA-Z][a-zA-Z0-9+.-]*:|#)" target))
          :let [path (first (str/split target #"#" 2))]
          :when (seq path)]
      target)))

(defn- broken-links [^java.io.File root]
  (let [root-path (.toPath (.getCanonicalFile root))]
    (for [^java.io.File md (markdown-files root)
          target (link-targets (slurp md))
          :let [path (java.net.URLDecoder/decode ^String (first (str/split target #"#" 2)) "UTF-8")
                resolved (.normalize (.resolve (.toPath (.getParentFile (.getCanonicalFile md))) ^String path))
                reason (cond
                         (not (.startsWith resolved root-path)) "leaves the repository"
                         (not (.exists (.toFile resolved))) "names a missing file")]
          :when reason]
      (str (.relativize root-path (.toPath (.getCanonicalFile md))) ": " target " " reason))))

(deftest link-scanner-sees-relative-links-only
  (is (= ["a.md" "../b/c.md#x" "d%20e.md"]
         (vec (link-targets (str "[a](a.md) [b](../b/c.md#x) [u](https://x.org/y.md) [h](#here) "
                                 "[m](mailto:x@y.z) [s](d%20e.md \"title\")\n```\n[no](code.md)\n```")))))
  (testing "a link into a sibling checkout is reported"
    (let [dir (.toFile (java.nio.file.Files/createTempDirectory "docs-links" (make-array java.nio.file.attribute.FileAttribute 0)))
          repo (doto (io/file dir "repo") (.mkdirs))]
      (try
        (spit (io/file repo "README.md") "[ok](README.md) [sibling](../other/x.md) [gone](missing.md)")
        (spit (doto (io/file dir "other" "x.md") (-> .getParentFile .mkdirs)) "")
        (is (= #{"README.md: ../other/x.md leaves the repository" "README.md: missing.md names a missing file"}
               (set (broken-links repo))))
        (finally
          (doseq [^java.io.File f (reverse (file-seq dir))] (.delete f)))))))

(deftest repository-markdown-links-resolve-inside-the-repository
  (is (empty? (broken-links (io/file "."))) "Fix or replace these links (use a GitHub URL for another repository)"))
