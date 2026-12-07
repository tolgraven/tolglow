(ns tolglow.build-manifest
  "Read the paired Afterglow project's dependencies without running its plugins.
  The pin is the checkouts/afterglow submodule. AFTERGLOW_ROOT selects another
  tree (an Afterglow worktree, a profiling baseline); ../afterglow remains the
  fallback that the app's owned workspaces provide beside each Tolglow worktree."
  (:require [clojure.java.io :as io]))

(def submodule "checkouts/afterglow")

(defn- project-root? [path]
  (.isFile (io/file path "project.clj")))

(defn fork-path []
  (.getCanonicalPath
   (io/file (or (not-empty (System/getenv "AFTERGLOW_ROOT"))
                (first (filter project-root? [submodule "../afterglow"]))
                (throw (ex-info (str "Afterglow sources are missing. Run `git submodule update --init` "
                                     "or set AFTERGLOW_ROOT to an Afterglow checkout.")
                                {:submodule submodule}))))))

(defn paired-project [root]
  (let [path (io/file (fork-path))
        fork (if (.isAbsolute path) path (io/file root path))
        file (io/file fork "project.clj")]
    (with-open [reader (java.io.PushbackReader. (io/reader file))]
      (let [form (binding [*read-eval* false] (read reader))]
        (when-not (= 'defproject (first form))
          (throw (ex-info "Expected the paired Afterglow Leiningen project" {:file (str file)})))
        (apply hash-map (drop 3 form))))))

(defn dependencies [app-deps]
  (let [dep-key (fn [[lib]] (if (namespace lib) lib (symbol (name lib) (name lib))))]
    (->> (concat (:dependencies (paired-project ".")) app-deps)
         (reduce #(assoc %1 (dep-key %2) %2) (sorted-map))
         vals vec)))

(defn fork-source [path] (str (io/file (fork-path) path)))
