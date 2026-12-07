(ns tolglow.studio.ui.file-tree-test
  (:require [cljs.test :refer [deftest is]]
            [tolglow.studio.ui.file-tree :as file-tree]))

(deftest build-nests-paths-into-folders
  (let [core {:path "src/core.clj"} ignore {:path ".gitignore"} deep {:path "src/a/b.clj"}]
    (is (= {:files {".gitignore" ignore}
            :dirs {"src" {:files {"core.clj" core}
                          :dirs {"a" {:files {"b.clj" deep}}}}}}
           (file-tree/build [core ignore deep])))))
