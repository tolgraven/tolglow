(ns tolglow.development.nvim-config-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]]
            [tolglow.development.nvim-config :as nvim-config]))

(def ^:private homes (atom []))

(defn- temp-home []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "nvim-home" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (swap! homes conj dir) dir))

(use-fixtures :each (fn [test]
                      (try (test)
                           (finally (doseq [dir @homes file (reverse (file-seq dir))] (io/delete-file file true))
                                    (reset! homes [])))))

(deftest finds-init-lua-before-init-vim-like-neovim
  (let [home (temp-home) dir (io/file home ".config" "nvim")]
    (is (nil? (nvim-config/read-config {:home (str home)})) "No config, no profile source")
    (.mkdirs dir)
    (spit (io/file dir "init.vim") "set number")
    (is (= "vim" (:kind (nvim-config/read-config {:home (str home)}))))
    (spit (io/file dir "init.lua") "vim.o.number = true")
    (is (= {:kind "lua" :source "vim.o.number = true"}
           (select-keys (nvim-config/read-config {:home (str home)}) [:kind :source])))))

(deftest xdg-config-home-wins-and-large-files-are-refused
  (let [home (temp-home) xdg (temp-home) dir (io/file xdg "nvim")]
    (.mkdirs dir)
    (spit (io/file dir "init.lua") "-- xdg")
    (is (= "-- xdg" (:source (nvim-config/read-config {:home (str home) :xdg-config-home (str xdg)}))))
    (spit (io/file dir "init.lua") (apply str (repeat (inc nvim-config/max-bytes) "x")))
    (is (thrown? clojure.lang.ExceptionInfo (nvim-config/read-config {:home (str home) :xdg-config-home (str xdg)})))))
