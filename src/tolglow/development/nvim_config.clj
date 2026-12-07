(ns tolglow.development.nvim-config
  "The operator's own Neovim init file, read for Studio's WASM Neovim \"My
  config\" key profile. One file only: plugins and their managers can't run in
  the browser, so the editor applies what it can and reports the rest."
  (:require [clojure.java.io :as io]))

(def max-bytes (* 256 1024))

(defn candidates
  "Neovim's own lookup order: $XDG_CONFIG_HOME/nvim (else ~/.config/nvim),
  init.lua before init.vim."
  [{:keys [home xdg-config-home]}]
  (let [dir (io/file (or (not-empty xdg-config-home) (str home "/.config")) "nvim")]
    [[:lua (io/file dir "init.lua")] [:vim (io/file dir "init.vim")]]))

(defn read-config
  "{:kind \"lua\"|\"vim\" :path :source} for the first init file found, or nil."
  ([] (read-config {:home (System/getProperty "user.home") :xdg-config-home (System/getenv "XDG_CONFIG_HOME")}))
  ([env]
   (some (fn [[kind ^java.io.File file]]
           (when (.isFile file)
             (when (> (.length file) max-bytes)
               (throw (ex-info (str (.getPath file) " is larger than 256 KiB") {:http/status 413})))
             {:kind (name kind) :path (.getPath file) :source (slurp file)}))
         (candidates env))))
