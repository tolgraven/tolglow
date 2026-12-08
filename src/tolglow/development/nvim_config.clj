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

(defn- read-bounded
  "The file's text, or a 413 once it passes max-bytes. Reads at most
  max-bytes + 1, so a file that grows after the size check can't exceed it."
  [^java.io.File file]
  (let [too-large #(ex-info (str (.getPath file) " is larger than 256 KiB") {:http/status 413})]
    (when (> (.length file) max-bytes) (throw (too-large)))
    (with-open [in (io/input-stream file)]
      (let [bytes (.readNBytes in (inc max-bytes))]
        (when (> (alength bytes) max-bytes) (throw (too-large)))
        (String. bytes java.nio.charset.StandardCharsets/UTF_8)))))

(defn read-config
  "{:kind \"lua\"|\"vim\" :path :source} for the first init file found, or nil."
  ([] (read-config {:home (System/getProperty "user.home") :xdg-config-home (System/getenv "XDG_CONFIG_HOME")}))
  ([env]
   (some (fn [[kind ^java.io.File file]]
           (when (.isFile file)
             {:kind (name kind) :path (.getPath file) :source (read-bounded file)}))
         (candidates env))))
