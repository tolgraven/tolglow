(ns tolglow.studio.ui.radius-test
  "Studio corners are straight rectangles (Joen, 2026-12-08): every sheet's
  radius is the near-zero `--radius` token, `--radius-round` for circles, or
  0. `node dev/studio/radius-snap.mjs` fixes an offender."
  (:require [cljs.test :refer [deftest is]]
            [clojure.string :as str]))

(def ^:private dir "resources/studio")

;; The Push 3 framebuffer draws the hardware display, not Studio chrome.
(def ^:private exempt #{"push-display.css"})

(def ^:private allowed
  #{"0" "inherit" "initial" "unset" "var(--radius)" "var(--radius-round)" "var(--glass-radius)" "/"})

(defn- offenders [css]
  (for [[_ prop value] (re-seq #"(border(?:-(?:top|bottom|start|end)-(?:left|right|start|end))?-radius)\s*:\s*([^;}]+)" css)
        :let [value (str/trim (str/replace value #"!important" ""))
              parts (re-seq #"var\([^)]*\)|/|[^\s/]+" value)]
        :when (some (complement allowed) parts)]
    (str prop ": " value)))

(deftest every-studio-corner-uses-the-radius-tokens
  (let [fs (js/require "fs")]
    (doseq [file (.readdirSync fs dir)
            :when (and (str/ends-with? file ".css") (not (exempt file)))
            bad (offenders (.readFileSync fs (str dir "/" file) "utf8"))]
      (is false (str file ": " bad)))))

(deftest the-radius-token-is-near-zero
  (let [tokens (.readFileSync (js/require "fs") (str dir "/tokens.css") "utf8")
        [_ rem] (re-find #"--radius:\s*([.\d]+)rem" tokens)]
    (is (some? rem) "tokens.css defines --radius in rem")
    (is (<= (js/parseFloat rem) 0.15) "at most a hairline-sized corner")))

(deftest offenders-reads-shorthand-and-longhand
  (is (= ["border-radius: .5rem"] (offenders ".a{border-radius: .5rem}")))
  (is (= ["border-start-end-radius: 1rem"] (offenders ".a{border-start-end-radius:1rem;}")))
  (is (empty? (offenders ".a{border-radius:var(--radius) var(--radius) 0 0}")))
  (is (empty? (offenders ".a{border-radius:var(--radius-round)!important}"))))
