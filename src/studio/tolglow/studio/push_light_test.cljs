(ns tolglow.studio.push-light-test
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [tolglow.surface.css-animation :as css]
            [tolglow.studio.push-light :as light]))

(def controllers
  {:button-animations {:push-3 {:play "1beat linear infinite tolglow-blink"
                                "record" "2bars ease-in-out infinite glow"}}
   :animation-css "@keyframes glow { 0% { color: #000 } 50% { color: #ff0000 } 100% { color: #000 } }"})

(deftest reads-and-writes-stored-settings
  (let [m (light/stored controllers)]
    (is (= #{:play :record} (set (keys (:animations m)))) "Text button keys become keywords")
    (is (= :blink (light/preset-of m :play)))
    (is (= :custom (light/preset-of m :record)))
    (is (= :off (light/preset-of m :mute)))
    (let [{:keys [button-animations animation-css]} (light/payload m)]
      (is (= {:play "1beat linear infinite tolglow-blink"
              :record "2bars ease-in-out infinite glow"}
             (:push-3 button-animations))
          "Beats and bars stay musical")
      (is (= ["glow"] (keys (css/parse-keyframes animation-css))) "Built-in keyframes aren't stored")
      (is (= (light/payload m) (light/payload (light/stored (light/payload m)))) "Round trip"))))

(deftest presets-and-forking
  (let [m (light/stored controllers)
        pulsed (light/set-preset m :mute :pulse)]
    (is (= "tolglow-pulse" (get-in pulsed [:animations :mute :name])))
    (is (nil? (get-in (light/set-preset pulsed :mute :off) [:animations :mute])))
    (testing "Editing a built-in animation copies its keyframes to the button"
      (let [edited (light/set-stop-color pulsed :mute 1 [0 255 0])]
        (is (= "push-mute" (get-in edited [:animations :mute :name])))
        (is (= [0 255 0 1] (get-in edited [:keyframes "push-mute" 1 :props :color])))
        (is (= (get css/built-in "tolglow-pulse") (get-in edited [:keyframes "tolglow-pulse"])) "The built-in stays as it was")))
    (testing "Shared keyframes fork too"
      (let [shared (assoc-in m [:animations :mute] (assoc (get-in m [:animations :record]) :name "glow"))
            edited (light/delete-stop shared :mute 1)]
        (is (= 3 (count (get-in edited [:keyframes "glow"]))) "The other button keeps its keyframes")
        (is (= 2 (count (light/frames edited :mute))))))
    (is (= "push-new-1" (get-in (light/set-preset m :new-1 :custom) [:animations :new-1 :name]))
        "Custom on a dark button starts from its own copy of Pulse")))

(deftest stops
  (let [m (light/stored controllers)
        added (light/add-stop m :record 0.25)
        fs (light/frames added :record)]
    (is (= [0 0.25 0.5 1] (mapv :offset fs)))
    (is (< 120 (first (get-in (nth fs 1) [:props :color])) 135) "A new stop takes the colour shown there")
    (is (= added (light/add-stop added :record 0.252)) "No second stop within half a percent")
    (is (= 0.499 (:offset (nth (light/frames (light/move-stop added :record 1 0.9) :record) 1))) "Kept before its neighbour")
    (is (= 1 (light/stop-at added :record 0.25)))
    (is (= 1 (count (light/frames (-> m (light/delete-stop :record 0) (light/delete-stop :record 0) (light/delete-stop :record 0)) :record)))
        "The last stop stays")
    (let [stepped (light/set-stop-timing m :record 0 {:type :steps :count 2 :position :jump-end})]
      (is (= :steps (light/easing-of (:timing (first (light/frames stepped :record))))))
      (is (= {:type :steps :count 2 :position :jump-end} (:timing (nth (light/frames (light/add-stop stepped :record 0.2) :record) 1)))
          "A split segment keeps its timing on both halves"))))

(deftest css-text-both-ways
  (let [m (light/stored controllers)
        text (light/css-text m :record)]
    (is (str/starts-with? text "animation: 2bars ease-in-out"))
    (is (= (light/payload m) (light/payload (:model (light/apply-css-text m :record text)))) "Round trip")
    (let [{edited :model} (light/apply-css-text m :record "animation: 1beat steps(2) infinite flash;\n@keyframes flash { from { color: white } to { color: blue } }")]
      (is (= "flash" (get-in edited [:animations :record :name])))
      (is (= {:beats 1} (get-in edited [:animations :record :duration]))))
    (is (:error (light/apply-css-text m :record "color: red")))
    (is (:error (light/apply-css-text m :record "animation: 1s missing;")))
    (is (:error (light/apply-css-text m :record "animation: 1s tolglow-blink; @keyframes tolglow-blink { to { color: red } }"))
        "Built-in names can't be redefined")))

(deftest preview-and-strip
  (let [m (light/stored controllers)
        preview (light/preview-css m 120 4)]
    (is (str/includes? preview ".push-mirror__key[data-button=\"record\"] { animation: 4s ease-in-out 0s infinite"))
    (is (str/includes? preview "--key-color: rgb(255, 0, 0)"))
    (is (str/includes? (light/preview-css (light/set-preset (light/stored nil) :play :custom) nil nil)
                       ".push-mirror__key[data-button=\"play\"] { animation: 1s ease-in-out 0s infinite")
        "A new custom light previews before any save, at 120 BPM without a tempo")
    (is (not (str/includes? (light/preview-css (assoc-in m [:animations (keyword "x\"]{")] (get-in m [:animations :play])) 120 4) "x\""))
        "Odd button names never reach a selector")
    (is (= [] (light/beat-ticks (get-in m [:animations :play]) 4)) "One beat: no inner ticks")
    (is (= [0.25 0.5 0.75] (light/beat-ticks {:duration {:beats 4}} 4)))
    (is (= 7 (count (light/beat-ticks (get-in m [:animations :record]) 4))) "2 bars of 4")
    (is (str/starts-with? (light/strip-background (get-in m [:animations :play]) (light/frames m :play))
                          "linear-gradient(to right, rgb(255, 42, 26) 0% "))
    (is (= "#ff2a1a" (light/hex [255 42 26])))
    (is (= [255 42 26] (light/parse-hex "#ff2a1a")))))

(deftest review-fixes
  (let [m (light/stored controllers)
        pulsed (light/set-preset m :mute :pulse)]
    (is (identical? pulsed (light/move-stop pulsed :mute 1 0.5)) "A move to where the stop is changes nothing, so no fork")
    (is (= "tolglow-pulse" (get-in (light/delete-stop (light/set-preset m :new :pulse) :new 9) [:animations :new :name]))
        "An out-of-range stop changes nothing")
    (testing "a name another button uses is never edited in place"
      (let [shared (assoc-in m [:animations :mute] (assoc (get-in m [:animations :record]) :name "push-play"))
            shared (assoc-in shared [:keyframes "push-play"] (light/frames m :record))
            shared (assoc-in shared [:animations :play :name] "push-play")
            edited (light/delete-stop shared :play 1)]
        (is (= "push-play-2" (get-in edited [:animations :play :name])))
        (is (= 3 (count (light/frames edited :mute))))))
    (is (= ##Inf (get-in (light/set-field m :record :iterations 2) [:animations :record :iterations])) "Bars length: forever")
    (is (= 2 (get-in (light/set-field (light/set-field m :record :duration {:ms 500}) :record :iterations 2) [:animations :record :iterations]))
        "A clock length may repeat a count")
    (testing "the colour property the keyframes use"
      (let [bg (light/stored {:button-animations {:push-3 {:play "1s infinite bg"}}
                              :animation-css "@keyframes bg { from { background: red; opacity: .5 } to { background: blue } }"})
            edited (light/set-stop-color bg :play 0 [0 255 0])]
        (is (= [0 255 0 1] (get-in (light/frames edited :play) [0 :props :background-color])))
        (is (= 0.5 (get-in (light/frames edited :play) [0 :props :opacity])) "Opacity kept")))
    (is (str/includes? (light/preview-css (light/stored {:button-animations {:push-3 {:play "1s infinite mid"}}
                                                         :animation-css "@keyframes mid { 25% { color: red } 75% { color: blue } }"}) 120 4)
                       "0% { --key-color: rgb(255, 0, 0); }")
        "The preview holds the first stop's colour before it, as the Push does")
    (is (:error (light/apply-css-text m :record "animation: 1s x; @keyframes x {}")))
    (is (:error (light/apply-css-text m :record "animation: 2beats 2 glow;")) "Beats with a finite count")
    (let [overridden (light/stored {:button-animations {:push-3 {:play "1s infinite tolglow-pulse"}}
                                    :animation-css "@keyframes tolglow-pulse { to { color: red } }"})]
      (is (re-find #"tolglow-pulse" (:animation-css (light/payload overridden))) "A show's own built-in override survives a save"))))

(deftest draft-view
  (let [saved (light/stored controllers)
        edited (light/set-preset saved :mute :pulse)
        base (light/payload saved)
        local {:draft edited :base base :epoch 7}]
    (is (= {:model saved :draft? false :dirty? false :conflict? false} (light/view nil saved 7 0)))
    (is (= [edited true true false] ((juxt :model :draft? :dirty? :conflict?) (light/view local saved 7 0))))
    (is (= saved (:model (light/view local saved 8 0))) "Another epoch drops the draft")
    (let [moved (light/set-preset saved :new :blink)]
      (is (:conflict? (light/view local moved 7 0)) "Stored lights changed under the edits"))
    (let [saving (assoc local :awaiting {:payload (light/payload edited) :until 100} :base (light/payload edited))]
      (is (= edited (:model (light/view saving saved 7 50))) "Shown until the settings carry it")
      (is (false? (:dirty? (light/view saving saved 7 50))))
      (is (= edited (:model (light/view saving edited 7 50))) "Arrived: the stored model, equal to it")
      (is (= saved (:model (light/view saving saved 7 200))) "Not forever"))))
