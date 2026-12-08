(ns tolglow.surface.push-auto-page-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-auto-page :as auto]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private pads
  "The top row's first three pads (Push rows count from the bottom) and one
  pad on the home page's cue."
  {[0 7] {:channel 0 :note 92} [1 7] {:channel 0 :note 93} [2 7] {:channel 0 :note 94}})

(def ^:private layout (assoc @#'capture/push-3-layout :pads pads))

(defn- model []
  (-> (#'capture/model @#'capture/bank)
      (assoc-in [:registry :cues :flash] {:id :flash :version 1 :effect-id :rig :name "Flash" :launch-mode :one-shot})
      (assoc-in [:registry :cues :hit] {:id :hit :version 1 :effect-id :rig :name "Hit" :launch-mode :timed})
      (assoc :pages {:main {:id :main :name "Main" :rows 8 :columns 8 :cells {[0 0] :c0}}})))

(defn- press [cc] [[0xb0 cc 127] [0xb0 cc 0]])

(defn- tap [xy] (let [note (get-in pads [xy :note])] [[0x90 note 127] [0x80 note 0]]))

(defn- running [runtime] (into #{} (map :cue-id) (vals (:instances (:model @(:state runtime))))))

(deftest sets-opens-a-page-of-every-matching-cue
  (let [{:keys [input! runtime] :as h} (#'capture/harness (model))
        mode #(get-in (show/snapshot runtime) [:status :push-modes "p3"])]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
            refresh! #(#'capture/refresh-3! h device)]
        (refresh!)
        (apply input! "p3" (press 80)) (refresh!)
        (is (= :push/auto-page (mode)) "Sets opens the auto page")
        (apply input! "p3" (press 103)) (refresh!)
        (testing "the page holds Flash and Hit, by name from the top left"
          (is (= {[0 7] :flash [1 7] :hit}
                 (get-in (second (auto/view (:local @(:state device)) (:model @(:state runtime)))) [:pages auto/page-id :cells]))))
        (testing "the display names the filter, type, page and the cues by pad"
          (let [shown (:pad-overlay (last (get @(:views h) "p3")))]
            (is (= {:layout :auto-page :title "One-shots" :type "Every type" :page 1 :pages 1 :count 2 :type-buttons? true}
                   (select-keys shown [:layout :title :type :page :pages :count :type-buttons?])))
            (is (= ["All" "One-shots" "Toggles" "Held" "Active" "Recent"] (mapv :label (:filters shown))))
            (is (= [false true false false false false] (mapv :current? (:filters shown))))
            (is (= [["Flash" false] ["Hit" false]] (mapv (juxt :name :running?) (:cells shown))))))
        (testing "a pad launches through Afterglow's own pads, as from the cue's home page"
          (apply input! "p3" (press 104)) (refresh!)
          (apply input! "p3" (tap [0 7])) (refresh!)
          (is (= #{:c0} (running runtime)) "Toggles: the first pad toggles c0 on")
          (apply input! "p3" (tap [0 7])) (refresh!)
          (is (= #{} (running runtime)) "and off again")
          (is (= :main (:page-id (:local @(:state device)))) "The Push keeps its own page"))
        (apply input! "p3" (press 80)) (refresh!)
        (is (= :push/live (mode)) "Sets again closes it")
        (is (not= :auto-page (get-in (last (get @(:views h) "p3")) [:pad-overlay :layout])) "and the display drops it")
        (testing "another overlay closes it"
          (apply input! "p3" (press 80)) (apply input! "p3" (press 51)) (refresh!)
          (is (= :push/cue-grid (mode)))
          (is (not (auto/open? (:local @(:state device))))))
        (is (= :accepted (:status (show/push-mode-set! runtime {:mode :push/auto-page})))
            "The registry's mode action reaches it"))
      (finally (show/stop! runtime)))))

(deftest filters-types-and-pages
  (let [m (-> (model)
              (assoc-in [:registry :cues :toggle] {:id :toggle :version 1 :effect-id :rig :name "Toggle"})
              (assoc-in [:control :recent-cue-ids] [:hit :c0]))
        ids #(mapv :id (auto/matching m %))]
    (is (= [:flash :hit] (ids {:filter :one-shots})))
    (is (= [:hit :c0] (ids {:filter :recent})) "Recent keeps recency order")
    (is (some #{:toggle} (ids {:filter :toggles})))
    (is (not (some #{:flash} (ids {:filter :toggles}))))
    (is (empty? (ids {:filter :active})) "Nothing runs")
    (is (empty? (ids {:filter :all :type :strobe})) "No cue controls strobe")
    (is (= "No running cues." (:empty (auto/display-overlay m {:filter :active} 6))))
    (is (= "No cues control strobe." (:empty (auto/display-overlay m {:filter :all :type :strobe} 6))))
    (is (nil? (:empty (auto/display-overlay m {:filter :one-shots} 6))))
    (is (= "show/x" (:name (first (:cells (auto/display-overlay (assoc-in m [:registry :cues :show/x] {:id :show/x :version 1 :effect-id :rig :launch-mode :one-shot :name ""}) {:filter :one-shots} 6)))))
        "A namespaced cue without a name shows its whole ID")
    (is (= {[0 7] :a [1 7] :b} (auto/cells [{:id :a} {:id :b}] 0)))
    (is (= {[0 7] :i64} (auto/cells (mapv #(hash-map :id (keyword (str "i" %))) (range 65)) 1)) "Page two starts at the 65th")
    (is (= 2 (auto/page-count 65)))
    (is (= 1 (auto/page-count 0)))))

(deftest sets-does-nothing-over-another-mode-and-shared-lights-go-out
  (let [{:keys [input! runtime] :as h} (#'capture/harness (model))
        mode #(get-in (show/snapshot runtime) [:status :push-modes "p3"])
        cc (fn [sent n] (last (filter #(and (= 3 (count %)) (= 0xb0 (first %)) (= n (second %))) sent)))]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}})
            refresh! #(#'capture/refresh-3! h device)]
        (refresh!)
        (apply input! "p3" (press 111)) (refresh!)
        (apply input! "p3" (press 80)) (refresh!)
        (is (= :push/studio (mode)))
        (is (not (auto/open? (:local @(:state device)))) "Sets over Studio leaves the auto page closed")
        (apply input! "p3" (press 111)) (refresh!)
        (#'capture/take-sent! h "p3")
        (apply input! "p3" (press 80)) (refresh!)
        (is (= 127 (peek (cc (#'capture/take-sent! h "p3") 102))) "All lights while open")
        (apply input! "p3" (press 80)) (refresh!)
        (is (= 0 (peek (cc (#'capture/take-sent! h "p3") 102))) "and goes out when the page closes"))
      (finally (show/stop! runtime)))))

(deftest refused-beside-cue-gestures-or-a-palette-on-the-pad-slots
  (let [{:keys [runtime] :as h} (#'capture/harness (model))]
    (try
      (is (= :invalid-auto-page
             (try (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                                 :auto-page {:button :sets} :cue-gestures? true})
                  nil
                  (catch clojure.lang.ExceptionInfo e (some #(:push-3/error (ex-data %)) (take-while some? (iterate ex-cause e)))))))
      (finally (show/stop! runtime)))))
