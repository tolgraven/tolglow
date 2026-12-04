(require '[afterglow.control.devices.push-3-test :as test]
         '[afterglow.control.devices.session :as session]
         '[afterglow.control.display :as presentation])

(doseq [gestures? [false true]]
  (let [surface (atom nil)
        overlay-events (atom [])
        display {:presentation-receipts? true :open! (constantly :capture)
                 :render! (fn [_ view] (reset! surface view)) :close! (constantly nil)}
        options (-> (#'test/overlay-options display)
                    (assoc :expression-mode :mpe :cue-gestures? gestures?
                           :zone {:manager-channel 0 :member-channels [1 2]}
                           :mpe-note-cells {40 [0 0] 41 [1 0] 42 [7 7]})
                    (assoc-in [:layout :encoder-touches :level :channel] 8)
                    (assoc-in [:layout :buttons :solo] {:channel 4 :controller 74})
                    (assoc-in [:pad-overlay :open-encoder] (fn [_ id _ _] {:layout :palette :instance-id id}))
                    (assoc-in [:pad-overlay :input]
                              (fn [selection event _ _]
                                (swap! overlay-events conj (:type event))
                                {:state selection})))
        {:keys [show log receive device]} (test/harness options)
        presented! #(presentation/presented! @surface)
        local #(:local (session/snapshot device))]
    (try
      (session/open! device)
      (@receive [0x92 41 127])
      (@receive [0x98 9 127])
      (presented!)
      (let [before @log]
        (assert (get-in @surface [:pad-overlay :layout]))
        (@receive [0x92 41 127])
        (assert (= before @log) (pr-str {:gesture gestures? :stage :held-live-retrigger :commands @log}))
        (assert (empty? @overlay-events))
        (assert (empty? (get-in (local) [:controls :pad-overlay-pads])))
        (assert (= :running (get-in @show [:instances "0:1" :phase]))))
      (@receive [0xe2 127 127])
      (assert (empty? @overlay-events))
      (@receive [0x91 42 127])
      (@receive [0xb1 74 100])
      (assert (= [:pad :pad-axis] @overlay-events))
      (let [before (count @log)]
        (@receive [0xb4 74 127])
        (@receive [0xb4 74 127])
        (assert (= 1 (- (count @log) before)))
        (assert (= [:pad :pad-axis] @overlay-events)))
      (@receive [0x81 42 0])
      (assert (= [:pad :pad-axis :pad-lift] @overlay-events))
      (@receive [0x91 44 127])
      (assert (= [{:code :unmapped-overlay-note :channel 1 :note 44}]
                 (filterv (comp #{:unmapped-overlay-note} :code) (get-in (local) [:mpe :diagnostics]))))
      (@receive [0x81 44 0])
      (@receive [0x82 41 0])
      (assert (= :releasing (get-in @show [:instances "0:1" :phase])))
      (assert (empty? (get-in (local) [:controls :pad-overlay-pads])))
      (assert (empty? (:errors (session/snapshot device))))
      (prn {:gesture gestures? :status :pass :member-axis :slide
            :fixed-cc74 :solo :ownership :kept-until-physical-lift
            :diagnostic :unmapped-overlay-note})
      (finally (session/close! device)))))
(require '[afterglow.control.devices.push-3-test :as test]
         '[afterglow.control.devices.push-3 :as push]
         '[afterglow.control.devices.session :as session])

(def verify? (= "1" (System/getenv "VERIFY_PICKER")))

(doseq [gestures? [false true]
        overlay? [true false]]
  (let [display {:presentation-receipts? true :open! (constantly :capture)
                 :render! (fn [_ _]) :close! (constantly nil)}
        options (cond-> (-> (#'test/overlay-options display)
                            (assoc :expression-mode :mpe :cue-gestures? gestures?
                                   :zone {:manager-channel 0 :member-channels [1 2]}
                                   :mpe-note-cells {40 [0 0] 41 [1 0]}
                                   :target-search (fn [_ _] [{:label "Wash" :kind :group :selector {:group-id :wash}}]))
                            (assoc-in [:button-bindings :right] :target-picker))
                  (not overlay?) (dissoc :pad-overlay)
                  (not overlay?) (update :button-bindings dissoc :variation))
        {:keys [show log receive device]} (test/harness options)
        report (fn [step]
                 (let [local (:local (session/snapshot device))]
                   (prn {:gestures gestures? :overlay-enabled overlay? :step step
                         :commands (mapv :op @log) :cue-phase (get-in @show [:instances "0:1" :phase])
                         :picker (get-in (push/control-view local @show) [:target-picker :armed :label])
                         :picker-owners (get-in local [:controls :picker-pads])
                         :decoder (get-in local [:mpe :decoder :voices [2 41] :voice-id])}))) ]
    (try
      (session/open! device)
      (@receive [0x92 41 127])
      (@receive [0xb4 23 127])
      (report :before-repeat)
      (let [before @log]
        (@receive [0x92 41 127])
        (report :after-repeat)
        (when verify?
          (let [local (:local (session/snapshot device))]
            (assert (= before @log))
            (assert (= :running (get-in @show [:instances "0:1" :phase])))
            (assert (= [2 41 1] (get-in local [:mpe :decoder :voices [2 41] :voice-id])))
            (assert (nil? (get-in (push/control-view local @show) [:target-picker :armed]))))))
      (@receive [0x82 41 0])
      (report :after-lift)
      (when verify?
        (assert (= [:cue/launch :instance/end] (mapv :op @log)))
        (assert (= :releasing (get-in @show [:instances "0:1" :phase])))
        (assert (nil? (get-in (session/snapshot device) [:local :mpe :decoder :voices [2 41]])))
        (@receive [0x92 41 127])
        (report :fresh-picker-press)
        (assert (= "Wash" (get-in (push/control-view (:local (session/snapshot device)) @show)
                                  [:target-picker :armed :label])))
        (@receive [0x82 41 0])
        (assert (empty? (get-in (session/snapshot device) [:local :controls :picker-pads])))
        (assert (empty? (get-in (session/snapshot device) [:local :mpe :decoder :voices])))
        (assert (= [:cue/launch :instance/end] (mapv :op @log))))
      (finally (session/close! device)))))

(shutdown-agents)
