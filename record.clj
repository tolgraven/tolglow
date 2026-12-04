(require '[afterglow.control.devices.session :as session]
         '[tolglow.show :as show]
         '[tolglow.surface.push :as push]
         '[tolglow.surface.push-period-test]
         '[tolglow.surface.push-vector-encoders-test]
         '[tolglow.transit :as transit])

(defn helper [symbol]
  (ns-resolve 'tolglow.surface.push-vector-encoders-test symbol))

(defn period-helper [symbol]
  (ns-resolve 'tolglow.surface.push-period-test symbol))

(defn verify! [condition result]
  (when-not condition (throw (ex-info "Captured waveform edit differs from the expected owner state" result))))

(def width-pad [3 4])

(def slope-pad [0 2])

(defn record! [device]
  (let [make-runtime show/create-runtime
        {:keys [runtime input! tick! sent] :as harness}
        (with-redefs [show/create-runtime #(make-runtime (assoc % :recovery false))]
          ((helper 'harness)
           (-> ((helper 'model) @(helper 'bank))
               (assoc-in [:registry :effects :rig :params :a :name] "Level")
               (assoc-in [:registry :cues :c0 :name] "Ember"))))
        unit (name device)
        layout (update @(period-helper 'layout) :pads assoc
                       width-pad {:channel 3 :note 14}
                       slope-pad {:channel 3 :note 15})
        receipts (atom [])]
    (try
      (let [id (:instance-id ((helper 'submit!) harness {:op :cue/launch :cue-id :c0
                                                        :launch {:mode :persistent}}))
            initial {:type :lfo :waveform :pulse :period {:beats 1/2} :phase 1/8
                     :phase-reference :transport :from 0.1 :to 0.8 :inputs {:duty 1/4 :slope 0}}
            linked ((period-helper 'binding!) harness id :a initial)
            _ (verify! (= :accepted (:status linked)) {:receipt linked})
            dev ((period-helper 'connect!) harness device unit (when (= :push-3 device) {:layout layout}))
            current #((period-helper 'current-binding) harness id :a)
            initial (current)
            refresh! #((period-helper 'refresh!) harness device unit dev)
            present! #((period-helper 'present!) harness device unit)
            button! #(apply input! unit ((period-helper 'button-messages) device))
            pad! (fn [position]
                   (input! unit
                           ((period-helper 'pad-message) device layout position true)
                           ((period-helper 'pad-message) device layout position false)))
            enter! (fn [mode]
                     (dotimes [_ ({:cycles 1 :width 2 :slope 3} mode)]
                       (button!) (present!)))
            snapshot! (fn [step mode expected position]
                        (present!)
                        (let [view ((helper 'view) harness unit)
                              {:keys [cells] :as overlay} (:pad-overlay view)
                              selected (some (fn [cell] (when (:selected? cell) (:position cell))) cells)]
                          (verify! (and (= mode (:mode overlay)) (= position selected) (= expected (current)))
                                   {:device device :step step :selected selected :binding (current) :overlay overlay})
                          (swap! receipts conj {:device device :step step :view view :binding (current) :selected selected
                                                :midi-count (count (get @sent unit))})))
            apply! (fn [expected]
                     (button!) (tick!)
                     (verify! (and (= expected (current)) (= :accepted (:status (push/period-receipt dev))))
                              {:expected expected :actual (current) :receipt (push/period-receipt dev)})
                     (prn {:device device :step :apply :binding (current)
                           :receipt (select-keys (push/period-receipt dev) [:status :command-id :revision])})
                     (refresh!) (present!))
            width-commit (-> initial (assoc :period {:beats 8}) (assoc-in [:inputs :duty] 1/3))
            slope-commit (-> width-commit (assoc :period {:beats 1}) (assoc-in [:inputs :slope] 2/3))]
        (refresh!)
        (input! unit [0x90 0 127])
        (enter! :width)
        (snapshot! :width-open :width initial nil)
        (pad! width-pad)
        (snapshot! :width-staged :width initial width-pad)
        (apply! width-commit)
        (enter! :slope)
        (snapshot! :slope-open :slope width-commit nil)
        (pad! slope-pad)
        (snapshot! :slope-staged :slope width-commit slope-pad)
        (input! unit [0x80 0 0])
        (refresh!) (present!)
        (verify! (and (= width-commit (current)) (nil? (:pad-overlay ((helper 'view) harness unit))))
                 {:device device :step :cancel :binding (current)})
        (prn {:device device :step :cancel :binding (current)})
        (input! unit [0x90 0 127])
        (enter! :slope)
        (pad! slope-pad) (present!)
        (apply! slope-commit)
        (enter! :slope)
        (snapshot! :slope-applied :slope slope-commit nil)
        (input! unit [0x80 0 0])
        (verify! (empty? (:errors (session/snapshot dev))) {:device device :session (session/snapshot dev)})
        @receipts)
      (finally (show/stop! runtime)))))

(try
  (let [frames (into [] (mapcat record!) [:push-2 :push-3])]
    (spit (first *command-line-args*) (transit/encode frames))
    (doseq [{:keys [device step binding selected view midi-count]} frames]
      (prn {:device device :step step :binding binding :selected selected :midi-count midi-count
            :display (select-keys (:pad-overlay view) [:mode :next-mode :current-period :pending-period
                                                      :shape-name :current-shape :pending-shape])})))
  (finally (shutdown-agents)))
