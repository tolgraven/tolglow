(require '[afterglow.control.codecs.push-2 :as codec]
         '[afterglow.control.display :as presentation]
         '[afterglow.control.devices.session :as session]
         '[tolglow.show :as show]
         '[tolglow.surface.push-vector-encoders-test]
         '[tolglow.transit :as transit])

(defn capture-helper [symbol]
  (ns-resolve 'tolglow.surface.push-vector-encoders-test symbol))

(defn check! [test data]
  (when-not test
    (binding [*out* *err*] (prn data))
    (throw (ex-info "Push period replay differs from the expected owner state" data))))

(defn await-period! [h period expected]
  (let [stop (+ (System/nanoTime) 5000000000)]
    (loop []
      (let [actual (period)]
        (when (not= actual expected)
          (check! (< (System/nanoTime) stop) {:expected expected :actual actual})
          ((:tick! h))
          (Thread/sleep 2)
          (recur))))))

(def push-3-pads
  ;; Own virtual addresses. In particular [0 3] and [3 6] are available.
  {[0 7] 13 [0 3] 14 [3 6] 15 [1 7] 16 [7 0] 17 [0 2] 18 [3 5] 19 [7 6] 20})

(defn replay! [device]
  (let [new-runtime show/create-runtime
        {:keys [runtime input! owner! sent display] :as h}
        (with-redefs [show/create-runtime #(new-runtime (assoc % :recovery false))]
          ((capture-helper 'harness)
           (-> ((capture-helper 'model) @(capture-helper 'bank))
               (assoc-in [:registry :effects :rig :params :a :name] "Level")
               (assoc-in [:registry :cues :c0 :name] "Ember"))))
        unit (name device)
        native? (= device :push-2)
        receipts (atom [])]
    (try
      (let [launch ((capture-helper 'submit!) h {:op :cue/launch :cue-id :c0 :launch {:mode :persistent}})
            id (:instance-id launch)
            initial {:type :lfo :waveform :sine :period {:beats 1/2}
                     :phase-reference :launch :from 0.15 :to 0.8}
            binding #(get-in @(:state runtime) [:model :instances id :parameter-bindings :a :binding])
            period #(:period (binding))
            bind-result (owner! #(deref (show/submit! runtime :modulation-bind {:instance-id id :param :a :binding initial}) 1000 nil))
            _ (check! (= :accepted (:status bind-result)) {:receipt bind-result})
            dev (if native?
                  ((capture-helper 'connect-2!) h unit {:period-button :fixed-length :cue-variations? true :active-cue-grid? true})
                  ((capture-helper 'connect-3!) h unit
                   {:period-button :right :cue-variation-pads? true
                    :button-bindings {:note :variation/cycle}
                    :layout (-> @(capture-helper 'push-3-layout)
                                (assoc :pads (update-vals push-3-pads #(hash-map :channel 3 :note %)))
                                (assoc-in [:buttons :right] {:channel 4 :controller 23})
                                (assoc-in [:buttons :note] {:channel 4 :controller 28}))
                    :display (assoc (display unit) :device :push-3 :input :view :presentation-receipts? true)}))
            refresh! (if native? #((capture-helper 'refresh!) h unit dev) #((capture-helper 'refresh-3!) h dev))
            read-view #((capture-helper 'view) h unit)
            present! (if native? refresh! #(do (refresh!) (owner! (fn [] (presentation/presented! (read-view))))))
            button! (if native? #(input! unit [0xb0 90 127] [0xb0 90 0]) #(input! unit [0xb4 23 127] [0xb4 23 0]))
            touch! #(input! unit [0x90 0 127])
            lift! #(input! unit [0x80 0 0])
            original (binding)
            pad! (fn [[x y :as pos]]
                   (let [note (if native? (codec/pad-note x y) (get push-3-pads pos))]
                     (if native?
                       (input! unit [0x90 note 100] [0x80 note 0])
                       (input! unit [0x93 note 100] [0x83 note 0]))))
            record! (fn [step expected-period expected-position]
                      (present!)
                      (let [view (read-view)
                            {:keys [layout cells] :as overlay} (:pad-overlay view)
                            selected (:position (some #(when (:selected? %) %) cells))
                            expected-count (if native? 64 (count push-3-pads))]
                        (check! (and (= :waveform-period layout) (= expected-count (count cells))
                                     (= expected-period (period)) (= selected expected-position))
                                {:device device :step step :committed (period) :overlay overlay})
                        (swap! receipts conj {:step step :device device :committed (period) :view view
                                              :midi (vec (filter vector? (get @sent unit)))})))]
        (refresh!)
        (touch!)
        (button!)
        (record! :open {:beats 1/2} nil)
        (pad! [0 3])
        (record! :staged {:beats 1/2} [0 3])
        (button!)
        (await-period! h period {:beats 1/3})
        (check! (= (dissoc original :period) (dissoc (binding) :period)) {:binding (binding)})
        (present!)
        (button!)
        (record! :reopened {:beats 1/3} nil)
        (pad! [3 6])
        (record! :discarded-draft {:beats 1/3} [3 6])
        (lift!)
        (present!)
        (check! (and (= {:beats 1/3} (period))
                     (nil? (:pad-overlay (read-view)))
                     (empty? (:errors (session/snapshot dev))))
                {:period (period) :device device :overlay (:pad-overlay (read-view))})
        @receipts)
      (finally (show/stop! runtime)))))

(try
  (let [frames (into [] (mapcat replay!) [:push-2 :push-3])]
    (spit (first *command-line-args*) (transit/encode frames))
    (doseq [{:keys [device step committed view midi]} frames]
      (prn {:device device :step step :committed committed :midi-message-count (count midi)
            :presented (select-keys (:pad-overlay view) [:current-period :pending-period])})))
  (finally (shutdown-agents)))
