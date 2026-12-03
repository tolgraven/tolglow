(require '[afterglow.control.devices.session :as session]
         '[clojure.data.json :as json]
         '[clojure.test :as t]
         '[tolglow.show :as show]
         '[tolglow.surface.push-vector-encoders-test :as fixtures]
         'tolglow.surface.vector-encoders-test
         'tolglow.param-nudge-test
         'tolglow.surface.push-staging-test)

(def output (or (first *command-line-args*) "."))

(defn fixture [symbol]
  (ns-resolve 'tolglow.surface.push-vector-encoders-test symbol))

(defn selected-leds [messages]
  (vec (filter (fn [m] (and (vector? m) (= 3 (count m))
                            (<= 0xb0 (first m) 0xbf) (<= 104 (second m) 107)))
               messages)))

(defn close-values? [expected actual]
  ((fixture 'close-vector?) expected actual))

(defn phase [capture key]
  {:display ((fixture 'view) capture key)
   :led-midi (selected-leds ((fixture 'take-sent!) capture key))})

(defn capture [device-kind]
  (let [commands (atom [])
        original show/submit!
        capture (with-redefs [show/submit!
                               (fn submit
                                 ([rt command] (submit rt :command command nil))
                                 ([rt type command] (submit rt type command nil))
                                 ([rt type command authority]
                                  (let [receipt (original rt type command authority)]
                                    (swap! commands conj [command receipt])
                                    receipt)))]
                  ((fixture 'harness)))
        {:keys [runtime time input!]} capture
        key (name device-kind)
        push-2? (= :push-2 device-kind)
        expected-bank [:a :b :offset :c :d :e :f :g]]
    (try
      (let [id (:instance-id ((fixture 'submit!) capture {:op :cue/launch :cue-id :c0 :launch {:mode :persistent}}))
            configuration (if push-2?
                            {:staged-cue-launch true}
                            {:staged-cue-launch {:cancel-button :delete :undo-button :undo}
                             :layout (assoc-in (assoc-in @(fixture 'push-3-layout) [:buttons :delete]
                                                       {:channel 0 :controller 118})
                                               [:buttons :undo] {:channel 0 :controller 119})})
            device ((fixture (if push-2? 'connect-2! 'connect-3!)) capture key configuration)
            refresh! (if push-2? #((fixture 'refresh!) capture key device) #((fixture 'refresh-3!) capture device))
            params #((fixture 'params) capture id)]
        (refresh!)
        (let [bank (phase capture key)]
          (assert (= expected-bank (mapv :param (get-in bank [:display :parameters]))))
          (input! key [0x90 2 127])
          (refresh!)
          (let [touch (phase capture key)
                open (get-in touch [:display :vector-encoders :components])
                offsets (atom [])]
            (assert (= [2 3 4 5] (mapv :encoder open)))
            (assert (= ["X" "Y" "Z" "W"] (mapv :label open)))
            (assert (= [true false false false] (mapv :touched? open)))
            (assert (= (if push-2?
                         [[0xb0 104 0] [0xb9 104 110] [0xb0 105 111] [0xb0 106 112] [0xb0 107 113]]
                         [[0xb0 104 122] [0xb0 105 126] [0xb0 106 125] [0xb0 107 123]])
                       (:led-midi touch))
                    (pr-str [device-kind :touch-leds (:led-midi touch)]))
            (doseq [[component slot] (map-indexed vector [2 3 4 5])]
              (let [prior (params)]
                (input! key ((fixture 'encoder-turn) slot (inc component)))
                (refresh!)
                (let [after (params)
                      shown (get-in ((fixture 'view) capture key) [:vector-encoders :components])
                      expected (update (:offset prior) component + (* 0.05 (inc component)))]
                  (assert (close-values? expected (:offset after)))
                  (assert (close-values? expected (mapv :value shown)))
                  (assert (= (dissoc prior :offset) (dissoc after :offset)))
                  (swap! offsets conj {:encoder slot :component component :value (:offset after)
                                       :display-text (mapv :text shown)}))))
            (input! key [0x80 2 0])
            (refresh!)
            (let [linger (phase capture key)
                  displayed (get-in linger [:display :vector-encoders :components])]
              (assert (= [2 3 4 5] (mapv :encoder displayed)))
              (assert (every? (comp not :touched?) displayed))
              (assert (close-values? [0.05 0.10 0.15 0.20] (mapv :value displayed)))
              (input! key [0x90 4 127])
              (refresh!)
              (let [retouch (phase capture key)]
                (assert (= [false false true false]
                           (mapv :touched? (get-in retouch [:display :vector-encoders :components]))))
                (input! key [0x80 4 0])
                (refresh!)
                ((fixture 'take-sent!) capture key)
                (swap! time + 1001)
                (refresh!)
                (let [expired (phase capture key)]
                  (assert (nil? (get-in expired [:display :vector-encoders])))
                  (assert (= (mapv :param (get-in bank [:display :parameters]))
                             (mapv :param (get-in expired [:display :parameters]))))
                  (assert (= (get-in bank [:display :parameter-bank])
                             (get-in expired [:display :parameter-bank])))
                  (assert (= [[0xb0 104 0] [0xb0 105 0] [0xb0 106 0] [0xb0 107 0]] (:led-midi expired)))
                  (input! key ((fixture 'encoder-turn) 4 10))
                  (assert ((fixture 'close?) 0.6 (:d (params))))
                  (assert (close-values? [0.05 0.10 0.15 0.20] (:offset (params))))
                  (assert (empty? (:errors (session/snapshot device))))
                  (let [phases {:bank bank :touch touch :linger linger :retouch retouch :expired expired}
                        nudges (into [] (keep (fn [[command receipt]]
                                               (when (= :param/nudge (:op command))
                                                 [(select-keys command [:op :source :instance-id :param :component :detents])
                                                  (select-keys (deref receipt 0 {}) [:status :value :revision])])))
                                      @commands)]
                    (assert (= [0 1 2 3] (mapv (comp :component first) nudges)))
                    (assert (every? #(= :accepted (:status (second %))) nudges))
                    (spit (str output "/" key "-capture.edn")
                          (pr-str {:device device-kind :initial-bank expected-bank :component-edits @offsets
                                   :phases phases :owner-nudges nudges :post-expiry (params)}))
                    (spit (str output "/" key "-views.json")
                          (json/write-str (update-vals phases :display)))
                    (println key "opened four slots, changed each component only, restored the bank and extinguished LEDs"))))))))
      (finally (show/stop! runtime)))))

(doseq [device [:push-2 :push-3]] (capture device))

(let [result (t/run-tests 'tolglow.surface.push-vector-encoders-test
                          'tolglow.surface.vector-encoders-test
                          'tolglow.param-nudge-test
                          'tolglow.surface.push-staging-test)]
  (shutdown-agents)
  (System/exit (+ (:fail result) (:error result))))
