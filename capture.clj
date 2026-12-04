(require '[afterglow.output.artnet :as artnet]
         '[clojure.data.json :as json]
         '[tolglow.agent-retarget-rate-test :as fixture]
         '[tolglow.show :as show])

(import '[java.util Base64])

(defn fixture-fn [name]
  (or (ns-resolve 'tolglow.agent-retarget-rate-test name)
      (throw (ex-info "Regression fixture helper is missing" {:name name}))))

(defn check! [expected observed context]
  (when-not (= expected observed)
    (throw (ex-info "Capture does not agree with the accepted regression" {:expected expected
                                                                          :observed observed
                                                                          :context context})))
  observed)

(defn receipt-view [receipt]
  (select-keys receipt [:op :status :code :reason :event-id :command-id :details :destination :bar :limit]))

(defn capture-case! [name beats-per-bar perform!]
  (let [logical-ms (atom 0)
        packets (atom [])
        records (atom [])
        encode artnet/artdmx-packet]
    ;; The stock fixture already sends only to an in-memory ArtDMX sink. This
    ;; observer delegates to the real encoder and retains the bytes it returned.
    (with-redefs [artnet/artdmx-packet
                  (fn [universe sequence-number values]
                    (let [^bytes packet (encode universe sequence-number values)
                          index (count @packets)]
                      (swap! packets conj
                             {:index index :logical-ms @logical-ms :universe universe
                              :sequence-byte (bit-and 255 (aget packet 12))
                              :channel-1 (bit-and 255 (aget packet 18))
                              :length (alength packet)
                              :artdmx-base64 (.encodeToString (Base64/getEncoder) packet)})
                      packet))]
      (let [{:keys [runtime frame]} ((fixture-fn 'harness) beats-per-bar)
            record! (fn [milliseconds action proposal run!]
                      (reset! logical-ms milliseconds)
                      (let [packet-count (count @packets)
                            receipt (run!)
                            latest (peek @packets)
                            channel (check! (:channel-1 latest) (first @frame) action)
                            row {:logical-ms milliseconds :beat (:beat (show/schedule runtime))
                                 :action action :proposal proposal
                                 :receipt (when (map? receipt) (receipt-view receipt))
                                 :last-packet-index (:index latest)
                                 :new-packets (- (count @packets) packet-count)
                                 :channel-1 channel}]
                        (swap! records conj row)
                        row))
            sample! (fn [milliseconds]
                      (record! milliseconds :sample nil #(show/tick! runtime milliseconds)))
            gap! (fn [milliseconds]
                   (doseq [tick (range (+ @logical-ms 50) milliseconds 50)]
                     (sample! tick)))
            observe! (fn [milliseconds action proposal run!]
                       (gap! milliseconds)
                       (record! milliseconds action proposal run!))]
        (try
          (let [left (atom nil)]
            (record! 0 :launch nil #(reset! left ((fixture-fn 'launch!) runtime :left)))
            (when-not (string? @left)
              (throw (ex-info "Fixture did not launch its left dimmer" {:instance-id @left})))
            (perform! runtime @left observe! sample! gap!)
            {:name name :meter {:beats-per-bar beats-per-bar :bars-per-phrase 4}
             :bpm 120 :universe 1 :channel 1 :records @records :packets @packets})
          (finally (show/stop! runtime)))))))

(def knob-id "ramp-test")

(defn linked-knob-case []
  (capture-case! :linked-knob 4
    (fn [rt instance-id observe! sample! gap!]
      (check! :accepted
              (get-in (observe! 50 :link-knob
                        {:op :knob/create :instance-id instance-id :param :level
                         :range [0.0 1.0] :attack-beats 1 :release-beats 1}
                        #((fixture-fn 'command-at!) rt 50
                          {:op :knob/create :knob-id knob-id :name "Ramped" :command-id "link-knob"
                           :source {:adapter :repl :session-id "repl"} :value 0.0
                           :links [{:id "level" :destination {:kind :param :cue-id :wash :param :level}
                                    :range [0.0 1.0] :envelope {:attack {:beats 1} :release {:beats 1}}}]}))
                      [:receipt :status])
              :link-knob)
      (let [turn! (fn [ms action agent value]
                    (observe! ms action
                      {:op :knob/set :knob-id knob-id :source agent :target value}
                      #((fixture-fn 'tool-at!) rt ms agent (name action) "knob"
                        {:op "set" :knob-id knob-id :value value})))]
        (check! :accepted (get-in (turn! 125 :first-turn "agent-a" 1.0) [:receipt :status]) :first-turn)
        (check! :accepted (get-in (turn! 525 :second-turn "agent-b" 0.10) [:receipt :status]) :second-turn)
        (turn! 625 :third-turn "agent-a" 0.90)
        (gap! 1999)
        (sample! 1999)
        (check! :accepted (get-in (turn! 2000 :next-bar-turn "agent-a" 0.55) [:receipt :status]) :next-bar-turn)
        (gap! 2600)
        (sample! 2600)
        (check! 140 (:channel-1 (sample! 2700)) :next-bar-target)))))

(let [[output tolglow afterglow] *command-line-args*
      captured (linked-knob-case)]
  (spit output
        (json/write-str {:tolglow-revision tolglow
                         :afterglow-revision afterglow
                         :source "Synthetic dimmer from the #831 regression fixture, with a memory-only ArtDMX sink"
                         :clock "Logical show-owner ticks"
                         :cases [captured]}
                        :escape-slash false))
  (println (:name captured) (count (:records captured)) "sampled ticks,"
           (count (:packets captured)) "encoded ArtDMX packets")
  (shutdown-agents))
