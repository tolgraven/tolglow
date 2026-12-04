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
                   (doseq [tick (range (+ @logical-ms 100) milliseconds 100)]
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

(defn accepted-dmx! [row value]
  (check! :accepted (get-in row [:receipt :status]) (:action row))
  (check! value (:channel-1 row) (:action row)))

(defn refused-dmx! [row value status reason-key]
  (check! status (get-in row [:receipt :status]) (:action row))
  (check! :rate-limited (get-in row [:receipt reason-key]) (:action row))
  (check! value (:channel-1 row) (:action row)))

(defn direct-case []
  (capture-case! :direct 4
    (fn [rt instance-id observe! sample! gap!]
      (let [agent! (fn [ms action proposer value]
                     (observe! ms action {:source proposer :op :param/set :target value}
                       #((fixture-fn 'set-at!) rt ms proposer (name action) instance-id :level value)))
            human! (fn [ms action adapter value]
                     (observe! ms action {:source adapter :op :param/set :target value}
                       #((fixture-fn 'command-at!) rt ms {:op :param/set :instance-id instance-id
                                                        :param :level :value value :command-id (name action)
                                                        :source {:adapter adapter :session-id (name adapter)}})))]
        (accepted-dmx! (agent! 250 :agent-first "agent-a" 0.2) 51)
        (accepted-dmx! (agent! 750 :agent-second "agent-b" 0.8) 204)
        (refused-dmx! (agent! 1250 :agent-third "agent-a" 0.4) 204 :rejected :code)
        (refused-dmx! (agent! 1750 :agent-retry-other "agent-b" 0.1) 204 :rejected :code)
        (gap! 2000)
        (check! 204 (:channel-1 (sample! 1999)) :before-bar)
        (accepted-dmx! (agent! 2000 :next-bar "agent-a" 0.4) 102)
        (accepted-dmx! (agent! 2150 :agent-next-second "agent-b" 0.6) 153)
        (accepted-dmx! (human! 2300 :push-override :push-3 0.2) 51)
        (accepted-dmx! (human! 2450 :repl-override :repl 0.0) 0)
        (gap! 2700)
        (sample! 2700)))))

(defn scheduled-case []
  (capture-case! :scheduled 3
    (fn [rt instance-id observe! sample! gap!]
      (let [events (mapv #(assoc % :instance-id instance-id :param :level)
                         [{:id "ramp-first" :op :param/ramp :to 0.8 :over {:beats 1} :at {:beat 0.5}}
                          {:id "set-limited" :op :param/set :value 0.2 :at {:beat 2.5}}
                          {:id "ramp-limited" :op :param/ramp :to 1.0 :over {:beats 1} :at {:beat 2.75}}
                          {:id "set-next" :op :param/set :value 0.4 :at {:beat 3}}])
            due! (fn [ms action event-id op target]
                   (observe! ms action {:source "agent-b" :op op :target target}
                     #(do (show/tick! rt ms) ((fixture-fn 'outcome) rt event-id))))]
        (check! :accepted
                (get-in (observe! 100 :schedule nil
                          #((fixture-fn 'tool-at!) rt 100 "agent-b" "plan" "schedule_events" {:events events}))
                        [:receipt :status])
                :schedule)
        (check! :fired (get-in (due! 250 :ramp-start "ramp-first" :param/ramp 0.8) [:receipt :status]) :ramp-start)
        (gap! 500)
        (check! 102 (:channel-1 (sample! 500)) :ramp-halfway)
        (gap! 750)
        (check! 204 (:channel-1 (sample! 750)) :ramp-completed)
        (accepted-dmx! (observe! 900 :direct-after-ramp {:source "agent-a" :op :param/set :target 0.6}
                         #((fixture-fn 'set-at!) rt 900 "agent-a" "after-ramp" instance-id :level 0.6))
                       153)
        (refused-dmx! (due! 1250 :scheduled-set-refused "set-limited" :param/set 0.2) 153 :cancelled :reason)
        (refused-dmx! (due! 1375 :ramp-start-refused "ramp-limited" :param/ramp 1.0) 153 :cancelled :reason)
        (let [row (due! 1500 :next-bar "set-next" :param/set 0.4)]
          (check! :fired (get-in row [:receipt :status]) :next-bar)
          (check! 102 (:channel-1 row) :next-bar))
        (accepted-dmx! (observe! 1600 :direct-next-second {:source "agent-a" :op :param/set :target 0.8}
                         #((fixture-fn 'set-at!) rt 1600 "agent-a" "next-direct" instance-id :level 0.8))
                       204)
        (refused-dmx! (observe! 1700 :next-extra-refused {:source "agent-b" :op :param/set :target 0.2}
                        #((fixture-fn 'set-at!) rt 1700 "agent-b" "next-extra" instance-id :level 0.2))
                      204 :rejected :code)
        (gap! 2700)
        (sample! 2700)))))

(let [[output tolglow afterglow] *command-line-args*
      result {:tolglow-revision tolglow :afterglow-revision afterglow
              :source "Synthetic regression show with a memory-only sink and its actual encoded ArtDMX packets"
              :clock "Logical owner ticks, no wall-clock timing or physical fixture output"
              :cases [(direct-case) (scheduled-case)]}]
  (spit output (json/write-str result :escape-slash false))
  (doseq [{:keys [name records packets]} (:cases result)]
    (println name (count records) "sampled ticks," (count packets) "encoded ArtDMX packets"))
  (shutdown-agents))
