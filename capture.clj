(require '[afterglow.control.model :as control]
         '[afterglow.output.artnet :as artnet]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[tolglow.show :as show])

(def bpm 120.0)
(def frame-ms 25)
(def rise-ms 250)
(def handover-ms 500)
(def end-ms 4500)
(def stop-ms 4750)

(defn model []
  (control/new-show
   {:show-id :ramp-handover-capture
    :transport {:playing? true :beat 0.0 :bpm bpm}
    :registry {:effects {:wash {:id :wash :version 1 :category :light
                                :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                                :outputs {:dimmer {:op :param :key :level}}}}
               :cues {:wash {:id :wash :effect-id :wash :version 1}}}
    :rig {:fixtures [{:id :left :universe 1 :address 1
                      :channels {:dimmer {:offset 1 :fine-offset 2}}}]}}))

(defn submit-at! [rt time-ms payload]
  (let [receipt (show/submit! rt :command payload)]
    (show/tick! rt time-ms)
    (let [reply (deref receipt 1000 ::missing)]
      (when-not (= :accepted (:status reply))
        (throw (ex-info "Command did not complete successfully" {:payload payload :reply reply})))
      reply)))

(defn ramp-at! [rt time-ms cue-instance event-id to span]
  (submit-at! rt time-ms {:op :param/ramp :event-id event-id :instance-id cue-instance
                          :param :level :to to :over {:beats span} :curve :linear
                          :source {:adapter :agent :session-id "handover-capture"}}))

(defn frame-sample [rt seen time-ms packet]
  (let [state (:model @(:state rt))
        beat (get-in state [:transport :beat])
        word (+ (* 256 (bit-and 255 (aget ^bytes packet 18)))
                (bit-and 255 (aget ^bytes packet 19)))]
    (when-not (= time-ms (:time-ms state))
      (throw (ex-info "Unexpected committed frame time" {:scheduled time-ms :committed (:time-ms state)})))
    (when-not (< (abs (- (/ (* time-ms bpm) 60000.0) beat)) 1.0e-9)
      (throw (ex-info "Unexpected transport beat" {:time-ms time-ms :beat beat})))
    [time-ms beat seen word]))

(defn write-capture! [prefix frames packets metadata]
  (with-open [csv (io/writer (str prefix ".csv"))
              raw (io/output-stream (str prefix ".artdmx"))]
    (.write csv "time_ms,beat,owner_frame,dmx_u16\n")
    (doseq [[sample [_ packet]] (map vector frames packets)]
      (.write csv (str (str/join "," sample) "\n"))
      (.write raw ^bytes packet)))
  (spit (str prefix ".edn") (str (pr-str metadata) "\n")))

(defn capture! [prefix revision afterglow-revision]
  (let [packets (atom [])
        sink {:send! (fn [universes frame-number]
                       (swap! packets conj [frame-number (artnet/artdmx-packet 1 1 (get universes 1))]))}
        rt (show/create-runtime {:model (model) :sink sink :workspace-options nil})
        cue-instance (volatile! nil)
        fade (volatile! nil)]
    (try
      (let [frames
            (mapv (fn [time-ms]
                    (let [packet-count (count @packets)]
                      (condp = time-ms
                        0 (vreset! cue-instance
                                   (:instance-id (submit-at! rt 0 {:op :cue/launch :cue-id :wash
                                                                   :launch {:mode :persistent}})))
                        rise-ms (ramp-at! rt time-ms @cue-instance "rise" 1.0 1)
                        handover-ms (do
                                      (ramp-at! rt time-ms @cue-instance "fade" 0.0 8)
                                      (vreset! fade (some #(when (= "fade" (:event-id %)) %)
                                                          (:ramps (show/timeline rt {:bars 4})))))
                        (show/tick! rt time-ms))
                      (when-not (= (inc packet-count) (count @packets))
                        (throw (ex-info "Expected one owner output per tick" {:time-ms time-ms})))
                      (let [[seen packet] (peek @packets)]
                        (frame-sample rt seen time-ms packet))))
                  (range 0 (+ stop-ms frame-ms) frame-ms))
            capture @packets
            model (:model @(:state rt))
            outcome (some #(when (and (= "fade" (:event-id %)) (= :completed (:status %))) %)
                          (get-in model [:event-subscribers :recent]))
            metadata {:tolglow revision :afterglow afterglow-revision :java (System/getProperty "java.version")
                      :bpm bpm :frame-ms frame-ms :rise-ms rise-ms :handover-ms handover-ms :end-ms end-ms
                      :frames (count capture) :packet-bytes (alength ^bytes (second (first capture)))
                      :timeline (select-keys @fade [:from :to :curve :start-beat :end-beat :handover :handover-decay :shape])
                      :outcome (select-keys outcome [:status :value :at-beat])}]
        (when-not (= :completed (:status outcome))
          (throw (ex-info "Fade did not complete" {:outcome outcome})))
        (write-capture! prefix frames capture metadata)
        (println (pr-str metadata)))
      (finally (show/stop! rt)))))

(apply capture! *command-line-args*)
