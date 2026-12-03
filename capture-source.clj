(require '[afterglow.render.frame :as render]
         '[tolglow.fixtures.shutter :as shutter]
         '[tolglow.registry :as registry]
         '[tolglow.show :as show]
         '[tolglow.venues.gig-2023 :as gig])

(def source-ids [:wash-5 :wash-2-1])

(def definition
  {:id :xr8-source-byte-probe :version 1 :targets source-ids
   :params {:drive {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer 0.5 :color [1.0 1.0 1.0] :strobe {:op :param :key :drive}}})

(def cue
  {:id :xr8-source-byte-probe :version 1 :effect-id :xr8-source-byte-probe :effect-version 1
   :selector {:fixture-ids source-ids}})

(def cases
  [{:drive 0.0 :byte 0 :function :shutter-open}
   {:drive (/ 5.0 255.0) :byte 5 :function :shutter-open}
   {:drive (/ 6.0 255.0) :byte 6 :function :shutter-closed}
   {:drive (/ 10.0 255.0) :byte 10 :function :shutter-closed}
   {:drive (/ 11.0 255.0) :byte 11 :function :strobe}
   {:drive 0.6 :byte 153 :function :strobe}
   {:drive (/ 250.0 255.0) :byte 250 :function :strobe}
   {:drive (/ 251.0 255.0) :byte 251 :function :shutter-open-2}
   {:drive 1.0 :byte 255 :function :shutter-open-2}])

(def expected-ranges
  {:wash-5 {:bounds [1 30] :address 330 :type :cameo-thunder-wash-600-rgbw}
   :wash-2-1 {:bounds [0 30] :address 358 :type :cameo-thunder-wash-600-rgb}})

(defn check! [condition context]
  (when-not condition (throw (ex-info "Source byte check failed" context))))

(defn read-slot [packet [universe index]]
  (bit-and 255 (aget ^bytes (get packet universe) (int index))))

(defn observed-source [patch packet id {:keys [byte function drive]}]
  (let [fixture (get-in patch [:by-id id])
        channel (get-in fixture [:compiled-channels :strobe])
        [universe offset] (:coarse channel)
        duration (get-in fixture [:compiled-channels :strobe-duration :coarse])
        observed (read-slot packet (:coarse channel))
        matched (some (fn [{:keys [start end] :as band}]
                        (when (<= start observed end) band))
                      (:functions channel))
        open? (first (shutter/response :strobe channel observed drive))
        expected (get expected-ranges id)
        row {:id id :type (:fixture-type-id fixture) :drive drive
             :universe universe :address (inc offset) :byte observed
             :function (:type matched) :shutter-transmits-light? open?
             :documented-band-hz (:hz matched) :duration-byte (read-slot packet duration)}]
    (check! (= [1 (:address expected) (:type expected)] [universe (inc offset) (:fixture-type-id fixture)]) row)
    (check! (= [byte function (not= :shutter-closed function) 0]
               [observed (:type matched) open? (:duration-byte row)]) row)
    (check! (= (when (= :strobe function) (:bounds expected)) (:hz matched)) row)
    row))

(let [model (update (gig/model) :registry
                    #(-> % (registry/publish :effects definition) (registry/publish :cues cue)))
      patch (render/compile-patch (get-in model [:rig :fixtures]))
      packets (atom [])
      runtime (show/create-runtime {:model model :recovery false :worker-timeout-ms 10000
                                    :sink {:description {:type :capture :network false}
                                           :send! (fn [universes _]
                                                    (swap! packets conj (update-vals universes aclone)))}})]
  (try
    (let [rows (into [] (mapcat (fn [[index {:keys [drive] :as sample}]]
                                 (let [ack (show/submit! runtime :command
                                                         {:op :cue/launch :cue-id (:id cue)
                                                          :source {:adapter :repl :session-id "capture-only"}
                                                          :launch {:mode :persistent :params {:drive drive}}})]
                                   (show/tick! runtime (* 25 index))
                                   (let [reply (deref ack 1000 {})]
                                     (check! (= :accepted (:status reply)) {:drive drive :ack reply}))
                                   (mapv #(observed-source patch (peek @packets) % sample) source-ids))))
                     (map-indexed vector cases))]
      (spit (first *command-line-args*) (str (pr-str {:observations rows}) "\n"))
      (doseq [row rows] (prn row))
      (prn {:status :passed :owner-frames (count @packets) :fixture-observations (count rows)}))
    (finally (show/stop! runtime))))
(shutdown-agents)
