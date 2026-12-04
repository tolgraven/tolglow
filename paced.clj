;; Invoke via Leiningen's test profile with the release pair on the classpath.
;; The test namespace supplies the actual fixture patch and cue definitions.
(require '[afterglow.output.scheduler :as scheduler]
         '[afterglow.output.timeline :as timeline]
         '[tolglow.show :as show]
         '[tolglow.perf.pixel-modifiers :as pixels]
         '[tolglow.perf.output-deadlines :as deadlines]
         '[tolglow.perf.weighted-live :as live]
         '[tolglow.typed-layers-host-test])

(defn fixture [v] (deref (ns-resolve 'tolglow.typed-layers-host-test v)))

(defn model [case-id]
  (let [rt ((fixture 'runtime) ((fixture 'cases) case-id) false false)]
    (try (:model @(:state rt)) (finally (show/stop! rt)))))

(defn observe! [a k rows]
  (add-watch a k (fn [_ _ before after]
                   (when-let [row (k after)]
                     (when-not (identical? row (k before))
                       (swap! rows conj row))))))

(defn capture [typed? case-id warmup slots]
  (let [origin (System/nanoTime)
        clock #(/ (- (System/nanoTime) origin) 1e6)
        wire (atom []) outputs (atom []) renders (atom []) errors (atom [])
        capture (pixels/capture-sink)
        sink (assoc capture :send!
                    (fn [universes id]
                      ((:send! capture) universes id)
                      (let [packets (:packets @(:latest capture))]
                        (swap! wire conj {:id id :at-ms (clock)
                                          :coverage (into {} (map (fn [[u b]] [u (alength ^bytes b)])) packets)
                                          :white (when (and (pos? id) (get packets 9)) (pixels/dmx-byte packets 9 1))}))))
        rt (show/start! {:model (model case-id) :workers 2 :frame-rate 40 :batch? false
                         :typed-layers? typed? :workspace-options nil :recovery false :physical-now-ms clock}
                        (constantly sink))
        owner (:publisher rt)
        first-slot (inc warmup)
        last-slot (+ warmup slots)]
    (try
      (observe! (:status owner) :output-timing outputs)
      (observe! (:timeline owner) :last renders)
      (add-watch (:state rt) ::errors
                 (fn [_ _ _ state]
                   (let [faults (into {} (keep (fn [[id v]] (when (:fault v) [id (:fault v)]))) (get-in state [:model :instances]))
                         problems (into {} (filter val) (select-keys (:status state) [:error :output-error]))]
                     (when (or (seq faults) (seq problems))
                       (swap! errors conj {:at-ms (clock) :faults faults :status problems})))))
      (let [end (timeline/deadline @(:timeline owner) (+ last-slot 3))]
        (Thread/sleep (long (max 0 (Math/ceil (- end (clock)))))))
      (remove-watch (:state rt) ::errors)
      (let [before-stop @(:state rt)
            executor @(:scheduler owner)]
        (scheduler/close! owner)
        (assert (.awaitTermination ^java.util.concurrent.ExecutorService executor 30 java.util.concurrent.TimeUnit/SECONDS))
      (let [matched (live/measured-outputs @outputs @wire)
            measured (filterv #(<= first-slot (:slot %) last-slot) matched)
            delivered (filter :sink-at-ms measured)
            active (filter #(pos? (:frame-id %)) delivered)
            route (select-keys (meta (:output before-stop)) [:afterglow.render.typed-layers/typed :afterglow.render.typed-layers/fallback])]
        (assert (seq active) "No active outputs reached the in-memory sink")
        (assert (= (if typed? {:afterglow.render.typed-layers/typed true} {}) route) "Unexpected installed composition path")
        (when-let [problem (first @errors)]
          (throw (ex-info "Fault during scheduled show" {:typed? typed? :first problem})))
        (doseq [row active]
          (let [{:keys [coverage white]} (:transport row)]
            (assert (and (= #{1 2 9} (set (keys coverage))) (>= (coverage 1) 528)
                         (>= (coverage 2) 84) (>= (coverage 9) 19) (= 102 white)) "Partial or unlit active frame")))
        {:case case-id :typed? typed? :route route :warmup warmup :slots slots
         :counts (frequencies (map :source delivered))
         :summary (select-keys (deadlines/summary @renders matched first-slot last-slot)
                               [:renders :complete-within-25-ms :ready-for-deadline :sent :publisher-skipped-slots
                                :sent-with-current-source :sink-interval-p95-ms :sink-interval-max-ms :render-wall-p95-ms])}))
      (finally (remove-watch (:state rt) ::errors)
               (remove-watch (:timeline owner) :last)
               (remove-watch (:status owner) :output-timing)
               (show/stop! rt)))))

(let [[path warmup slots] *command-line-args*
      warmup (parse-long (or warmup "80")) slots (parse-long (or slots "240"))]
  (assert (and (pos-int? warmup) (pos-int? slots)))
  (spit path (pr-str {:tolglow (System/getenv "TOLGLOW_REV") :afterglow (System/getenv "AFTERGLOW_REV")
                      :os (System/getProperty "os.name") :arch (System/getProperty "os.arch")
                      :java (System/getProperty "java.version") :processors (.availableProcessors (Runtime/getRuntime))
                      :trials (mapv #(capture % :keyhole-translucent warmup slots) [false true true false])})))
