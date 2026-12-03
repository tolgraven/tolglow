(require '[reference.audio.shape :as base] '[tolglow.audio.shape :as shape])
(import '[java.util Arrays])

(defn signal [rate frequency frames amplitude-at]
  (double-array
   (map (fn [sample]
          (* (amplitude-at (/ sample rate))
             (Math/sin (+ 0.37 (/ (* 2.0 Math/PI frequency sample) rate)))))
        (range frames))))

(defn verify-job [job context]
  (let [expected (base/finish-job job)
        actual (shape/finish-job job)]
    (assert (= expected actual) (pr-str [context expected actual]))
    (select-keys actual [:status :frequency-hz :confidence :aperiodicity :periods])))

(defn sample-job [rate band ^doubles samples]
  {:spec (merge shape/default-spec {:band band :extract :cycle})
   :seq 1 :window {:index 0} :n (alength samples) :samples samples :sample-rate rate
   :sum-sq (reduce + (map #(* % %) samples))})

(defn verify-rates []
  (vec
   (for [rate [8000.0 44100.0 48000.0 96000.0 192000.0]
         [band frequency] [[:sub 22.0] [:sub 27.0] [:sub 41.0] [:full 31.0] [:full 1950.0]]
         :let [{:keys [factor max-lag]} (shape/analysis-plan band rate)
               frames (long (max (* factor 2 max-lag) (* 0.24 rate)))
               result (verify-job (sample-job rate band (signal rate frequency frames (constantly 0.55)))
                                  [rate band frequency])]]
     (assoc result :sample-rate rate :band band :injected-hz frequency))))

(defn release-jobs [rate bpm]
  (let [block (int (/ rate 100))
        seconds-per-bar (/ 240.0 bpm)
        cut (* 1.6 seconds-per-bar)
        end (* 1.85 seconds-per-bar)
        amplitude-at (fn [time] (* 0.55 (min 1.0 (max 0.0 (/ (- end time) (- end cut))))))
        pcm (signal rate 27.0 (int (* rate seconds-per-bar 4.1)) amplitude-at)
        spec {:sub {:band :sub :extract :cycle}}]
    (loop [offset 0 bank (shape/new-bank rate) jobs []]
      (if (< offset (alength pcm))
        (let [limit (min (+ offset block) (alength pcm))
              next (shape/advance-bank bank spec {:samples (Arrays/copyOfRange pcm (int offset) (int limit))
                                                 :sample-rate rate :started-at-ms (* 1000.0 (/ offset rate))
                                                 :clock {:time-ms 0.0 :beat 0.0 :bpm bpm :playing? true}})]
          (recur limit (:bank next) (into jobs (:jobs next))))
        jobs))))

(defn verify-release []
  (vec
   (for [rate [44100.0 48000.0 96000.0]
         bpm [70.0 120.0 180.0]
         :let [jobs (release-jobs rate bpm)
               results (mapv #(verify-job % [rate bpm (:seq %)]) jobs)]]
     (do
       (assert (= 4 (count results)) (pr-str [rate bpm results]))
       (assert (= :ok (:status (first results))) (pr-str [rate bpm results]))
       (assert (= :silent (:status (last results))) (pr-str [rate bpm results]))
       {:sample-rate rate :bpm bpm :results results}))))

(let [edge-cases [[:no-dip (double-array (range 14)) nil]
                  [:insufficient (double-array 13) nil]
                  [:tied-no-qualifying-dip (double-array 14) {:lag 6.0 :aperiodicity 1.0}]]
      direct (mapv (fn [[label values expected]]
                     (assert (= expected (base/yin values 2 7) (shape/yin values 2 7)) label)
                     [label expected]) edge-cases)
      rates (verify-rates)
      release (verify-release)]
  (assert (some (fn [row] (and (= :sub (:band row)) (= 22.0 (:injected-hz row)) (= :ok (:status row)))) rates))
  (prn {:direct direct
        :exact-rate-maps (count rates) :rates rates
        :exact-release-maps (reduce + (map (comp count :results) release)) :releases release}))
