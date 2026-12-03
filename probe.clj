(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio.shape :as shape])

(import '[java.security MessageDigest]
        '[java.util Arrays HexFormat Random])

(def sample-rate 48000.0)
(def bars 8)
(def seed 676)
(def block-frames 480)
(def fps 60.0)
(def spec (assoc shape/default-spec :band :full :extract :cycle))
(def plucks [[:e 0.0 82.41] [:a-first 1.5 110.0] [:d 2.0 146.83] [:a-last 3.0 110.0]])
(def labels (mapv first plucks))
(def groups (merge (into (sorted-map) (map (fn [id] [id [id]]) labels))
                   {:both-a [:a-first :a-last]
                    :a-and-d [:a-first :d :a-last]
                    :e-and-a [:e :a-first :a-last]
                    :e-and-d [:e :d]
                    :without-first-a [:e :d :a-last]
                    :without-last-a [:e :a-first :d]}))

(defn require-equal [label expected actual]
  (when-not (= expected actual)
    (throw (ex-info "Unexpected result" {:check label :expected expected :actual actual}))))

(defn fixture-index [bpm beat]
  (Math/round (* (/ beat (/ bpm 60.0)) sample-rate)))

(defn render-stems [n bpm]
  (let [random (Random. seed)]
    (into []
          (for [bar (range 0 bars 2)
                [id beat hz] plucks]
            (let [start (fixture-index bpm (+ (* 4.0 bar) beat))
                  stop (min n (fixture-index bpm (+ (* 4.0 bar) 4.0)))
                  period (long (Math/round (/ sample-rate hz)))
                  string (double-array period)
                  samples (double-array (- stop start))]
              (dotimes [i period]
                (aset string i (- (* 2.0 (.nextDouble random)) 1.0)))
              (dotimes [i (alength samples)]
                (let [j (rem i period)
                      a (aget string j)
                      b (aget string (rem (inc i) period))]
                  (aset string j (* 0.996 0.5 (+ a b)))
                  (aset samples i (* 0.35 a))))
              {:bar bar :id id :beat beat :hz hz :start start :stop stop :samples samples})))))

(defn mix-stems [start length stems]
  (let [mixed (double-array length)]
    (doseq [{onset :start offset :stop ^doubles samples :samples} stems]
      (let [lo (max onset start)
            hi (min offset (+ start length))]
        (dotimes [i (max 0 (- hi lo))]
          (let [index (+ lo i)
                j (- index start)]
            (aset mixed j (max -1.0 (min 1.0 (+ (aget mixed j) (aget samples (- index onset))))))))))
    mixed))

(defn source [bpm]
  (let [^doubles original (fixtures/passage :guitar-phrase {:sample-rate sample-rate :bpm bpm :bars bars :seed seed})
        n (alength original)
        stems (render-stems n bpm)
        ^doubles mixed (mix-stems 0 n stems)
        ^bytes original-pcm (fixtures/pcm16-bytes original)
        ^bytes mixed-pcm (fixtures/pcm16-bytes mixed)]
    (require-equal [:fixture-doubles bpm] true (Arrays/equals original mixed))
    (require-equal [:fixture-pcm16 bpm] true (Arrays/equals original-pcm mixed-pcm))
    (println (pr-str {:proof :fixture-double-and-pcm16-equality :bpm bpm :samples n
                      :pcm16-sha256 (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") original-pcm))}))
    {:samples original :stems stems}))

(defn reference-rows [path]
  (with-open [r (io/reader path)]
    (->> (line-seq r)
         (map edn/read-string)
         (filter #(= :guitar-phrase (:passage %)))
         (mapv #(dissoc % :passage)))))

(defn edge-sample [start bpm offset end-beat size]
  (let [started-at-ms (* 1000.0 (/ start sample-rate))
        rate (/ bpm 60000.0)
        beat0 (* (- started-at-ms offset) rate)
        step (* rate (/ 1000.0 sample-rate))]
    (+ start (first (filter #(>= (+ beat0 (* % step)) end-beat) (range size))))))

(defn replay-jobs [^doubles samples bpm offset]
  (let [n (alength samples)
        duration-ms (* 1000.0 (/ n sample-rate))
        frames (long (Math/floor (/ (* duration-ms fps) 1000.0)))
        final-frame-ms (/ (* 1000.0 (dec frames)) fps)
        clock {:time-ms offset :beat 0.0 :bpm bpm :playing? true :meter {:beats-per-bar 4}}]
    (loop [start 0 bank (shape/new-bank sample-rate) closed []]
      (let [end (min n (+ start block-frames))]
        (if (or (>= start n) (> (* 1000.0 (/ end sample-rate)) final-frame-ms))
          closed
          (let [chunk (Arrays/copyOfRange samples (int start) (int end))
                {:keys [bank jobs]} (shape/advance-bank bank {:replay spec}
                                                        {:samples chunk :sample-rate sample-rate
                                                         :started-at-ms (* 1000.0 (/ start sample-rate))
                                                         :clock clock})
                closed (into closed
                             (for [{:keys [tail-guard analysed-until-beat window] :as job} jobs]
                               (let [^doubles tail (:samples job)
                                     edge (edge-sample start bpm offset (:end-beat window) (alength chunk))
                                     guard (if tail-guard (Math/round (* (:ms tail-guard) (/ sample-rate 1000.0))) 0)
                                     tail-end (- edge guard)
                                     tail-start (- tail-end (alength tail))]
                                 (when analysed-until-beat
                                   (require-equal [:last-analysed-sample bpm offset (:index window)] (dec tail-end)
                                                  (Math/round (* (+ (/ (* 60000.0 analysed-until-beat) bpm) offset)
                                                                 (/ sample-rate 1000.0)))))
                                 (require-equal [:job-tail-doubles bpm offset (:index window)] true
                                                (Arrays/equals tail (Arrays/copyOfRange samples (int tail-start) (int tail-end))))
                                 (assoc job :tail-end tail-end))))]
            (recur end bank closed)))))))

(defn result [{:keys [window status confidence frequency-hz]}]
  {:bar (:index window) :status status :hz frequency-hz :confidence confidence})

(defn rms [^doubles samples]
  (Math/sqrt (/ (loop [i 0 sum 0.0]
                  (if (= i (alength samples))
                    sum
                    (let [x (aget samples i)]
                      (recur (inc i) (+ sum (* x x))))))
                (alength samples))))

(defn peak [^doubles samples]
  (loop [i 0 largest 0.0]
    (if (= i (alength samples))
      largest
      (recur (inc i) (max largest (Math/abs (aget samples i)))))))

(defn analyze [^doubles samples]
  (let [{:keys [status frequency-hz confidence]} (shape/analyze-cycle samples sample-rate (:band spec)
                                                                      (:points spec) (:min-confidence spec))]
    {:status status :hz frequency-hz :confidence confidence
     :aperiodicity (- 1.0 confidence)}))

(defn measured-dips [^doubles samples frequencies]
  (let [dist (ns-resolve 'tolglow.audio.shape 'difference)
        {:keys [max-lag]} (shape/analysis-plan :full sample-rate)
        cmnd (double-array (inc max-lag))]
    (loop [lag 1 total 0.0]
      (when (<= lag max-lag)
        (let [d (double (dist samples max-lag lag))
              total (+ total d)]
          (aset cmnd lag (if (zero? total) 1.0 (/ (* d lag) total)))
          (recur (inc lag) total))))
    (mapv (fn [hz]
            (let [near (Math/round (/ sample-rate hz))
                  lag (apply min-key #(aget cmnd %) (range (- near 16) (+ near 17)))]
              {:near-hz hz :lag lag :aperiodicity (aget cmnd lag)
               :local-minimum? (<= (aget cmnd lag) (min (aget cmnd (dec lag)) (aget cmnd (inc lag))))}))
          frequencies)))

(defn investigate [bpm offset stems job mixed]
  (let [bar (:bar mixed)
        ^doubles job-samples (:samples job)
        tail-end (:tail-end job)
        tail-start (- tail-end (alength job-samples))
        {:keys [max-lag min-lag]} (shape/analysis-plan :full sample-rate)
        start (- tail-end (* 2 max-lag))
        ^doubles yin-input (Arrays/copyOfRange job-samples (int (- start tail-start)) (alength job-samples))
        {:keys [lag aperiodicity]} (shape/yin yin-input min-lag max-lag)
        played (filterv #(= bar (:bar %)) stems)
        peak-bound (reduce + (map #(peak (mix-stems tail-start (alength job-samples) [%])) played))
        isolated (into (sorted-map)
                       (for [[key ids] groups
                             :let [subset (filterv (comp (set ids) :id) played)
                                   tail (mix-stems tail-start (alength job-samples) subset)
                                   yin-tail (Arrays/copyOfRange ^doubles tail (int (- start tail-start)) (alength ^doubles tail))]]
                         [key (cond-> (assoc (analyze tail) :rms (rms yin-tail))
                                (#{:a-and-d :e-and-a} key)
                                (assoc :dips (measured-dips yin-tail [110.0 55.0 36.7])))]))]
    (require-equal [:played-tail-contained bpm offset bar] true
                   (every? #(<= (:start %) start (dec tail-end) (dec (:stop %))) played))
    (require-equal [:no-clipping-possible bpm offset bar] true (< peak-bound 1.0))
    (require-equal [:job-yin bpm offset bar] (:confidence mixed) (- 1.0 aperiodicity))
    (doseq [{:keys [id hz]} played]
      (let [estimate (get isolated id)]
        (require-equal [:isolated-status bpm offset bar id] :ok (:status estimate))
        (require-equal [:isolated-within-1hz bpm offset bar id] true (< (Math/abs (- hz (:hz estimate))) 1.0))))
    {:bpm bpm :offset-ms offset :bar bar
     :expected-latest-hz (:hz (peek played)) :sounding-hz (mapv :hz played)
     :yin-samples [start tail-end] :job-samples [tail-start tail-end] :max-possible-peak peak-bound
     :mixed (assoc (dissoc mixed :bar) :aperiodicity aperiodicity :lag lag :rms (rms yin-input))
     :mixed-dips (measured-dips yin-input [146.83 110.0 82.41 55.0 36.7])
     :isolated isolated}))

(defn run [mode path]
  (let [rows (reference-rows path)]
    (require-equal :reference-row-count (if (= mode "guard") 33 3) (count rows))
    (doseq [[bpm cases] (sort-by key (group-by :bpm rows))]
      (let [{:keys [samples stems]} (source bpm)
            checked
            (for [{:keys [offset-ms windows]} cases]
              (let [jobs (replay-jobs samples bpm offset-ms)
                    actual (mapv (comp result shape/finish-job) jobs)
                    played (filterv (comp even? :bar) actual)]
                (require-equal [:published-replay bpm offset-ms] windows actual)
                (doseq [[job mixed] (map vector jobs actual)
                        :when (and (even? (:bar mixed)) (= :low-confidence (:status mixed)))]
                  (println (pr-str (assoc (investigate bpm offset-ms stems job mixed) :mode mode))))
                {:windows (count actual)
                 :played (count played)
                 :low-confidence (count (filter #(= :low-confidence (:status %)) played))
                 :within-1hz-of-last-pluck (count (filter #(< (Math/abs (- 110.0 (:hz %))) 1.0) played))
                 :pitch-buckets (frequencies (map #(Math/round (double (:hz %))) played))}))]
        (println (pr-str (assoc (apply merge-with (fn [a b] (if (map? a) (merge-with + a b) (+ a b))) checked)
                                :bpm bpm :mode mode :proof :published-replay-and-exact-job-tail-match)))))))

(run (first *command-line-args*) (second *command-line-args*))
