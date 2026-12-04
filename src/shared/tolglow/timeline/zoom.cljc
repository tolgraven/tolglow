(ns tolglow.timeline.zoom
  "The discrete timeline windows shared by the show owner and Studio.")

(def default-bars 8)

(def ^:private bar-steps (mapv #(hash-map :bars %) [1 2 4 8 16 32]))

(def ^:private phrase-steps (mapv #(hash-map :phrases %) [1 2 4 8 16 32 64 128 256]))

(defn- choices [request {:keys [bars-per-phrase]} direction]
  (let [bars (fn [{:keys [bars phrases]}]
               (or bars (when bars-per-phrase
                          #?(:clj (*' phrases bars-per-phrase)
                             :cljs (* phrases bars-per-phrase)))))]
    (when-let [span (bars request)]
      (let [steps (if bars-per-phrase
                    (into bar-steps (filter #(> (bars %) (:bars (peek bar-steps)))) phrase-steps)
                    bar-steps)]
        (case direction
          :in (filterv #(< (bars %) span) (rseq steps))
          :out (filterv #(> (bars %) span) steps))))))

(defn zoom
  "The next narrower or wider window, or nil at the end of the range."
  [request meter direction]
  (first (choices request meter direction)))

(defn step
  "Move up to the requested number of stops, closer for positive steps."
  [request meter steps]
  (if (zero? steps)
    request
    (let [closer? (pos? steps)
          windows (choices request meter (if closer? :in :out))]
      (if (seq windows)
        (let [limit (count windows)
              distance (if closer? (min steps limit) (- (max steps (- limit))))]
          (nth windows (dec distance)))
        request))))

(defn overview? [{:keys [bars]}]
  (> bars (:bars (peek bar-steps))))
