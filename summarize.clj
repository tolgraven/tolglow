(require '[clojure.edn :as edn] '[clojure.java.io :as io])
(def raw (with-open [r (io/reader (first *command-line-args*))]
           (mapv edn/read-string (line-seq r))))
(def rows (filterv :round raw))
(def ids [:bass :bass-fine :full :low-mid :mid :sub])
(def inputs [[70.0 1] [70.0 2] [180.0 1] [180.0 2]])
(def cells (group-by (juxt :mode :bpm :seq) rows))
(assert (= 768 (count rows)))
(assert (= 8 (count cells)))
(doseq [[mode group] (group-by :mode rows)
        :let [rotation (if (= "one" mode) 0 1)]
        [n {:keys [bpm seq round order reference candidate per-lfo]}] (map-indexed vector group)
        :let [index (mod (+ (mod n 4) round rotation) 4)]]
  (assert (= round (quot n 4)))
  (assert (= [bpm seq] (inputs index)))
  (assert (= order (if (even? (+ rotation round index)) [:reference :candidate] [:candidate :reference])))
  (assert (= [reference candidate] (mapv #(reduce + (vals (per-lfo %))) [:reference :candidate]))))
(defn pct [observations p]
  (let [sorted (vec (sort observations))
        i (* p (dec (count sorted)))
        a (long (Math/floor i)) b (long (Math/ceil i))]
    (+ (sorted a) (* (- i a) (- (sorted b) (sorted a))))))
(defn brev [ns] (double (/ ns 1000.0)))
(defn stat [numbers]
  {:median-us (brev (pct numbers 0.5))
   :q1-us (brev (pct numbers 0.25)) :q3-us (brev (pct numbers 0.75))
   :positive (count (filter pos? numbers))})
(defn deltas [row]
  (let [per-lfo (:per-lfo row)
        by-band (into {} (map (fn [id] [id (- (get-in per-lfo [:reference id]) (get-in per-lfo [:candidate id]))]) ids))]
    (assoc by-band :batch (- (:reference row) (:candidate row))
           :bass-sub (reduce + (map by-band [:bass :bass-fine :sub])))))
(defn summarize [samples]
  (let [work (mapv deltas samples)]
    (into (sorted-map) (for [k (concat [:batch :bass-sub] ids)] [k (stat (map k work))]))))
(prn {:pairs (count rows) :callbacks (* (count rows) 12)
      :jvms (mapv #(select-keys % [:mode :java :clojure :processors]) (filter :java raw))})
(doseq [[[mode bpm bar] group] (sort-by key cells)]
  (assert (= 96 (count group)))
  (prn {:run mode :bpm bpm :bar bar
        :reference-median-us (brev (pct (map :reference group) 0.5))
        :candidate-median-us (brev (pct (map :candidate group) 0.5))
        :savings (summarize group)}))
(doseq [[mode group] (sort-by key (group-by :mode rows))]
  (prn {:run mode :all-inputs (summarize group)}))
(prn {:pooled (summarize rows)})
