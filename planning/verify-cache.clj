(load-file (str (java.io.File. (.getParentFile (java.io.File. *file*)) "count-plans.clj")))
(require '[tolglow.clock :as clock]
         '[tolglow.knobs :as knobs]
         '[tolglow.persistence :as files])

(defn display-motion [m]
  (let [k (get-in m [:knobs :knobs "k"])]
    [(knobs/output-level m k link) (knobs/output-velocity m k link)]))

(defn approx= [x y] (< (Math/abs (- (double x) (double y))) 1.0e-9))

(let [original follower/plan
      calls (atom 0)
      expect-cache? (= "1" (System/getenv "TOL937_EXPECT_CACHE"))
      one-plan-phases #{:restore-submit :link-edit}
      measure (fn [phase f]
                (let [before @calls
                      result (f)
                      n (- @calls before)]
                  (prn phase {:plans n})
                  (when expect-cache?
                    (assert (= (if (one-plan-phases phase) 1 0) n) (str "unexpected count at " phase)))
                  result))
      live (runtime)
      comparison (runtime)]
  (try
    (with-redefs [follower/plan (fn [& args]
                                 (swap! calls inc)
                                 (apply original args))]
      (doseq [rt [live comparison]]
        (prepare! rt)
        (owner-step! rt 100 (turn 1.0))
        (doseq [t (range 120 300 20)] (owner-step! rt t nil)))
      (let [before (measure :projection-before #(display-motion (model live)))
            _ (measure :live-snapshot-before #(show/snapshot live))
            m (model live)
            offset 8.0]
        (measure :rebase #(swap! (:state live) update :model clock/rebase
                                 {:beat (+ (get-in m [:transport :beat]) offset) :time-ms (:time-ms m)}))
        (let [after (measure :projection-after-rebase #(display-motion (model live)))
              _ (measure :live-snapshot-after-rebase #(show/snapshot live))]
          (assert (every? true? (map approx= before after))))
        (let [source (measure :freeze #(files/write-string (model live)))
              saved-motion (get-in (files/read-string source) [:model :knobs :knobs "k" :motion "level"])
              receipt (measure :restore-submit #(show/submit! live :import {:source source}))]
          (assert (empty? (meta saved-motion)))
          (prn :saved-motion-keys (sort (keys saved-motion)))
          (measure :restore-tick #(show/tick! live 280))
          (assert (= :accepted (:status (deref receipt 1000 :missing))) (pr-str @receipt))
          (assert (= 1 (:epoch (model live))))
          (let [restored (measure :projection-after-restore #(display-motion (model live)))]
            (assert (every? true? (map approx= before restored)))))
        (doseq [t (range 300 500 20)]
          (measure :restored-owner-motion-frame #(owner-step! live t nil))
          (owner-step! comparison t nil)
          (assert (approx= (:level (sample live)) (:level (sample comparison)))))
        (let [edited (assoc-in link [:envelope :attack :beats] 2)
              before (display-motion (model live))]
          (measure :link-edit #(owner-step! live 480 {:op :knob/link :knob-id "k" :link edited}))
          (let [after (measure :projection-after-link-edit #(display-motion (model live)))]
            (assert (every? true? (map approx= before after)))))))
    (finally
      (show/stop! comparison)
      (show/stop! live))))
