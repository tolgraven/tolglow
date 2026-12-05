(require '[afterglow.control.model :as control]
         '[clojure.data.json :as json]
         '[clojure.string :as str]
         '[tolglow.agent-observation :as ao]
         '[tolglow.automation.red-show :as red-show]
         '[tolglow.show :as show])

(def cases (atom (sorted-map)))

(def baselines (atom []))

(def profiles [:tick :compact :full])

(def hold-path ["humans" "holds"])

(def projection-keys ["id" "token" "digest" "blocks"])

(def repl-source {:adapter :repl :session-id "private-repl-session"
                  :device-id "private-repl-device" :operator-id "private-repl-operator"})

(def push-source {:adapter :push-3 :session-id "private-push-session"
                  :device-id "private-push-device" :operator-id "private-push-operator"})

(def touch-source {:adapter :x-touch :session-id "private-x-touch-session"
                   :device-id "private-x-touch-device" :operator-id "private-x-touch-operator"})

(def authority {:operator-id :private-authority})

(def effect
  {:id :wash :version 1 :category :light
   :params (zipmap [:level :accent :opacity]
                   (repeat {:type :number :default 0.1 :bounds [0.0 1.0]}))
   :outputs {:dimmer {:op :param :key :level}}})

(defn create-runtime []
  (show/create-runtime
   {:workspace-options nil
    :workers 1
    :sink {:send! (fn [_ _])}
    :model (control/new-show
            {:show-id :hold-evidence
             :transport {:playing? true :beat 0.0 :bpm 120.0}
             :registry {:effects {:wash effect}
                        :cues {:wash {:id :wash :effect-id :wash :version 1}}}
             :rig {:fixtures [{:id :front-wash :universe 1 :address 1 :channels {:dimmer 1}}]}})}))

(defn check! [clause actual expected]
  (when-not (= expected actual)
    (throw (ex-info (name clause) {:actual actual :expected expected}))))

(defn accepted! [reply]
  (let [receipt (deref reply 2000 ::timeout)]
    (when-not (= :accepted (:status receipt))
      (throw (ex-info "Owner refused command" {:receipt receipt})))
    receipt))

(defn issue! [rt time payload]
  (let [reply (show/submit! rt :command payload authority)]
    (show/tick! rt time)
    (accepted! reply)))

(defn issue-batches! [rt start payloads]
  (vec
   (mapcat
    (fn [i batch]
      (let [replies (mapv #(show/submit! rt :command % authority) batch)]
        (show/tick! rt (+ start i))
        (mapv accepted! replies)))
    (range) (partition-all 16 payloads))))

(defn launch []
  {:op :cue/launch :cue-id :wash :launch {:mode :persistent} :source repl-source})

(defn options [profile]
  {:profile profile :session (str "hold-evidence-" (name profile))})

(defn sanitize! [wire]
  (assert (not (str/includes? wire "private-")) "The observation leaked an owner identifier")
  wire)

(defn capture! [label profile envelope]
  (let [wire (sanitize! (ao/encode envelope))
        parsed (json/read-str wire)
        hold-change (when-let [changes (seq (filter #(= "humans" (get-in % [1 0])) (get parsed "changes")))]
                      (ao/canonical-json (vec changes)))]
    (when profile
      (assert (<= (ao/estimate-tokens wire) (ao/caps profile)) (str label " exceeds wire estimate")))
    (swap! cases assoc label
           {:wire wire
            :cap (when profile (ao/caps profile))
            :sections (if-let [human (get parsed "humans")]
                        {"humans" {:text (ao/canonical-json human) :budget (ao/section-budget profile "humans")}}
                        {})
            :changes (when hold-change {"humans" hold-change})
            :rows (when (contains? parsed "rows") (ao/canonical-json (get parsed "rows")))})
    parsed))

(defn expected-destination [{:keys [target instance-id param variable]}]
  (case target
    :param (str instance-id "/" (name param))
    :opacity (str instance-id "/opacity")
    :variable (str "var/" (name variable))))


(defn expected-rows [rt]
  (let [holds (:holds (show/schedule rt))]
    (check! :studio-scheduler-hold-parity (get-in (show/snapshot rt) [:schedule :holds]) holds)
    (->> holds
         (map (fn [{:keys [destination touched-beat released-beat until-beat source]}]
                (cond-> {"dest" (expected-destination destination)
                         "by" (or (some-> source :adapter name) "unknown")
                         "target" (name (:target destination))
                         "since_beat" touched-beat}
                  (some? released-beat) (assoc "released_beat" released-beat)
                  (some? until-beat) (assoc "until_beat" until-beat))))
         (sort-by (juxt #(get % "dest") #(get % "target")))
         vec)))


(defn numeric-equal?
  "Compare transport values when one document uses JSON number canonicalization."
  [a b]
  (= (ao/canonical-json a) (ao/canonical-json b)))


(defn assert-rows! [observed expected]
  (assert (numeric-equal? observed expected)
          (str "Hold row mismatch: " (pr-str (take 4 observed)) " vs " (pr-str (take 4 expected)))))


(def proof-dir (or (System/getenv "TOL849_PROOF_DIR") "/tmp/tolglow-849-tick-proof"))

(def comparisons (atom []))

(def timings (atom (sorted-map)))

(def fixture-ids
  (let [trace (json/read-str (slurp (str proof-dir "/fixture-ids.json")))]
    (into {} trace)))

(defn fixture-reader [rt fixture]
  (assoc rt :id (get fixture-ids fixture)))

(defn capture-snapshot! [rt fixture name profiles]
  (let [reader (fixture-reader rt fixture)
        committed @(:state rt)]
    (swap! comparisons conj [reader committed name profiles])
    (into {} (for [profile profiles]
               [profile (capture! (str name "-after-" (clojure.core/name profile)) profile
                                  (show/agent-observation reader committed (options profile)))]))))

(defn legacy-receipts! []
  (load-file (str proof-dir "/baseline-agent-observation.clj"))
  (doseq [[candidate committed name profiles] @comparisons
          profile profiles]
    (let [reader (assoc candidate :agent-observations (ao/create-store {:salt "tick-proof"}))]
      (capture! (str name "-before-" (clojure.core/name profile)) profile
                (show/agent-observation reader committed (options profile))))))

(defn weighted-estimate [envelope]
  (let [wire (ao/encode envelope)
        digits (+ (count (re-seq #"[0-9]" wire))
                  (count (re-seq #"[a-fA-F]" (get envelope "token")))
                  (count (re-seq #"[a-fA-F]" (get-in envelope ["id" "runtime"]))))]
    (quot (+ (ao/utf8-size wire) (* 2 digits) 2) 3)))

(defn compare-generated-identities! [rt label baseline]
  (doseq [[suffix id] [["digit-runtime" "00000000-0000-4000-8000-000000000000"]
                       ["alpha-runtime" "aaaaaaaa-aaaa-4aaa-aaaa-aaaaaaaaaaaa"]]]
    (let [reader (assoc rt :id id :agent-observations (ao/create-store {:salt "identity-probe"}))
          sample (capture! (str label "-" suffix "-after-tick") :tick
                           (show/agent-observation reader (options :tick)))]
      (check! :unchanged-fit-across-ids (ao/sections-of sample) (ao/sections-of baseline))
      (check! :same-content-digest-across-ids (get sample "digest") (get baseline "digest")))))

(defn read-basis-page [rt basis path offset limit]
  (let [page (show/agent-observation-page rt path
                                         (assoc (options :tick) :base (get basis "token")
                                                :offset offset :limit limit))]
    (check! :basis-identity (select-keys page projection-keys) (select-keys basis projection-keys))
    page))

(defn recover-tick-page! [rt label basis expected-holds]
  (let [run-inline (get-in basis ["run" "rows"])
        run-page (read-basis-page rt basis ["run"] (count run-inline) 256)
        hold-inline (get-in basis ["humans" "holds"])
        held-a (read-basis-page rt basis hold-path (count hold-inline) 256)
        held-b (read-basis-page rt basis hold-path (+ (count hold-inline) (count (get held-a "rows"))) 256)
        expected-ids (set (map str (keys (get-in @(:state rt) [:model :instances]))))]
    (check! :all-running-rows-recover
            (set (keys (into run-inline (get run-page "rows"))))
            expected-ids)
    (check! :run-page-total (get run-page "total") (count expected-ids))
    (check! :hold-page-total (get held-a "total") (count expected-holds))
    (assert-rows! (into [] cat [hold-inline (get held-a "rows") (get held-b "rows")])
                  expected-holds)
    (capture! (str label "-run-continuation") nil run-page)
    (capture! (str label "-hold-continuation") nil held-a)
    (when (seq (get held-b "rows"))
      (capture! (str label "-hold-continuation-tail") nil held-b))))

(defn continuation! [rt label previous fresh]
  (let [delta (capture! label :tick
                        (show/agent-observation rt
                                                (assoc (options :tick) :base (get previous "token"))))
        rebuilt (ao/apply-delta (ao/sections-of previous) delta)]
    (check! :small-delta-remains-delta (get delta "kind") "delta")
    (check! :continues-supplied-base (get delta "base") (get previous "token"))
    (check! :valid-reconstruction (get delta "digest")
            (ao/digest {"blocks" (get delta "blocks")
                        "sections" (select-keys rebuilt ao/dynamic-sections)}))
    (check! :same-as-fresh-snapshot rebuilt (ao/sections-of fresh))
    (check! :matches-fresh-digest (get delta "digest") (get fresh "digest"))
    delta))

(defn sweep-real-owner []
  (let [rt (create-runtime)
        reader (fixture-reader rt "sweep")]
    (try
      (show/tick! rt 0)
      (loop [n 1 previous nil]
        (when (<= n 16)
          (let [now (+ 800 (* 5 n))
                id (:instance-id (issue! rt now (launch)))
                label (format "sweep-%02d" n)]
            (issue! rt (+ now 2) {:op :param/set :instance-id id :param :level :value 0.35 :source push-source})
            (let [after (get (capture-snapshot! rt "sweep" label (if (= n 5) profiles [:tick])) :tick)]
              (assert (<= (weighted-estimate after) 800))
              (when (= n 5)
                (assert (< (count (get-in after ["run" "rows"])) n))
                (recover-tick-page! reader label after (expected-rows rt))
                (compare-generated-identities! rt label after)
                (continuation! reader "sweep-05-small-delta" previous after))
              (recur (inc n) after)))))
      (finally (show/stop! rt)))))

(defn dense-real-owner []
  (let [rt (create-runtime)
        reader (fixture-reader rt "dense")]
    (try
      (show/tick! rt 0)
      (let [ids (mapv :instance-id (issue-batches! rt 1 (repeat 96 (launch))))
            variables (mapv #(keyword (format "wash-floor-group-%02d" %)) (range 32))
            variable-write (fn [v source] {:op :variable/set :variable v :value 0.42 :source source})]
        (issue-batches! rt 300
                        (concat
                         (mapcat (fn [id]
                                   [{:op :param/set :instance-id id :param :level :value 0.37 :source push-source}
                                    {:op :param/set :instance-id id :param :opacity :value 0.48 :source push-source}
                                    {:op :instance/opacity-set :instance-id id :value 0.62 :source touch-source}])
                                 ids)
                         (map #(variable-write % repl-source) variables)))
        (let [expected (expected-rows rt)
              before (get (capture-snapshot! rt "dense" "dense-holds-before" profiles) :tick)]
          (check! :committed-hold-count (count expected) 320)
          (recover-tick-page! reader "dense-holds-before" before expected)
          (compare-generated-identities! rt "dense-holds-before" before)
          (let [last-destination (get (peek expected) "dest")]
            (check! :mutation-off-page last-destination (str "var/" (name (peek variables))))
            (issue! rt 375 (variable-write (peek variables) push-source))
            (let [fresh (get (capture-snapshot! rt "dense" "dense-holds-off-page-edit" [:tick]) :tick)
                  delta (continuation! reader "dense-hidden-edit-small-delta" before fresh)]
              (assert (some #{"human"} (get delta "wake")))
              (assert (some #(= ["humans" "holds_source"] (get % 1)) (get delta "changes")))))))
      (finally (show/stop! rt)))))

(defn seeded-red-2023 []
  (let [rt (show/create-runtime {:model (red-show/model) :workspace-options nil :workers 1
                                 :sink {:send! (fn [_ _])}})]
    (try
      (show/tick! rt 0.0)
      (let [reply (show/submit! rt :auto (red-show/auto-config 217))]
        (show/tick! rt 125.0)
        (accepted! reply))
      (doseq [i (range 2 33)] (show/tick! rt (* i 125.0)))
      (capture-snapshot! rt "red" "red-2023-frame-33" profiles)
      (finally (show/stop! rt)))))

(defn summary-of-ms [nanoseconds]
  (let [ordered (vec (sort nanoseconds))
        last-index (dec (count ordered))]
    (into {}
          (for [[label fraction] [[:median 0.5] [:p95 0.95]]]
            [label (/ (nth ordered (int (Math/ceil (* fraction last-index)))) 1000000.0)]))))

(defn worker-sample! [version label before after]
  (let [[runtime committed] after
        reader (assoc runtime :agent-observations (ao/create-store {:salt "timing"}))
        base (when before (show/agent-observation reader (second before) (options :tick)))
        opts (cond-> (options :tick) base (assoc :base (get base "token")))
        observed #(show/agent-observation reader committed opts)
        clock (java.lang.management.ManagementFactory/getThreadMXBean)]
    (check! :same-observation-kind-in-timing (get (observed) "kind") (if base "delta" "snapshot"))
    (dotimes [_ 10] (observed))
    (let [samples (vec (repeatedly 20
                                  (fn []
                                    (let [wall (System/nanoTime)
                                          cpu (.getCurrentThreadCpuTime clock)]
                                      (observed)
                                      [(- (System/nanoTime) wall)
                                       (- (.getCurrentThreadCpuTime clock) cpu)]))))]
      (swap! timings assoc-in [version label]
             {:wall-ms (summary-of-ms (map first samples))
              :thread-cpu-ms (summary-of-ms (map second samples))}))))

(defn worker-timing! [version]
  (let [states (into {} (map (fn [[rt committed label]] [label [rt committed]])) @comparisons)]
    (worker-sample! version "red-snapshot" nil (states "red-2023-frame-33"))
    (worker-sample! version "five-hold-snapshot" nil (states "sweep-05"))
    (worker-sample! version "five-hold-delta" (states "sweep-04") (states "sweep-05"))
    (worker-sample! version "dense-snapshot" nil (states "dense-holds-before"))
    (worker-sample! version "dense-edit-delta" (states "dense-holds-before")
                    (states "dense-holds-off-page-edit"))))

(try
  (sweep-real-owner)
  (dense-real-owner)
  (seeded-red-2023)
  (worker-timing! "candidate-first")
  (legacy-receipts!)
  (doseq [[label sample] @cases
          :let [old-label (str/replace label "-after-" "-before-")
                old-sample (get @cases old-label)]
          :when (and (not= label old-label) old-sample)]
    (check! :wire-exactly-equal (:wire sample) (:wire old-sample)))
  (worker-timing! "a58-first")
  (worker-timing! "a58-second")
  (load-file (str proof-dir "/candidate-agent-observation.clj"))
  (worker-timing! "candidate-second")
  (println "Layout-reuse candidate is byte-identical to the a58 source on paired snapshots and reconstructs matched deltas.")
  (finally
    (spit (str proof-dir "/trace.json") (ao/canonical-json @cases) :encoding "UTF-8")
    (spit (str proof-dir "/worker-timing.json") (ao/canonical-json @timings) :encoding "UTF-8")
    (shutdown-agents)))
