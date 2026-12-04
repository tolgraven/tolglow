(ns tolglow.integrations.live-capture-test
  "Capture to Live from a real show runtime (#671, #680): one validated
  command from the REPL and Studio sets the capture tracks up, writes the
  phrase as a clip and focuses it; clip playback from the capture track comes
  back through the running Live bridge into the capture decoder, never also
  into the pad mappings; and the MIDI layout and capture tracks are saved
  with the show. Live is tolglow.integrations.fake-live behind the bridge's
  companion transport; no Live, Max or MIDI device is used."
  (:require [afterglow.control.model :as control]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [tolglow.connections :as connections]
            [tolglow.integrations.fake-live :as fake]
            [tolglow.integrations.live-capture :as live-capture]
            [tolglow.integrations.live-connection :as live]
            [tolglow.integrations.live-devices :as devices]
            [tolglow.integrations.live-runs :as runs]
            [tolglow.integrations.live-sync :as live-sync]
            [tolglow.integrations.phrase-clip :as clip]
            [tolglow.persistence :as persistence]
            [tolglow.show :as show]
            [tolglow.studio :as studio])
  (:import [java.io ByteArrayInputStream File]
           [java.net URLEncoder]))

(defn- effect [id]
  {:id id :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(def registry
  {:effects {:wash (effect :wash)}
   :cues {:red {:id :red :effect-id :wash :version 1 :name "Red"}
          :blue {:id :blue :effect-id :wash :version 1 :name "Blue"}
          :amber {:id :amber :effect-id :wash :version 1 :name "Amber"}}})

(def page
  "Red's pad is note 36 in Push's 64 Pads layout, the pitch the capture layout
  also gives the first captured cue: playback must not launch it twice."
  {:id :pads :cells {[0 7] :red [4 7] :blue [0 0] :amber}})

(defn- bridge-factory
  "The Live bridge's companion transport over a simulated Set: Set operations
  and the surface handoff reach the simulated Live (which then forwards MIDI
  as the companion does in that mode, fake/companion-midi), status polls
  answer executed. Every operation is logged."
  [ls requests unreachable?]
  (fn [_]
    (let [inner (fake/transport ls {:json? true})]
      {:open! (fn [_] :bridge) :close! (fn [_])
       :request! (fn [handle id op payload]
                   (swap! requests conj op)
                   (when @unreachable?
                     (throw (ex-info "Connection refused" {:sync/error :live-transport :live/not-sent? true})))
                   (if (or (contains? live/operations op) (#{:handoff :inspect} op))
                     ;; Keyword statuses, as live-transport reads the companion's replies.
                     (update ((:request! inner) handle id op payload) :status keyword)
                     {:id id :status :executed :result {}}))})))

(defn- fixture
  ([] (fixture (fake/create {:tracks [{:name "Bass" :arm? true :input {:port "Keyboard" :channel 1}}]
                             :envelope-lanes? true})))
  ([ls] (fixture ls false))
  ([ls live-runs]
   (let [requests (atom [])
         unreachable? (atom false)
         rt (show/create-runtime
             {:model (control/new-show {:show-id :capture-live :transport {:playing? true :beat 0.0 :bpm 120.0}
                                        :registry registry :pages {:pads page}
                                        :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
              :sink {:send! (fn [_ _])} :workspace-options nil :live-runs live-runs
              :sync-options {:live-factory (bridge-factory ls requests unreachable?)}})]
     {:rt rt :ls ls :requests requests :unreachable? unreachable?
      :manager (connections/sync (:connections rt)) :serial (atom 0)})))

(defn- await-bridge! [manager]
  (let [deadline (+ (System/currentTimeMillis) 10000)]
    (while (and (not (live-sync/bridge-connected? manager)) (< (System/currentTimeMillis) deadline))
      (Thread/sleep 5)))
  (is (live-sync/bridge-connected? manager) "the bridge opened its companion connection"))

(defn- start-bridge! [{:keys [rt manager]}]
  (show/sync-action! rt :configure {:config {:live {:enabled? true}} :page-id "pads"})
  (show/sync-action! rt :start {})
  (await-bridge! manager))

(defn- at! [{:keys [rt manager]} beat]
  ;; 120 BPM: a beat is 500 ms. Drain the bridge, run the owner cycle, let
  ;; receipts settle and run it again.
  (session/flush! manager)
  (show/tick! rt (long (* 500 beat)))
  (session/flush! manager)
  (show/tick! rt (long (* 500 beat))))

(def performer {:adapter :push :session-id "performer"})

(defn- perform!
  "Red from beat 1 at level 0.5, moved to 0.75 at beat 2 and ended at 5;
  blue from 3 to 6. Two bars ending at beat 8."
  [{:keys [rt] :as f}]
  (let [submit! (fn [beat payload] (let [r (show/submit! rt :command payload)] (at! f beat) (deref r 1000 ::missing)))
        red (:instance-id (submit! 1 {:op :cue/launch :cue-id :red :source performer
                                      :launch {:mode :persistent :params {:level 0.5}}}))]
    (submit! 2 {:op :param/set :instance-id red :param :level :value 0.75 :source performer})
    (let [blue (:instance-id (submit! 3 {:op :cue/launch :cue-id :blue :source performer :launch {:mode :persistent}}))]
      (submit! 5 {:op :instance/end :instance-id red :source performer})
      (submit! 6 {:op :instance/end :instance-id blue :source performer}))
    (at! f 8)))

(defn- companion!
  "One MIDI callback from the companion, as Studio's /api/live receives it."
  [{:keys [rt manager serial]} event]
  (show/sync-action! rt :live {:protocol-version 1 :bridge-id "tolglow-m4l"
                               :sync-session-id (sync/active-run-id manager)
                               :event-id (str "companion:" (swap! serial inc)) :kind "midi"
                               :event (merge {:channel 1} event)}))

(deftest capture-status-observes-repl-changes-without-a-frame-and-releases-interest
  (let [{:keys [rt] :as f} (fixture)
        changes (atom 0)
        detach! (show/observe-capture-status! rt #(swap! changes inc))]
    (try
      (start-bridge! f)
      (perform! f)
      (is (zero? @changes) "folding the retrospective buffer does not invalidate the public status")
      (is (nil? (:last (show/capture-projection rt))))
      (let [frame (get-in @(:state rt) [:model :frame-number])
            result (show/send-capture! rt {:focus? false})
            _ (is (= :sent (get-in result [:live :status])))
            view (show/capture-projection rt)
            status (show/capture-action! rt :status {})]
        (is (pos? @changes))
        (is (= frame (get-in @(:state rt) [:model :frame-number])))
        (is (= (select-keys status [:enabled? :last :live]) view))
        (is (= (:capture-id result) (get-in view [:last :capture-id])))
        (is (true? (get-in view [:live :playback :bound?])))
        (detach!)
        (let [before @changes]
          (is (= :executed (:status (show/focus-capture! rt))))
          (is (= before @changes))))
      (finally (detach!) (show/stop! rt)))))

(defn- close? [a b] (and (number? a) (number? b) (<= (Math/abs (- (double a) (double b))) (/ 1.0 16383))))

(defn- companion-callback!
  "One non-MIDI callback from the companion (a clip stop on the capture host)."
  [{:keys [rt manager serial]} {:keys [kind event]}]
  (show/sync-action! rt :live {:protocol-version 1 :bridge-id "tolglow-m4l"
                               :sync-session-id (sync/active-run-id manager)
                               :event-id (str "companion:" (swap! serial inc)) :kind kind :event event}))

(defn- forward!
  "Live plays the events of song beats [from to): each reaches Tolglow only
  if the simulated companion forwards it in its current mode, then the owner
  runs at show beat (+ offset beat)."
  [{:keys [ls] :as f} from to offset]
  (doseq [[beat events] (sort-by key (group-by :song-beat (fake/playback ls from to)))]
    (doseq [e events]
      (when-let [out (fake/companion-midi ls (dissoc e :song-beat))]
        (companion! f (update out :type name))))
    (at! f (+ offset beat))))

(defn- capture-instances
  "Running instances the capture decoder or a pad launched: [cue-id adapter]."
  [rt]
  (vec (sort (for [[_ i] (get-in @(:state rt) [:model :instances])
                   :when (and (= :running (:phase i)) (= :ableton (get-in i [:source :type])))]
               [(:cue-id i) (get-in i [:source :adapter])]))))

(defn- note!
  "One note the companion forwards from its track, as Live plays it."
  [{:keys [ls] :as f} type pitch]
  (when-let [out (fake/companion-midi ls {:type type :note pitch :velocity (if (= :note-on type) 127 0) :channel 1})]
    (companion! f (update out :type name))))

(defn- history [rt pred]
  (let [{:keys [history history-order]} (get-in @(:state rt) [:model :control])]
    (vec (for [id history-order :let [{:keys [command ack]} (get history id)] :when (pred command ack)]
           [command ack]))))

(defn- request [app method uri & [body query-string]]
  (let [response (app {:request-method method :uri uri :headers {"host" "localhost" "content-type" "application/json"}
                       :query-string query-string
                       :body (ByteArrayInputStream. (.getBytes (if body (json/write-str body) "") "UTF-8"))})]
    (assoc response :json (try (json/read-str (:body response) :key-fn keyword) (catch Exception _ nil)))))

(defn- download-capture [app download-id]
  (is (string? download-id))
  (when (string? download-id)
    (request app :get "/api/capture/last.mid" nil (str "take=" (URLEncoder/encode ^String download-id "UTF-8")))))

(defn- assert-current-download! [rt app {:keys [capture-id download-id]}]
  (let [{:keys [status body headers]} (download-capture app download-id)
        latest (:bytes (show/capture-action! rt :smf {}))]
    (is (= 200 status))
    (is (= "audio/midi" (get headers "Content-Type")))
    (is (= (str "attachment; filename=\"tolglow-capture-" capture-id ".mid\"")
           (get headers "Content-Disposition")))
    (is (= (seq latest) (seq body)))
    body))

(deftest sending-and-downloading-require-the-displayed-take
  (let [{:keys [rt ls manager requests] :as host} (fixture)
        app (studio/handler rt)
        send! (fn [take]
                (request app :post "/api/capture/send"
                         {:runtime-id (:id rt) :expected-epoch (:epoch (show/snapshot rt))
                          :download-id (:download-id take) :capture? false}))]
    (try
      (start-bridge! host)
      (perform! host)
      (let [first-take (show/capture-phrase! rt {:bars 2 :end-beat 8})
            displayed (:last (show/capture-projection rt))
            first-midi (assert-current-download! rt app displayed)
            second-take (show/capture-phrase! rt {:bars 1 :end-beat 8})
            current (:last (show/capture-projection rt))]
        (is (= :captured (:status first-take) (:status second-take)))
        (is (= [1 2] (mapv :capture-id [displayed current])))
        (is (not= (:download-id displayed) (:download-id current)))
        (testing "a delayed panel cannot send or download the superseded take"
          (session/flush! manager)
          (let [before @requests
                readout (show/capture-projection rt)]
            (doseq [response [(send! displayed) (download-capture app (:download-id displayed))]]
              (is (= [409 "capture-superseded"] [(:status response) (get-in response [:json :details :code])])))
            (session/flush! manager)
            (is (= before @requests) "stale selection performs no companion operation")
            (is (= readout (show/capture-projection rt)))))
        (testing "a current selection downloads and sends the same phrase"
          (let [midi (assert-current-download! rt app current)
                sent (send! current)
                {:keys [track-id slot-index clip-id]} (get-in sent [:json :live :clips 0])
                track (some #(when (= track-id (:track-id %)) %) (:tracks @ls))
                written (get-in track [:slots slot-index :clip])
                notes #(frequencies (map (juxt :pitch (comp double :start) (comp double :duration) :velocity) (:notes %)))]
            (is (not= (seq first-midi) (seq midi)))
            (is (= [200 "sent" (:capture-id current)]
                   [(:status sent) (get-in sent [:json :live :status]) (get-in sent [:json :live :capture-id])]))
            (is (and (string? clip-id) (= clip-id (:selected @ls))))
            (is (= (:capture-id current) (get-in (show/capture-projection rt) [:last :capture-id])))
            (when (and (= 200 (:status sent)) (bytes? midi))
              (is (= (notes (clip/smf->clip midi)) (notes written)))))))
      (finally (show/stop! rt)))))

(deftest a-replaced-studio-session-cannot-start-a-live-capture-operation
  (let [{:keys [rt requests] :as host} (fixture)
        app (studio/handler rt)
        identity #(hash-map :runtime-id (:id rt) :expected-epoch (:epoch (show/snapshot rt)))
        post (fn [operation payload] (request app :post (str "/api/capture/" (name operation)) payload))]
    (try
      (at! host 0)
      (let [saved (show/export-show-source rt)
            retired (identity)
            delayed {:setup retired :send (assoc retired :capture? false)
                     :focus (assoc retired :clip-id "clip:from-retired-session")}
            loaded (show/submit! rt :import {:source saved})]
        (show/tick! rt 1000)
        (is (= :accepted (:status (deref loaded 5000 nil))))
        (let [restored (assoc host :manager (connections/sync (:connections rt)))
              current (identity)]
          (is (= (inc (:expected-epoch retired)) (:expected-epoch current)))
          (start-bridge! restored)
          (perform! restored)
          (is (= :captured (:status (show/capture-phrase! rt))))
          (let [before (frequencies (filter live/operations @requests))
                readout (show/capture-projection rt)]
            (doseq [[operation payload] delayed]
              (let [response (post operation payload)]
                (is (= [409 "stale-show-session"] [(:status response) (get-in response [:json :details :code])])
                    (str operation " from before the import"))))
            (is (= before (frequencies (filter live/operations @requests))))
            (is (= (select-keys (:live readout) [:setup :sent :focus])
                   (select-keys (:live (show/capture-projection rt)) [:setup :sent :focus]))))
          (is (true? (get-in (post :setup current) [:json :ready?])))
          (let [sent (post :send (assoc current :capture? false :focus? false))
                clip-id (get-in sent [:json :live :clips 0 :clip-id])]
            (is (= [200 "sent"] [(:status sent) (get-in sent [:json :live :status])]))
            (is (string? clip-id))
            (is (= "executed" (get-in (post :focus (assoc current :clip-id clip-id)) [:json :status]))))))
      (finally (show/stop! rt)))))

(deftest a-restarted-show-cannot-send-the-previous-epochs-take
  (let [{:keys [rt manager requests] :as host} (fixture)
        app (studio/handler rt)
        writes #(count (filter #{:write-clip :extend-clip} @requests))
        send! (fn [epoch id]
                (request app :post "/api/capture/send"
                         {:runtime-id (:id rt) :expected-epoch epoch :download-id id :capture? false}))]
    (try
      (at! host 0)
      (start-bridge! host)
      (perform! host)
      (let [take (show/capture-phrase! rt)
            project (show/capture-projection-at-commit rt)
            epoch (:epoch (show/snapshot rt))
            id (get-in (project @(:state rt)) [:last :download-id])
            restarted (show/submit! rt {:op :show/restart})]
        (is (= 1 (:capture-id take)))
        (is (string? id))
        (at! host 10)
        (is (= :accepted (:status (deref restarted 2000 nil))))
        (is (= (inc epoch) (:epoch (show/snapshot rt))))
        (is (nil? (:last (project @(:state rt)))) "a queued Studio readout also loses the retired take")
        (is (nil? (:last (show/capture-action! rt :status {}))))
        (is (nil? (get-in (request app :get "/api/capture") [:json :last])))
        (is (= 409 (:status (request app :get "/api/capture/last.mid"))))
        (is (= 409 (:status (request app :post "/api/capture/send" {:capture? false}))))
        (session/flush! manager)
        (let [before @requests
              sent (send! epoch id)
              file (download-capture app id)]
          (is (= [409 "stale-show-session"] [(:status sent) (get-in sent [:json :details :code])]))
          (is (= [409 "capture-superseded"] [(:status file) (get-in file [:json :details :code])]))
          (session/flush! manager)
          (is (= before @requests)))
        (is (zero? (writes)) "the retired take never reaches the Live Set")
        (perform! host)
        (let [fresh (show/capture-phrase! rt)
              new-epoch (:epoch (show/snapshot rt))]
          (is (= (inc (:capture-id take)) (:capture-id fresh)))
          (assert-current-download! rt app (:last (show/capture-projection rt)))
          (is (= 200 (:status (request app :get "/api/capture/last.mid"))))
          (session/flush! manager)
          (let [before @requests]
            (doseq [response [(send! new-epoch id) (download-capture app id)]]
              (is (= [409 "capture-superseded"] [(:status response) (get-in response [:json :details :code])])))
            (session/flush! manager)
            (is (= before @requests)))
          (let [sent (show/send-capture! rt {:capture? false :focus? false})]
            (is (= :sent (get-in sent [:live :status])))
            (is (= (:capture-id fresh) (get-in sent [:live :capture-id])))
            (is (pos? (writes))))))
      (finally (show/stop! rt)))))

(deftest capture-projection-summarizes-a-take-only-when-frozen
  (let [{:keys [rt] :as host} (fixture)
        summary @#'show/capture-summary
        calls (atom 0)]
    (try
      (perform! host)
      (let [take (show/capture-phrase! rt)
            committed @(:state rt)
            later (update-in committed [:model :epoch] inc)]
        (is (= :captured (:status take)))
        (with-redefs-fn {#'show/capture-summary (fn [runtime entry] (swap! calls inc) (summary runtime entry))}
          (fn []
            (let [project (show/capture-projection-at-commit rt)]
              (is (= 1 @calls))
              (dotimes [_ 3]
                (is (= (:capture-id take) (get-in (project committed) [:last :capture-id])))
                (is (nil? (:last (project later)))))
              (is (= 1 @calls))))))
      (finally (show/stop! rt)))))

(deftest a-restart-during-live-setup-refuses-the-pending-write
  (doseq [fresh? [false true]]
    (let [{:keys [rt requests] :as host} (fixture)
          app (studio/handler rt)
          ready (promise)
          resume (promise)
          setup! live-capture/setup!]
      (try
        (start-bridge! host)
        (perform! host)
        (when-not fresh? (show/capture-phrase! rt))
        (with-redefs [live-capture/setup! (fn [& args]
                                           (let [verdict (apply setup! args)]
                                             (deliver ready (:ready? verdict))
                                             (when (= ::timeout (deref resume 10000 ::timeout))
                                               (throw (ex-info "Setup did not resume" {})))
                                             verdict))]
          (let [result (future (request app :post "/api/capture/send" {:capture? fresh?}))]
            (try
              (is (true? (deref ready 10000 ::timeout)))
              (let [restart (show/submit! rt {:op :show/restart})]
                (show/tick! rt 5000)
                (is (= :accepted (:status (deref restart 2000 nil)))))
              (finally (deliver resume true)))
            (is (= 409 (:status (deref result 10000 nil))))
            (is (empty? (filter #{:write-clip :extend-clip} @requests)))))
        (finally (deliver resume true) (show/stop! rt))))))

(defn- restart-capture-show! [rt]
  (let [epoch (:epoch (show/snapshot rt))
        restart (show/submit! rt {:op :show/restart})]
    (show/tick! rt 5000)
    (is (= :accepted (:status (deref restart 2000 nil))))
    (is (= (inc epoch) (:epoch (show/snapshot rt))))))

(deftest restarting-during-layout-allocation-cannot-store-the-retired-phrase
  (let [{:keys [rt] :as host} (fixture)
        app (studio/handler rt)
        allocating (promise)
        resume (promise)
        allocate clip/allocate-layout]
    (try
      (perform! host)
      (let [stored (show/capture-phrase! rt)
            state (:phrase-capture rt)
            layout (:layout @state)
            session {:runtime-id (:id rt) :expected-epoch (:epoch (show/snapshot rt))}]
        (with-redefs [clip/allocate-layout (fn [layout registry targets]
                                           (deliver allocating true)
                                           (when-not (deref resume 5000 false)
                                             (throw (ex-info "Capture allocation did not resume" {})))
                                           (allocate layout registry targets))]
          (let [pending (future (request app :post "/api/capture/capture" session))]
            (try
              (is (true? (deref allocating 5000 false)))
              (restart-capture-show! rt)
              (finally (deliver resume true)))
            (let [response (deref pending 5000 nil)]
              (is (= [409 "stale-show-session"] [(:status response) (get-in response [:json :details :code])])))))
        (is (= (:capture-id stored) (:captures @state)))
        (is (= layout (:layout @state)))
        (is (nil? (:last (show/capture-projection rt)))))
      (finally (deliver resume true) (show/stop! rt)))))

(defn- after-live-ack! [ready resume receipt]
  (deliver ready receipt)
  (when (= ::timeout (deref resume 10000 ::timeout))
    (throw (ex-info "Live acknowledgement did not resume" {}))))

(deftest restarting-after-standalone-setup-inspects-the-set-prevents-track-changes
  (let [{:keys [rt requests] :as host} (fixture)
        app (studio/handler rt)
        inspected (promise)
        resume (promise)
        request! live/request!]
    (try
      (start-bridge! host)
      (perform! host)
      (is (= :captured (:status (show/capture-phrase! rt))))
      (with-redefs [live/request! (fn [connection op fields]
                                   (let [receipt (request! connection op fields)]
                                     (when (and (= :inspect-set op) (not (realized? inspected)))
                                       (after-live-ack! inspected resume receipt))
                                     receipt))]
        (let [pending (future (request app :post "/api/capture/setup" {}))]
          (try
            (is (= :executed (:status (deref inspected 5000 nil))))
            (restart-capture-show! rt)
            (await-bridge! (:manager host))
            (finally (deliver resume true)))
          (let [response (deref pending 10000 nil)]
            (is (= [409 "show-replaced"] [(:status response) (get-in response [:json :details :reason])])))))
      (is (empty? (filter #{:ensure-track :configure-track :set-name} @requests)))
      (is (nil? (get-in (show/capture-projection rt) [:live :setup])))
      (finally (deliver resume true) (show/stop! rt)))))

(defn- with-split-capture-tracks [{:keys [rt] :as host}]
  (let [layout (clip/allocate-layout {} registry {:lane-channel 2})
        saved (live-capture/saved-state {:layout layout :desired (live/desired-setup layout {})})
        model (:model (persistence/read-string (show/export-show-source rt)))
        reply (show/submit! rt :import {:source (persistence/write-string (assoc-in model live-capture/saved-path saved))})]
    (at! host 0)
    (is (= :accepted (:status (deref reply 5000 nil))))
    (assoc host :manager (connections/sync (:connections rt)))))

(deftest a-restarted-show-stops-an-in-progress-clip-batch
  (doseq [split-tracks? [true false]]
    (testing (if split-tracks? "between two capture tracks" "before an extension to the same clip")
      (let [{:keys [rt ls requests] :as host} (fixture)
            app (studio/handler rt)
            ready (promise)
            resume (promise)
            request! live/request!]
        (try
          (let [host (if split-tracks? (with-split-capture-tracks host) host)]
            (start-bridge! host)
            (perform! host)
            (with-redefs [live/request-budget-chars (if split-tracks? live/request-budget-chars 80)
                          live/request! (fn [conn op payload]
                                          (let [receipt (request! conn op payload)]
                                            (when (and (= :write-clip op) (not (realized? ready)))
                                              (after-live-ack! ready resume receipt))
                                            receipt))]
              (let [result (future (request app :post "/api/capture/send" {:handoff? true}))
                    ack (try
                          (let [ack (deref ready 10000 ::timeout)]
                            (is (= :executed (:status ack)))
                            (restart-capture-show! rt)
                            ack)
                          (finally (deliver resume true)))
                    response (deref result 10000 nil)
                    live (get-in response [:json :live])
                    clip-id (get-in ack [:result :clip-id])]
                (is (= 200 (:status response)))
                (is (= "partial" (:status live)))
                (is (= "show-replaced" (:code live)))
                (is (= [clip-id] (mapv :clip-id ((if split-tracks? :clips :partial-clips) live))))
                (is (empty? ((if split-tracks? :partial-clips :clips) live)))
                (is (= (when split-tracks? {:status "rejected" :code "show-replaced" :clip-id clip-id})
                       (:focus live)))
                (is (= [:write-clip] (filterv #{:write-clip :extend-clip :handoff :show-clip} @requests)))
                (is (nil? (:selected @ls)))
                (is (nil? (get-in (request app :get "/api/capture") [:json :live :sent])))
                (is (nil? (get-in (show/capture-action! rt :status {}) [:live :focus])))))
            (testing "the same track routing still writes and focuses in the restarted show"
              (perform! host)
              (let [result (:live (show/send-capture! rt))]
                (is (= :sent (:status result)))
                (is (= (if split-tracks? [1 2] [1]) (mapv :channel (:clips result))))
                (when split-tracks?
                  (is (= 2 (count (distinct (map :track-id (:clips result)))))))
                (is (= (:selected @ls) (get-in result [:clips 0 :clip-id])))
                (is (= :executed (get-in result [:focus :status])))))
            (when split-tracks?
              (testing "a second track can be refused by Live in the current show"
                (fake/inject-fault! ls :write-clip :pass :refuse)
                (let [live (:live (show/send-capture! rt {:capture? false :focus? false}))]
                  (is (= {:status :rejected :code :injected} (select-keys live [:status :code])))
                  (is (= [1] (mapv :channel (:clips live))))
                  (is (empty? (:partial-clips live)))))))
          (finally (deliver resume true) (show/stop! rt)))))))

(deftest a-restart-after-the-last-write-keeps-the-clip-receipt-and-skips-focus
  (let [{:keys [rt ls requests] :as host} (fixture)
        ready (promise)
        resume (promise)
        request! live/request!]
    (try
      (start-bridge! host)
      (perform! host)
      (with-redefs [live/request! (fn [conn op payload]
                                    (let [receipt (request! conn op payload)]
                                      (when (= :write-clip op) (after-live-ack! ready resume receipt))
                                      receipt))]
        (let [result (future (show/send-capture! rt {:handoff? true}))
              ack (try
                    (let [ack (deref ready 10000 ::timeout)]
                      (is (= :executed (:status ack)))
                      (restart-capture-show! rt)
                      ack)
                    (finally (deliver resume true)))
              clip-id (get-in ack [:result :clip-id])
              live (:live (deref result 10000 nil))]
          (is (= :sent (:status live)))
          (is (= [clip-id] (mapv :clip-id (:clips live))))
          (is (= :show-replaced (:code live)))
          (is (= {:status :rejected :code :show-replaced :clip-id clip-id} (:focus live)))
          (is (= [:write-clip] (filterv #{:write-clip :handoff :show-clip} @requests)))
          (is (nil? (:selected @ls)))
          (is (nil? (get-in (show/capture-projection rt) [:live :sent])))))
      (finally (deliver resume true) (show/stop! rt)))))

(deftest a-restart-after-the-handoff-acknowledgement-refuses-explicit-clip-focus
  (let [{:keys [rt ls requests] :as host} (fixture)
        app (studio/handler rt)
        ready (promise)
        resume (promise)
        handoff-receipt live-sync/handoff-receipt]
    (try
      (start-bridge! host)
      (perform! host)
      (let [sent (show/send-capture! rt {:focus? false})
            clip-id (get-in sent [:live :clips 0 :clip-id])
            project (show/capture-projection-at-commit rt)]
        (is (some? clip-id))
        (with-redefs [live-sync/handoff-receipt (fn [manager id]
                                                (when-let [ack (handoff-receipt manager id)]
                                                  (after-live-ack! ready resume ack)
                                                  ack))]
          (let [result (future (request app :post "/api/capture/focus" {:handoff? true}))]
            (try
              (is (= :executed (:status (deref ready 10000 ::timeout))))
              (is (= :live (:mode @ls)))
              (restart-capture-show! rt)
              (finally (deliver resume true)))
            (is (= {:status "rejected" :code "show-replaced" :clip-id clip-id :handoff {:status "executed"}}
                   (:json (deref result 10000 nil))))))
        (is (= [:write-clip :handoff] (filterv #{:write-clip :handoff :show-clip} @requests)))
        (is (nil? (:selected @ls)))
        (is (nil? (get-in (project @(:state rt)) [:live :sent])) "a queued Studio readout loses retired Live receipts")
        (is (nil? (get-in (request app :get "/api/capture") [:json :live :sent])))
        (is (nil? (get-in (show/capture-action! rt :status {}) [:live :focus])))
        (is (= 409 (:status (request app :post "/api/capture/focus" {}))))
        (is (= :executed (:status (show/focus-capture! rt {:clip-id clip-id}))))
        (is (= clip-id (:selected @ls)))
        (let [focused (show/capture-projection-at-commit rt)]
          (is (= clip-id (get-in (focused @(:state rt)) [:live :focus :clip-id])))
          (restart-capture-show! rt)
          (is (nil? (get-in (focused @(:state rt)) [:live :focus])))
          (is (nil? (get-in (request app :get "/api/capture") [:json :live :focus])))))
      (finally (deliver resume true) (show/stop! rt)))))

(deftest one-validated-command-from-the-repl-studio-and-push
  (let [{:keys [rt]} (fixture)
        app (studio/handler rt)]
    (try
      (testing "the command shape is checked before anything runs"
        (is (= [:send {:bars 2 :handoff? true}] (live-capture/validate-command :send {"bars" 2 :handoff? true :name nil})))
        (is (= [:focus {:clip-id "clip:1"}] (live-capture/validate-command "focus" {:clip-id "clip:1"})))
        (doseq [[op payload] [[:send {:bars 0}] [:send {:end-beat -1}] [:send {:focus? "yes"}] [:send {:slot-index 1.5}]
                              [:focus {:handoff? 1}] [:capture {:name "x"}] [:setup {:bars 2}]]]
          (is (= 400 (:http/status (ex-data (is (thrown? clojure.lang.ExceptionInfo (show/capture-action! rt op payload))))))
              (pr-str op payload)))
        (is (= 404 (:http/status (ex-data (is (thrown? clojure.lang.ExceptionInfo (show/capture-action! rt :record {}))))))))
      (testing "Studio refuses the same payloads with the same message"
        (let [r (request app :post "/api/capture/send" {:bars 0})]
          (is (= 400 (:status r)))
          (is (re-find #"bars" (get-in r [:json :message]))))
        (is (= 400 (:status (request app :post "/api/capture/send" {:volume 3})))))
      (finally (show/stop! rt)))))

(deftest send-to-live-replays-through-the-bridge-into-the-capture-decoder
  (let [{:keys [rt ls requests] :as f} (fixture)
        app (studio/handler rt)]
    (try
      (at! f 0)
      (perform! f)
      (testing "without the Live bridge the capture is kept and the send reports why nothing reached Live"
        (let [r (show/send-capture! rt {:bars 2 :end-beat 8})]
          (is (= :captured (:status r)))
          (is (= 2 (:notes r)))
          (is (= :not-ready (get-in r [:live :status])))
          (is (= [{:code :not-connected :status :rejected :op :inspect-set}] (get-in r [:live :setup :problems])))
          (is (empty? @requests) "nothing was sent")))
      (start-bridge! f)
      (let [sent (show/send-capture! rt {:capture? false})
            clip-id (get-in sent [:live :clips 0 :clip-id])
            host (first (filter :companion? (:tracks @ls)))]
        (testing "one REPL call sets the capture track up, writes the clip and focuses it"
          (is (= :sent (get-in sent [:live :status])) (pr-str (:live sent)))
          (is (get-in sent [:live :setup :ready?]))
          (is (= [{:channel 1 :track-id (:track-id host) :name "Tolglow Capture"}] (get-in sent [:live :setup :tracks])))
          (is (= {:arm? true :monitor :auto :input {:port "Tolglow" :channel 16}} (select-keys host [:arm? :monitor :input])))
          (is (= {:port "Keyboard" :channel 1} (:input (first (:tracks @ls)))) "the musician's track is untouched")
          (is (= {:status :executed :clip-id clip-id :view "Detail/Clip"} (get-in sent [:live :focus])))
          (is (= clip-id (:selected @ls)))
          (is (not-any? #{:capture-midi} @requests) "one capture route only"))
        (testing "the status shows the bound playback return"
          (let [live (:live (show/capture-action! rt :status {}))]
            (is (= {:bound? true :tracks 1 :running 0 :pending 0 :queued 0 :dropped 0 :unbound-dropped 0 :events 0 :commands 0
                    :surface-mode :lighting :live-mode-return? false}
                   (dissoc (:playback live) :companion-host?)))
            (is (= "Tolglow Capture" (get-in live [:desired :tracks 0 :name])))
            (is (= clip-id (get-in live [:sent :clips 0 :clip-id])))))
        (testing "Live's playback of the clip launches each cue once, from the capture decoder only"
          (let [before (count (history rt (constantly true)))]
            (fake/set-song-beat! ls 0)
            (is (= :executed (:status (live/request! (live/open (fake/transport ls) {}) :fire-clip {:clip-id clip-id}))))
            (doseq [[beat events] (sort-by key (group-by :song-beat (fake/playback ls 0 8)))]
              (doseq [e events]
                (is (true? (:accepted? (companion! f (cond-> {:type (name (:type e)) :origin "live-playback"
                                                                :track-id (:track-id e)}
                                                         (:note e) (assoc :note (:note e) :velocity (:velocity e))
                                                         (:controller e) (assoc :controller (:controller e) :value (:value e))))))))
              (at! f (+ 12 beat)))
            (at! f 21)
            (let [played (drop before (history rt (constantly true)))
                  launches (filter (fn [[c a]] (and (= :cue/launch (:op c)) (= :accepted (:status a)))) played)
                  by-id (into {} (map (fn [[c a]] [(:instance-id a) (:cue-id c)])) launches)]
              (is (= [:red :blue] (mapv (comp :cue-id first) launches)) "one launch per recorded activation")
              (is (every? #(= {:type :ableton :adapter :live-capture-clip :origin :live-playback} (:source (first %))) launches)
                  "the pad mapping for note 36 did not launch red a second time")
              (is (close? 0.5 (get-in (first (first launches)) [:launch :params :level])) "the launch value, to 14 bits")
              (is (some (fn [[c a]] (and (= :param/set (:op c)) (= :red (by-id (:instance-id c))) (close? 0.75 (:value c))
                                         (= :accepted (:status a))))
                        played)
                  "the level move came back")
              (is (= #{:red :blue} (set (keep (fn [[c a]] (when (and (= :instance/end (:op c)) (= :accepted (:status a)))
                                                            (by-id (:instance-id c))))
                                              played)))
                  "both runs ended with their notes")
              (is (empty? (filter #(= :live-playback (:origin %)) (vals (get-in @(:state rt) [:model :instances])))))
              (is (pos? (get-in (show/capture-action! rt :status {}) [:live :playback :events]))))))
        (testing "playback from a track that is not a capture track goes to the pad mappings"
          (is (false? (show/live-capture-playback! rt {:type :note-on :note 36 :velocity 100 :channel 1
                                                       :origin :live-playback :track-id "track:elsewhere"})))
          (is (false? (show/live-capture-playback! rt {:type :note-on :note 36 :velocity 100 :channel 1
                                                       :origin :live-input :track-id (:track-id host)}))
              "the performer's live input on the capture track is not playback")
          (let [before (count (history rt (constantly true)))]
            (companion! f {:type "note-on" :note 36 :velocity 100 :origin "live-input" :track-id (:track-id host)})
            (at! f 22)
            (companion! f {:type "note-off" :note 36 :velocity 0 :origin "live-input" :track-id (:track-id host)})
            (at! f 23)
            (is (= [[:red 36]] (vec (for [[c a] (drop before (history rt (constantly true)))
                                          :when (and (= :cue/launch (:op c)) (= :accepted (:status a)))]
                                      [(:cue-id c) (get-in c [:source :note])])))
                "the same note played live launches red through its pad, so the claim is what kept playback single")))
        (testing "the clip-focus handoff waits for the companion's receipt, from Studio as from the REPL"
          (let [r (:json (request app :post "/api/capture/focus" {:handoff? true}))]
            (is (= {:status "executed" :clip-id clip-id :view "Detail/Clip" :handoff {:status "executed"}} r) (pr-str r))
            (is (some #{:handoff} @requests))
            (is (= :live (get-in (sync/export-state (connections/sync (:connections rt))) [:config :live :mode])))))
        (testing "a second capture sent from Studio reuses the capture track and the same pitches"
          (let [r (:json (request app :post "/api/capture/send" {:capture? false :name "Take 2"}))]
            (is (= "sent" (get-in r [:live :status])) (pr-str r))
            (is (= [] (get-in r [:live :setup :applied]))
                "setup wrote nothing on the rerun")
            (is (= 1 (count (filter #(= "Tolglow Capture" (:name %)) (:tracks @ls)))))
            (is (nil? (:phrase r)) "the phrase stays on the host"))))
      (finally (show/stop! rt)))))

(deftest a-refused-handoff-leaves-the-clip-unfocused
  (let [ls (fake/create {:tracks [] :envelope-lanes? true})
        {:keys [rt] :as f} (fixture ls)]
    (try
      (at! f 0)
      (perform! f)
      (testing "without a bridge the handoff is refused and Live's view is left alone"
        (show/capture-phrase! rt {:bars 2 :end-beat 8})
        (is (= {:status :rejected :code :not-connected :clip-id "clip:9" :handoff {:status :rejected :code :not-connected}}
               (show/focus-capture! rt {:clip-id "clip:9" :handoff? true})))
        (is (nil? (:selected @ls))))
      (testing "focus needs a sent clip or a named one"
        (is (= 409 (:http/status (ex-data (is (thrown? clojure.lang.ExceptionInfo (show/focus-capture! rt))))))))
      (finally (show/stop! rt)))))

(deftest the-midi-layout-and-capture-tracks-are-saved-with-the-show
  (let [{:keys [rt] :as f} (fixture)]
    (try
      (at! f 0)
      (perform! f)
      (start-bridge! f)
      (is (= :sent (get-in (show/send-capture! rt {:bars 2 :end-beat 8}) [:live :status])))
      (let [source (show/export-show-source rt)
            saved (get-in (persistence/read-string source) [:model :integrations :live-capture])]
        (testing "the show file carries the layout and the capture tracks, but no Live session IDs"
          (is (= 1 (:version saved)))
          (is (= {:red {:pitch 36} :blue {:pitch 37}} (get-in saved [:layout :cues])))
          (is (= [[:red :level]] (mapv (juxt :cue-id :param) (get-in saved [:layout :lanes]))))
          (is (= [{:channel 1 :name "Tolglow Capture" :kind :midi :arm? true :monitor :auto
                   :input {:port "Tolglow" :channel 16} :feed-channel 16 :host? true}]
                 (get-in saved [:desired :tracks])))
          (is (not (re-find #"track:" (pr-str saved)))))
        (testing "loading the show restores them, and later captures keep every address"
          (let [ls2 (fake/create {:tracks [] :envelope-lanes? true})
                {rt2 :rt :as f2} (fixture ls2)]
            (try
              (at! f2 0)
              (let [reply (show/submit! rt2 :import {:source source})]
                (at! f2 1)
                (is (= :accepted (:status (deref reply 2000 ::missing)))))
              (let [live (:live (show/capture-action! rt2 :status {}))]
                (is (= (:desired saved) (select-keys (:desired live) [:route :tracks])
                       (select-keys (:desired saved) [:route :tracks])))
                (is (nil? (:setup live)) "track bindings are not restored")
                (is (false? (get-in live [:playback :bound?]))))
              (is (= saved (get-in (persistence/read-string (show/export-show-source rt2)) [:model :integrations :live-capture]))
                  "saving again writes the same capture data")
              (let [base (long (/ (get-in @(:state rt2) [:model :transport :beat]) 1))
                    amber (:instance-id (deref (show/submit! rt2 :command {:op :cue/launch :cue-id :amber :source performer
                                                                           :launch {:mode :persistent}}) 1000 ::missing))]
                (at! f2 (+ base 2))
                (deref (show/submit! rt2 :command {:op :instance/end :instance-id amber :source performer}) 1000 ::missing)
                (at! f2 (+ base 3))
                (is (= :captured (:status (show/capture-phrase! rt2 {:bars 1}))))
                (is (= {:red {:pitch 36} :blue {:pitch 37} :amber {:pitch 38}}
                       (get-in (persistence/read-string (show/export-show-source rt2)) [:model :integrations :live-capture :layout :cues]))))
              (finally (show/stop! rt2))))))
      (finally (show/stop! rt)))))

(deftest saved-capture-data-is-validated
  (let [layout (clip/allocate-layout {} registry {:cues [:red :blue] :params [[:red :level]]})
        desired (live/desired-setup layout {})
        valid {:version 1 :layout (dissoc layout :unassigned) :desired desired}]
    (is (= valid (live-capture/validate-saved valid)))
    (doseq [[label bad] [["two cues on one pitch" (assoc-in valid [:layout :cues :blue :pitch] 36)]
                         ["two components on one controller"
                          (update-in valid [:layout :lanes] conj {:cue-id :blue :param :level
                                                                  :components [{:type :number :bounds [0.0 1.0] :cc 1}]})]
                         ["channel 17" (assoc-in valid [:layout :channel] 17)]
                         ["a feed channel that is a playback channel" (assoc-in valid [:desired :tracks 0 :feed-channel] 1)]
                         ["tracks for other channels" (assoc-in valid [:desired :tracks 0 :channel] 2)]
                         ["an unknown route" (assoc-in valid [:desired :route] :both)]
                         ["an unknown key" (assoc valid :track-ids {1 "track:3"})]]]
      (testing label
        (is (thrown? clojure.lang.ExceptionInfo (live-capture/validate-saved bad)))))
    (testing "a show file with an invalid layout does not load"
      (let [model (assoc-in (control/new-show {:show-id :bad :registry registry}) [:integrations :live-capture]
                            (assoc-in valid [:layout :cues :blue :pitch] 36))]
        (is (thrown? clojure.lang.ExceptionInfo (persistence/write-string model)))))))

;; ---------------------------------------------------------------------------
;; Review of #817: bindings, handoff, overflow, retries and stale tracks

(defn- sent!
  "Perform, connect and send a capture without focusing it, then start its
  clip playing on the capture host at song beat 0. Returns [host clip-id]."
  [{:keys [rt ls] :as f}]
  (at! f 0)
  (perform! f)
  (start-bridge! f)
  (let [r (show/send-capture! rt {:bars 2 :end-beat 8 :focus? false})
        clip-id (get-in r [:live :clips 0 :clip-id])]
    (is (= :sent (get-in r [:live :status])) (pr-str (:live r)))
    (fake/set-song-beat! ls 0)
    (is (= :executed (:status (live/request! (live/open (fake/transport ls) {}) :fire-clip {:clip-id clip-id}))))
    [(first (filter :companion? (:tracks @ls))) clip-id]))

(defn- playback [rt] (get-in (show/capture-action! rt :status {}) [:live :playback]))

(defn- await-companion!
  "Run the owner at show beat `beat` until the companion's status poll (every
  500 ms of wall time) satisfies pred, bounded."
  [{:keys [manager] :as f} beat pred]
  (let [deadline (+ (System/currentTimeMillis) 5000)]
    (while (and (not (pred (live-sync/companion-capture manager))) (< (System/currentTimeMillis) deadline))
      (at! f beat)
      (Thread/sleep 25)))
  (is (pred (live-sync/companion-capture manager)) "the companion's status poll arrived"))

(deftest capture-playback-and-parameter-devices-share-a-show-and-a-save
  (let [names (mapv #(runs/lane-track-name % 0) [:red :blue])
        ls (fake/create {:tracks (mapv #(hash-map :name %) names) :envelope-lanes? true})
        {:keys [rt manager serial] :as f} (fixture ls {:record-id "capture-and-runs"})
        backup (File/createTempFile "capture-and-run-layouts-" ".transit")
        instances #(get-in @(:state rt) [:model :instances])
        receive! (fn [kind event]
                   (show/sync-action! rt :live {:protocol-version 1 :bridge-id "tolglow-m4l"
                                               :sync-session-id (sync/active-run-id manager)
                                               :event-id (str "combined:" (swap! serial inc))
                                               :kind kind :event event}))]
    (try
      (doseq [name names] (fake/add-parameter-device! ls name))
      (let [[host] (sent! f)
            synced (show/sync-live-runs! rt)
            channels (:channels (show/live-parameter-devices rt))
            blue (first (filter #(= :blue (:cue-id %)) channels))
            track (get-in synced [:tracks [:lane :blue 0]])
            clip-id (get-in synced [:clips "capture-and-runs.2" :clip-id])
            slot (:slot (first (filter #(= :level (:param %)) (:slots blue))))
            schemas #(hash-map :capture (get-in % live-capture/saved-path)
                               :devices (get-in % devices/saved-layouts-path))]
        (is (:complete? synced) (pr-str (:problems synced)))
        (is (some? clip-id))
        (is (integer? slot))
        (show/save-show! rt backup)
        (let [{:keys [capture devices] :as saved} (schemas (:model (persistence/read-string (slurp backup))))]
          (is (= 1 (:version capture)))
          (is (= #{:red :blue} (set (keys devices))))
          (await-companion! f 9 #(and (= (:track-id host) (:capture-host %)) (:capture-playing? %)))
          (is (:accepted? (note! f :note-on 36)))
          (is (:accepted? (receive! :run-clip {:type :clip-started :track-id track :clip-id clip-id :serial 1})))
          (at! f 9.25)
          (at! f 9.5)
          (let [blue-id (:id (first (filter #(= :blue (:cue-id %)) (vals (instances)))))]
            (is (some? blue-id))
            (is (:accepted? (receive! :parameter-device {:type :parameter-device-value :track-id track :slot slot
                                                          :value 0.72 :automation-state 1 :serial 2
                                                          :parameter-layout-id (:parameter-layout-id synced)})))
            (at! f 9.75)
            (at! f 10)
            (is (= 0.72 (get-in (instances) [blue-id :params :level])))
            (is (some #{[:red :live-capture-clip]} (capture-instances rt)))
            (is (:accepted? (note! f :note-off 36)))
            (at! f 10.25)
            (at! f 10.5)
            (is (not-any? #(= :red (:cue-id %)) (vals (instances))))
            (is (= 0.72 (get-in (instances) [blue-id :params :level]))))
          (let [reply (show/load-show! rt backup)]
            (at! f 11)
            (is (= :accepted (:status (deref reply 5000 {})))))
          (is (= saved (schemas (:model (persistence/read-string (show/export-show-source rt))))))
          (is (false? (get-in (playback rt) [:bound?])))
          (is (every? empty? (map :tracks (:channels (show/live-parameter-devices rt)))))
          (is (empty? (instances)))))
      (finally
        (show/stop! rt)
        (.delete backup)))))

(deftest capture-and-live-runs-refuse-a-shared-track-before-writing
  (let [run-name (runs/lane-track-name :blue 0)
        setup-data (fn [layout names]
                     (live-capture/saved-state {:layout layout :desired (live/desired-setup layout {:names names})}))
        load! (fn [{:keys [rt] :as f} saved]
                (let [model (:model (persistence/read-string (show/export-show-source rt)))
                      source (persistence/write-string (assoc-in model live-capture/saved-path saved))
                      reply (show/submit! rt :import {:source source})]
                  (at! f 0)
                  (is (= :accepted (:status (deref reply 5000 {}))))))
        run-sync-conflict (fn [rt]
                            (try (show/sync-live-runs! rt)
                                 (catch clojure.lang.ExceptionInfo e (ex-data e))))
        unchanged (fn [ls] (select-keys @ls [:tracks :capture-host :parameter-layout-revision :run-watch-revision]))]
    (testing "an older Capture layout can load, but neither operation can write once both need its name"
      (doseq [[layout-options channel] [[{:cues [:red]} 1] [{:cues [:red] :lane-channel 2} 2]]]
        (let [layout (clip/allocate-layout {} registry layout-options)
              host? (= channel 1)
              saved (setup-data layout {channel run-name})
              ls (fake/create {:companion? (not host?) :tracks [{:name run-name :companion? host?}]
                               :envelope-lanes? true})
              {:keys [rt] :as f} (fixture ls {:record-id "tracks-by-name"})]
          (try
            (fake/add-parameter-device! ls run-name)
            (load! f saved)
            (let [current (assoc f :manager (connections/sync (:connections rt)))]
              (perform! current)
              (start-bridge! current))
            (let [before (unchanged ls)
                  request-count (count (:requests @ls))
                  refused (show/setup-live-capture! rt)
                  run-refusal (run-sync-conflict rt)]
              (is (false? (:ready? refused)))
              (is (= :capture-run-track-conflict (get-in refused [:problems 0 :code]) (:code run-refusal)))
              (is (= run-name (get-in refused [:problems 0 :name]) (:name run-refusal)))
              (is (= 409 (:http/status run-refusal)))
              (is (= before (unchanged ls)))
              (is (every? (comp #{:inspect :inspect-set} first) (drop request-count (:requests @ls))))
              (is (= saved (get-in (:model (persistence/read-string (show/export-show-source rt))) live-capture/saved-path))))
            (finally (show/stop! rt))))))
    (testing "a Capture setup cannot adopt the current run's track after its name changes"
      (let [ls (fake/create {:tracks [{:name run-name}]})
            {:keys [rt] :as f} (fixture ls {:record-id "run-track-first"})]
        (try
          (perform! f)
          (start-bridge! f)
          (let [synced (show/sync-live-runs! rt)
                track-id (get-in synced [:tracks [:lane :blue 0]])]
            (is (:complete? synced))
            (fake/move-companion! ls run-name)
            (fake/rename-track! ls track-id "Tolglow Capture")
            (let [before (unchanged ls)
                  result (show/setup-live-capture! rt)]
              (is (false? (:ready? result)))
              (is (= :capture-run-track-conflict (get-in result [:problems 0 :code])))
              (is (= track-id (get-in result [:problems 0 :track-id])))
              (is (= before (unchanged ls)))))
          (finally (show/stop! rt)))))
    (testing "run sync cannot take the renamed, still-owned Capture host"
      (let [ls (fake/create)
            {:keys [rt] :as f} (fixture ls {:record-id "capture-track-first"})]
        (try
          (start-bridge! f)
          (let [setup (show/setup-live-capture! rt)
                track-id (get-in setup [:tracks 0 :track-id])]
            (is (:ready? setup))
            (fake/rename-track! ls track-id run-name)
            (perform! f)
            (let [before (unchanged ls)
                  result (run-sync-conflict rt)]
              (is (= :capture-run-track-conflict (:code result)))
              (is (= track-id (:track-id result)))
              (is (= before (unchanged ls)))))
          (finally (show/stop! rt)))))
    (testing "an ID reused by another companion session does not reserve that new track"
      (let [capture-set (fake/create)
            run-set (fake/create {:companion? false :tracks [{:name run-name}]})
            {:keys [rt] :as f} (fixture capture-set {:record-id "different-set"})]
        (try
          (perform! f)
          (let [synced (show/sync-live-runs! rt (live/open (fake/transport run-set) {}))]
            (is (:complete? synced))
            (start-bridge! f)
            (let [setup (show/setup-live-capture! rt)]
              (is (:ready? setup))
              (is (= (get-in synced [:tracks [:lane :blue 0]]) (get-in setup [:tracks 0 :track-id])))))
          (finally (show/stop! rt)))))))

(deftest sync-callbacks-with-capture-disabled
  (let [runtime (show/create-runtime {:workspace-options nil :phrase-capture false})
        {:keys [surface-mode! run-clip! events!]} (show/sync-callbacks runtime)]
    (try
      (is (nil? (surface-mode! :lighting)))
      (is (nil? (run-clip! {:type :clip-stopped :capture? true})))
      (is (true? (events! {:type :live/capture-return-lost :reason :disconnected})))
      (finally (show/stop! runtime)))))

(deftest a-throwing-capture-subscriber-cannot-interrupt-a-restore
  (let [{:keys [rt] :as f} (fixture)
        backup (File/createTempFile "capture-observer-restore-" ".transit")]
    (try
      (sent! f)
      (let [before (show/snapshot rt)
            generation #(-> rt :connections connections/status :generation)
            before-generation (generation)
            model (:model (persistence/read-string (show/export-show-source rt)))
            path (into live-capture/saved-path [:desired :tracks 0 :name])
            source (persistence/write-string (assoc-in model path "Other Capture"))
            notified? (atom false)
            detach! (show/observe-capture-status!
                      rt #(do (reset! notified? true) (throw (ex-info "Subscriber failed" {}))))]
        (try
          (spit backup source)
          (let [reply (show/load-show! rt backup)]
            (at! f 10)
            (is (= :accepted (:status (deref reply 5000 {})))))
          (is (true? @notified?))
          (is (< (:epoch before) (:epoch (show/snapshot rt))))
          (is (= (inc before-generation) (generation)))
          (is (= "Other Capture" (get-in (show/capture-projection rt) [:live :desired :tracks 0 :name])))
          (is (false? (get-in (playback rt) [:bound?])))
          (finally (detach!))))
      (finally
        (show/stop! rt)
        (.delete backup)))))

(deftest a-clip-stop-dispatched-before-restore-cannot-release-the-new-capture-run
  (let [{:keys [rt] :as f} (fixture)
        backup (File/createTempFile "capture-callback-restore-" ".transit")
        entered (promise)
        resume (promise)
        clip-event? @#'show/capture-clip-event?]
    (try
      (let [[host] (sent! f)
            track-id (:track-id host)
            retired-stop! (:run-clip! (show/sync-callbacks rt))]
        (show/save-show! rt backup)
        (with-redefs-fn
          {#'show/capture-clip-event? (fn [runtime event]
                                      (deliver entered true)
                                      (when-not (deref resume 10000 false)
                                        (throw (ex-info "Clip callback barrier timed out" {})))
                                      (clip-event? runtime event))}
          (fn []
            (let [pending (future (retired-stop! {:type :clip-stopped :track-id track-id :capture? true}))]
              (try
                (is (true? (deref entered 5000 false)))
                (let [reply (show/load-show! rt backup)]
                  (at! f 10)
                  (is (= :accepted (:status (deref reply 5000 {})))))
                (let [current (assoc f :manager (connections/sync (:connections rt)))]
                  (await-bridge! (:manager current))
                  (is (:ready? (show/setup-live-capture! rt)))
                  (is (:accepted? (note! current :note-on 36)))
                  (at! current 11)
                  (at! current 12)
                  (is (= [[:red :live-capture-clip]] (capture-instances rt)))
                  (deliver resume true)
                  (is (nil? (deref pending 5000 ::missing)))
                  (at! current 13)
                  (at! current 14)
                  (is (= [[:red :live-capture-clip]] (capture-instances rt)))
                  (is (:accepted? (note! current :note-off 36)))
                  (at! current 15)
                  (at! current 16)
                  (is (empty? (capture-instances rt))))
                (finally (deliver resume true)))))))
      (finally
        (deliver resume true)
        (show/stop! rt)
        (.delete backup)))))

(deftest stopping-and-reconnecting-live-releases-capture-notes
  (let [{:keys [rt manager] :as f} (fixture)
        app (studio/handler rt)
        studio-playback #(get-in (request app :get "/api/capture") [:json :live :playback])]
    (try
      (sent! f)
      (let [old-run (sync/active-run-id manager)]
        (note! f :note-on 36)
        (at! f 12)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (is (true? (:bound? (studio-playback))))
        (is (:stopped? (show/sync-action! rt :stop {})))
        (at! f 13)
        (is (empty? (capture-instances rt)) "the missing Live note-off must not leave the cue lit")
        (is (false? (:bound? (playback rt))))
        (is (false? (:bound? (studio-playback))))
        (show/sync-action! rt :start {})
        (await-companion! f 13 #(and % (:capture-host %)))
        (is (not= old-run (sync/active-run-id manager)))
        (is (true? (:bound? (studio-playback))))
        (note! f :note-on 36)
        (at! f 14)
        (is (false? (:accepted? (show/sync-action! rt :live {:protocol-version 1 :bridge-id "tolglow-m4l"
                                                           :sync-session-id old-run :event-id "old-release"
                                                           :kind "midi" :event {:type "note-off" :note 36}}))))
        (at! f 14)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (note! f :note-off 36)
        (at! f 15)
        (is (empty? (capture-instances rt))))
      (finally (show/stop! rt)))))

(deftest refused-companion-connection-releases-capture-notes-and-return-recovers
  (let [{:keys [rt unreachable?] :as f} (fixture)
        app (studio/handler rt)
        bound-in-studio? #(get-in (request app :get "/api/capture") [:json :live :playback :bound?])]
    (try
      (sent! f)
      (await-companion! f 12 #(and % (:capture-host %)))
      (note! f :note-on 36)
      (at! f 12)
      (is (= [[:red :live-capture-clip]] (capture-instances rt)))
      (reset! unreachable? true)
      (await-companion! f 13 nil?)
      (at! f 13)
      (is (empty? (capture-instances rt)))
      (is (false? (:bound? (playback rt))))
      (is (false? (bound-in-studio?)))
      (reset! unreachable? false)
      (await-companion! f 14 #(and % (:capture-host %)))
      (is (true? (:bound? (playback rt))))
      (is (true? (bound-in-studio?)))
      (note! f :note-on 36)
      (at! f 15)
      (is (= [[:red :live-capture-clip]] (capture-instances rt)))
      (note! f :note-off 36)
      (at! f 16)
      (is (empty? (capture-instances rt)))
      (finally (show/stop! rt)))))

(deftest a-setup-that-cannot-inspect-the-set-keeps-the-binding
  (let [{:keys [rt ls] :as f} (fixture)]
    (try
      (sent! f)
      (note! f :note-on 37)
      (at! f 12)
      (is (= [[:blue :live-capture-clip]] (capture-instances rt)))
      (testing "a refused inspection proves nothing: the binding and its run stay"
        (fake/inject-fault! ls :inspect-set :refuse)
        (let [setup (show/setup-live-capture! rt)]
          (is (false? (:ready? setup)))
          (is (= [:injected] (mapv :code (:problems setup)))))
        (is (true? (:bound? (playback rt)))))
      (testing "the clip's note-off still ends the decoder's run and the next loop launches through the decoder, not pad 37"
        (note! f :note-off 37)
        (at! f 13)
        (is (= [] (capture-instances rt)))
        (note! f :note-on 37)
        (at! f 14)
        (is (= [[:blue :live-capture-clip]] (capture-instances rt)))
        (note! f :note-off 37)
        (at! f 15)
        (is (= [] (capture-instances rt))))
      (testing "a read-back that no longer finds the capture track drops the binding and releases its runs"
        (note! f :note-on 36)
        (at! f 16)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (swap! ls update :tracks (fn [ts] (mapv #(if (:companion? %) (assoc % :name "Somebody's synth") %) ts)))
        (fake/inject-fault! ls :ensure-track :refuse)
        (is (false? (:ready? (show/setup-live-capture! rt))))
        (at! f 17)
        (is (= [] (capture-instances rt)) "the run whose track is gone was released")
        (is (false? (:bound? (playback rt)))))
      (finally (show/stop! rt)))))

(deftest send-to-live-never-takes-over-the-cue-launchers-track
  (let [ls (fake/create {:companion? false :envelope-lanes? true
                         :tracks [{:name "Tolglow launcher pads" :companion? true :drum-rack {36 "Red"} :arm? true
                                   :input {:port "Ableton Push 3" :channel nil}}]})
        {:keys [rt] :as f} (fixture ls)]
    (try
      (at! f 0)
      (perform! f)
      (start-bridge! f)
      (let [before (first (:tracks @ls))
            r (show/send-capture! rt {:bars 2 :end-beat 8})]
        (is (= :not-ready (get-in r [:live :status])))
        (is (= {:op :ensure-track :status :rejected :code :tolglow-track-in-use} (first (get-in r [:live :setup :problems])))
            (pr-str (get-in r [:live :setup])))
        (is (= before (first (:tracks @ls))) "the launcher track is not renamed, armed or rerouted")
        (is (nil? (:capture-host @ls)))
        (is (false? (:bound? (playback rt)))))
      (testing "the launcher's own pad clip still plays through its pad mappings"
        (swap! ls assoc-in [:playing (:track-id (first (:tracks @ls)))] {:clip-id "none" :from 0})
        (let [before (count (history rt (constantly true)))]
          (note! f :note-on 36)
          (at! f 12)
          (note! f :note-off 36)
          (at! f 13)
          (is (= [[:red 36]] (vec (for [[c a] (drop before (history rt (constantly true)))
                                        :when (and (= :cue/launch (:op c)) (= :accepted (:status a)))]
                                    [(:cue-id c) (get-in c [:source :note])]))))))
      (finally (show/stop! rt)))))

(deftest a-handoff-releases-decoder-runs-and-live-mode-forwards-only-capture-playback
  (let [{:keys [rt ls] :as f} (fixture)]
    (try
      (let [[host clip-id] (sent! f)]
        (note! f :note-on 36)
        (at! f 12)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (testing "a handoff into Live mode while the companion forwards the playing capture clip keeps its runs"
          (await-companion! f 12 #(and (= (:track-id host) (:capture-host %)) (:capture-playing? %)))
          (is (= :executed (:status (show/focus-capture! rt {:handoff? true}))))
          (at! f 13)
          (at! f 14)
          (is (= [[:red :live-capture-clip]] (capture-instances rt)))
          (is (= :live (:mode @ls)))
          (is (true? (:live-mode-return? (playback rt))))
          (note! f :note-off 36)
          (at! f 15)
          (is (= [] (capture-instances rt)) "the clip's own note-off, forwarded in Live mode, ended it"))
        (testing "a companion that reloaded forgets its capture host: the indicator stops claiming the return and a handoff releases"
          (show/sync-action! rt :handoff {:mode :lighting})
          (at! f 16)
          (note! f :note-on 36)
          (at! f 17)
          (is (= [[:red :live-capture-clip]] (capture-instances rt)))
          (swap! ls assoc :capture-host nil)
          (await-companion! f 17 #(and % (nil? (:capture-host %))))
          (at! f 17)
          (is (empty? (capture-instances rt)) "the companion's lost host releases its runs before a handoff")
          (is (= :executed (:status (show/focus-capture! rt {:handoff? true}))))
          (at! f 18)
          (at! f 19)
          (is (= [] (capture-instances rt)))
          (is (= {:bound? true :surface-mode :live :live-mode-return? false :companion-host? false}
                 (select-keys (playback rt) [:bound? :surface-mode :live-mode-return? :companion-host?])))
          (is (:ready? (show/setup-live-capture! rt)) "a rerun of setup lets the companion adopt its track again")
          (await-companion! f 19 #(= (:track-id host) (:capture-host %)))
          (is (true? (:live-mode-return? (playback rt)))))
        (testing "in Live mode the capture clip still plays into the show, from the decoder only"
          (forward! f 0 8 20)
          (is (some #{[:red :live-capture-clip]} (map (fn [[c]] [(:cue-id c) (get-in c [:source :adapter])])
                                                      (history rt (fn [c a] (and (= :cue/launch (:op c)) (= :accepted (:status a))
                                                                                 (= :live-capture-clip (get-in c [:source :adapter])))))))))
        (testing "a note heard while no clip plays (auditioning in Clip View) is not forwarded"
          (live/request! (live/open (fake/transport ls) {}) :stop-clips {:track-ids [(:track-id host)]})
          (doseq [e (fake/companion-events! ls)] (companion-callback! f e))
          (at! f 30)
          (is (nil? (fake/companion-midi ls {:type :note-on :note 36 :velocity 100 :channel 1}))))
        (testing "a clip stop on the capture host ends what its playback started"
          (live/request! (live/open (fake/transport ls) {}) :fire-clip {:clip-id clip-id})
          (note! f :note-on 37)
          (at! f 31)
          (is (= [[:blue :live-capture-clip]] (capture-instances rt)))
          (live/request! (live/open (fake/transport ls) {}) :stop-clips {:track-ids [(:track-id host)]})
          (let [events (fake/companion-events! ls)]
            (is (= [{:kind "run-clip" :event {:type "clip-stopped" :track-id (:track-id host) :capture? true}}] events))
            (doseq [e events] (companion-callback! f e)))
          (at! f 32)
          (at! f 33)
          (is (= [] (capture-instances rt))))
        (testing "the surface coming back to lighting keeps held runs: lighting forwards the clip's own note-off"
          (live/request! (live/open (fake/transport ls) {}) :fire-clip {:clip-id clip-id})
          (note! f :note-on 37)
          (at! f 34)
          (is (= [[:blue :live-capture-clip]] (capture-instances rt)))
          (show/sync-action! rt :handoff {:mode :lighting})
          (at! f 35)
          (at! f 36)
          (is (= [[:blue :live-capture-clip]] (capture-instances rt)))
          (is (= :lighting (:mode @ls)))
          (note! f :note-off 37)
          (at! f 37)
          (is (= [] (capture-instances rt)))))
      (finally (show/stop! rt)))))

(deftest a-refused-or-lost-handoff-takes-the-surface-back
  (let [{:keys [rt ls manager] :as f} (fixture)]
    (try
      (sent! f)
      (let [mode #(get-in (sync/export-state manager) [:config :live :mode])]
        (fake/inject-fault! ls :handoff :refuse)
        (let [r (show/focus-capture! rt {:handoff? true})]
          (is (= {:status :rejected :code :injected} (:handoff r)))
          (is (nil? (:view r)) "the clip was not focused"))
        (session/flush! manager)
        (is (= :lighting (mode)) "Tolglow rolled its surface back")
        (is (= :lighting (:mode @ls)))
        (fake/inject-fault! ls :handoff :lose-ack)
        (is (= :indeterminate (get-in (show/focus-capture! rt {:handoff? true}) [:handoff :status])))
        (session/flush! manager)
        (let [deadline (+ (System/currentTimeMillis) 5000)]
          (while (and (not= :lighting (:mode @ls)) (< (System/currentTimeMillis) deadline)) (Thread/sleep 10)))
        (is (= :lighting (mode)))
        (is (= :lighting (:mode @ls)) "a lost handoff tells the companion to come back to lighting"))
      (finally (show/stop! rt)))))

(deftest an-inbox-overflow-never-drops-a-release
  (let [{:keys [rt ls] :as f} (fixture)]
    (try
      (let [[host] (sent! f)
            ev (fn [e] (show/live-capture-playback! rt (merge {:channel 1 :origin :live-playback :track-id (:track-id host)
                                                               :track-name (:name host) :time-ms 0} e)))]
        (ev {:type :note-on :note 36 :velocity 127})
        (at! f 12)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (dotimes [_ 512] (ev {:type :cc :controller 1 :value 64}))
        (is (true? (ev {:type :note-off :note 36 :velocity 0})))
        (is (= {:queued 512 :dropped 1} (select-keys (playback rt) [:queued :dropped])))
        (at! f 13)
        (is (= [] (capture-instances rt)) "the note-off was kept and ended the run")
        (is (some #(= {:type :live/capture-playback-dropped :dropped 1 :unbound-dropped 0} (select-keys % [:type :dropped :unbound-dropped]))
                  (get-in @(:state rt) [:model :variables :sync :events]))
            "the drop is announced as an event"))
      (finally (show/stop! rt)))))

(deftest a-full-release-backlog-ends-held-and-pending-capture-runs
  (let [{:keys [rt] :as f} (fixture)]
    (try
      (let [[host] (sent! f)
            offer! (fn [type note velocity]
                     (show/live-capture-playback! rt {:type type :note note :velocity velocity
                                                     :channel 1 :origin :live-playback :track-id (:track-id host)
                                                     :track-name (:name host) :time-ms 0}))]
        (offer! :note-on 36 127)
        (offer! :note-on 37 127)
        (at! f 12)
        (is (= [[:blue :live-capture-clip] [:red :live-capture-clip]] (capture-instances rt)))
        (testing "an ordinary note-off ends only its own run"
          (offer! :note-off 100 0)
          (offer! :note-off 37 0)
          (at! f 13)
          (is (= [[:red :live-capture-clip]] (capture-instances rt)))
          (is (zero? (:dropped (playback rt)))))
        (offer! :note-on 37 127)
        (show/tick! rt 7000)
        (is (= 1 (:pending (playback rt))) "blue is waiting for its launch receipt")
        (testing "a full release backlog collapses to one cleanup"
          (dotimes [_ 4096] (offer! :note-off 100 0))
          (is (= {:queued 4096 :dropped 0} (select-keys (playback rt) [:queued :dropped])))
          (is (true? (offer! :note-off 36 0)))
          (is (= {:queued 0 :dropped 4097} (select-keys (playback rt) [:queued :dropped])))
          (at! f 15)
          (is (empty? (capture-instances rt)) "both the held red run and the pending blue run have ended")
          (is (some #(= [:live/capture-playback-dropped 4097 0] ((juxt :type :dropped :unbound-dropped) %))
                    (get-in @(:state rt) [:model :variables :sync :events]))))
        (offer! :note-on 36 127)
        (at! f 16)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (offer! :note-off 36 0)
        (at! f 17)
        (is (empty? (capture-instances rt))))
      (finally (show/stop! rt)))))

(deftest a-controller-flood-never-costs-a-launch
  (let [{:keys [rt ls] :as f} (fixture)]
    (try
      (let [[host] (sent! f)
            ev (fn [e] (show/live-capture-playback! rt (merge {:channel 1 :origin :live-playback :track-id (:track-id host)
                                                               :track-name (:name host) :time-ms 0} e)))]
        (ev {:type :note-on :note 36 :velocity 127})
        (dotimes [i 600] (ev {:type :cc :controller (if (even? i) 1 33) :value (mod i 128)}))
        (let [p (playback rt)]
          (is (= 512 (:queued p)))
          (is (= 89 (:dropped p)) "superseded controller values went, the launch stayed"))
        (at! f 12)
        (is (= [[:red :live-capture-clip]] (capture-instances rt))))
      (let [{:keys [inbox]} (#'show/enqueue-capture {:inbox (into [{:type :cc :channel 1 :controller 7 :value 1}
                                                                   {:type :note-on :note 36 :velocity 9 :channel 1}]
                                                                  (repeat 510 {:type :note-off :note 40 :channel 1}))
                                                     :inbox-dropped 0}
                                                    {:type :cc :channel 1 :controller 7 :value 2})]
        (is (= [{:type :note-on :note 36 :velocity 9 :channel 1}] (filter #(= :note-on (:type %)) inbox)))
        (is (= [2] (map :value (filter #(= :cc (:type %)) inbox)))
            "a value a launch took is not coalesced; with nothing superseded the oldest controller still goes before the launch"))
      (finally (show/stop! rt)))))

(deftest a-refused-end-is-sent-again
  (let [{:keys [rt] :as f} (fixture)
        refused (atom 0)
        submit! show/submit!]
    (try
      (sent! f)
      (note! f :note-on 36)
      (at! f 12)
      (is (= [[:red :live-capture-clip]] (capture-instances rt)))
      ;; The owner queue refuses the decoder's first end, as a full queue would.
      (with-redefs [show/submit! (fn [runtime & args]
                                   (let [payload (last args)]
                                     (if (and (map? payload) (= :instance/end (:op payload))
                                              (= :live-capture-clip (get-in payload [:source :adapter])) (zero? @refused))
                                       (do (swap! refused inc) (deliver (promise) nil)
                                           (doto (promise) (deliver {:status :rejected :command-id (:command-id payload)})))
                                       (apply submit! runtime args))))]
        (note! f :note-off 36)
        (at! f 13)
        (is (= 1 @refused))
        (at! f 14)
        (at! f 15))
      (is (= [] (capture-instances rt)) "the second attempt ended the run")
      (finally (show/stop! rt)))))

(deftest stale-bindings-stop-claiming-and-capture-playback-never-reaches-the-pads
  (let [{:keys [rt ls] :as f} (fixture)]
    (try
      (let [[host] (sent! f)]
        (note! f :note-on 36)
        (at! f 12)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (testing "after a Set reload the capture track comes back under another ID: the binding is dropped and its run released"
          (swap! ls (fn [s] (-> s (update :tracks (fn [ts] (mapv #(if (:companion? %) (assoc % :track-id "track:500") %) ts)))
                                (assoc :playing {"track:500" (get-in s [:playing (:track-id host)])}))))
          (let [before (count (history rt (constantly true)))]
            (note! f :note-on 37)
            (at! f 13)
            (at! f 14)
            (is (= [] (capture-instances rt)) "red released, blue not launched through pad 37 or the decoder")
            (is (empty? (for [[c a] (drop before (history rt (constantly true)))
                              :when (and (= :cue/launch (:op c)) (= :accepted (:status a)))] c)))
            (let [p (playback rt)]
              (is (false? (:bound? p)))
              (is (= {:reason :track-changed :track-id "track:500" :track-name "Tolglow Capture"} (:stale p)))
              (is (= 1 (:unbound-dropped p))))))
        (testing "a rerun of setup binds the track again by name"
          (is (:ready? (show/setup-live-capture! rt)))
          (note! f :note-on 37)
          (at! f 15)
          (is (= [[:blue :live-capture-clip]] (capture-instances rt)))))
      (finally (show/stop! rt)))))

(deftest a-loaded-show-captures-only-its-own-performance
  (let [{:keys [rt ls manager requests] :as f} (fixture)
        outgoing {:adapter :push :session-id "outgoing-capture"}
        incoming {:adapter :push :session-id "incoming-capture"}
        saved-layout (-> (clip/allocate-layout {} registry {:cues [:amber]})
                         (assoc-in [:cues :amber :pitch] 62))
        saved-capture (live-capture/saved-state
                       {:layout saved-layout :desired (live/desired-setup saved-layout {})})
        saved-source (-> (persistence/read-string (show/export-show-source rt)) :model
                         (assoc :show-id :restored-capture)
                         (assoc-in live-capture/saved-path saved-capture)
                         persistence/write-string)
        capture-options {:bars 2 :end-beat 8}
        send-options (assoc capture-options :capture? true :focus? false)
        committed-capture #(get-in (persistence/read-string (show/export-show-source rt))
                                   (into [:model] live-capture/saved-path))
        writes #(count (filter #{:write-clip :extend-clip} @requests))
        step! (fn [fixture beat command]
                (let [reply (show/submit! rt command)]
                  (at! fixture beat)
                  (let [ack (deref reply 5000 nil)]
                    (is (= :accepted (:status ack)))
                    ack)))]
    (try
      (at! f 0)
      (start-bridge! f)
      (let [old-run (sync/active-run-id manager)
            old-id (:instance-id (step! f 1 {:op :cue/launch :cue-id :red :source outgoing
                                              :command-id "outgoing-launch" :launch {:mode :persistent}}))]
        (step! f 5 {:op :instance/end :instance-id old-id :source outgoing :command-id "outgoing-release"})
        (at! f 8)
        (let [sent (show/send-capture! rt send-options)
              clip-id (get-in sent [:live :clips 0 :clip-id])
              track-id (get-in sent [:live :clips 0 :track-id])]
          (is (= :sent (get-in sent [:live :status])))
          (is (= [:red] (:cues sent)))
          (fake/set-song-beat! ls 0)
          (is (= :executed (:status (live/request! (live/open (fake/transport ls) {}) :fire-clip {:clip-id clip-id}))))
          (is (true? (:accepted? (note! f :note-on 36))))
          (at! f 9)
          (is (= [[:red :live-capture-clip]] (capture-instances rt)))
          (let [loaded (show/submit! rt :import {:source saved-source})
                before-writes (writes)]
            ;; The restore tick acknowledges the new show but does not fold observations.
            (show/tick! rt 5000)
            (is (= :accepted (:status (deref loaded 5000 nil))))
            (is (= :restored-capture (get-in @(:state rt) [:model :show-id])))
            (let [new-manager (connections/sync (:connections rt))
                  restored (assoc f :manager new-manager)]
              (start-bridge! restored)
              (testing "an immediate Send and Capture leave the restored layout and Set untouched"
                (is (zero? (:retained-events (show/capture-action! rt :status {}))))
                (let [result (show/send-capture! rt send-options)]
                  (is (= [:empty :nothing-to-send] [(:status result) (get-in result [:live :status])])))
                (is (= :empty (:status (show/capture-phrase! rt capture-options))))
                (is (= before-writes (writes)))
                (is (= saved-capture (committed-capture))))
              (testing "the replaced Live run cannot feed the new show"
                (is (not= old-run (sync/active-run-id new-manager)))
                (is (false? (:accepted? (show/sync-action! rt :live
                                          {:protocol-version 1 :bridge-id "tolglow-m4l"
                                           :sync-session-id old-run :event-id "outgoing-late-note"
                                           :kind "midi" :event {:type "note-on" :origin "live-playback"
                                                                :track-id track-id :note 36 :velocity 127 :channel 1}}))))
                (is (empty? (capture-instances rt))))
              (testing "the first new performance is captured, sent and saved with the restored reservation"
                (let [new-id (:instance-id (step! restored 1 {:op :cue/launch :cue-id :blue :source incoming
                                                              :command-id "incoming-launch"
                                                              :launch {:mode :persistent}}))]
                  (is (= (:session-id incoming)
                         (get-in @(:state rt) [:model :control :history "incoming-launch" :command :source :session-id])))
                  (step! restored 5 {:op :instance/end :instance-id new-id :source incoming :command-id "incoming-release"})
                  (at! restored 8)
                  (let [result (show/send-capture! rt send-options)
                        layout (:layout (committed-capture))
                        decoded (live/import-clips! (live/open (fake/transport ls) {})
                                                    (get-in result [:live :clips]) layout {})]
                    (is (= :sent (get-in result [:live :status])))
                    (is (= [:blue] (:cues result)))
                    (is (= [:blue] (mapv :cue-id (:notes decoded))))
                    (is (= #{:amber :blue} (set (keys (:cues layout)))))
                    (is (= 62 (get-in layout [:cues :amber :pitch]))))))))))
      (finally (show/stop! rt)))))

(deftest a-loaded-show-drops-capture-playback-until-setup
  (let [{:keys [rt ls] :as f} (fixture)]
    (try
      (sent! f)
      (let [source (show/export-show-source rt)
            ls2 (fake/create {:tracks [{:name "Tolglow Capture" :arm? true :companion? true :input {:port "Tolglow" :channel 16}}]
                              :companion? false :envelope-lanes? true})
            {rt2 :rt :as f2} (fixture ls2)
            ;; A load replaces the sync manager.
            f2* #(assoc f2 :manager (connections/sync (:connections rt2)))]
        (try
          (at! f2 0)
          (let [reply (show/submit! rt2 :import {:source source})]
            (at! f2 1)
            (is (= :accepted (:status (deref reply 2000 ::missing)))))
          ;; The show file wanted its Live bridge running: it resumes on load.
          (let [deadline (+ (System/currentTimeMillis) 5000)]
            (while (and (not (live-sync/bridge-connected? (:manager (f2*)))) (< (System/currentTimeMillis) deadline))
              (Thread/sleep 5)))
          (when-not (live-sync/bridge-connected? (:manager (f2*))) (start-bridge! (f2*)))
          (swap! ls2 assoc :playing {"track:1" {:clip-id "kept" :from 0}})
          (let [before (count (history rt2 (constantly true)))]
            (note! (f2*) :note-on 36)
            (at! (f2*) 2)
            (is (empty? (for [[c a] (drop before (history rt2 (constantly true)))
                              :when (and (= :cue/launch (:op c)) (= :accepted (:status a)))] c))
                "a kept capture clip does not launch whatever sits on pad 36")
            (is (= 1 (:unbound-dropped (playback rt2)))))
          (is (:ready? (show/setup-live-capture! rt2)))
          (note! (f2*) :note-off 36)
          (note! (f2*) :note-on 36)
          (at! (f2*) 3)
          (is (= [[:red :live-capture-clip]] (capture-instances rt2)))
          (finally (show/stop! rt2))))
      (finally (show/stop! rt)))))

(deftest saved-capture-data-carries-no-live-ids-and-refuses-newer-versions
  (let [layout (clip/allocate-layout {} registry {:cues [:red] :params []})
        desired (live/desired-setup layout {})
        valid {:version 1 :layout (dissoc layout :unassigned) :desired desired}]
    (doseq [bad [(assoc-in valid [:desired :tracks 0 :track-id] "track:3")
                 (assoc-in valid [:layout :clip-id] "clip:9")
                 (assoc-in valid [:layout :cues :red :clip-id] "clip:9")]]
      (is (re-find #"Live session IDs are never saved"
                   (ex-message (is (thrown? clojure.lang.ExceptionInfo (live-capture/validate-saved bad)))))))
    (testing "a migration step that does not raise the version is refused instead of looping"
      ;; Bounded, so a regression fails instead of hanging the suite.
      (let [run (future (with-redefs [live-capture/saved-version 2]
                          (binding [live-capture/*migrations* {1 identity}]
                            (try (live-capture/migrate-saved valid) ::returned
                                 (catch clojure.lang.ExceptionInfo e (:code (ex-data e)))))))
            outcome (deref run 2000 ::hung)]
        (when (= ::hung outcome) (future-cancel run))
        (is (= :migration-without-progress outcome))))
    (let [e (is (thrown? clojure.lang.ExceptionInfo (live-capture/validate-saved (assoc valid :version 2))))]
      (is (re-find #"saved by a newer Tolglow" (ex-message e)))
      (is (= :newer-capture-data (:code (ex-data e)))))
    (is (= valid (live-capture/saved-state {:layout (-> layout (assoc :clip-id "clip:9") (assoc-in [:cues :red :track-id] "track:3"))
                                            :desired (assoc-in desired [:tracks 0 :track-id] "track:3")}))
        "saving keeps only the documented keys")))

(deftest a-late-receipt-never-rolls-back-a-newer-handoff
  (let [ls (fake/create {:tracks [] :envelope-lanes? true})
        gate (promise)
        first-handoff (atom true)
        requests (atom [])
        inner (bridge-factory ls requests (atom false))
        ;; The first handoff's receipt is held back and then lost, as a slow
        ;; companion would answer it after the operator handed the surface on.
        factory (fn [settings]
                  (let [t (inner settings)]
                    (assoc t :request! (fn [handle id op payload]
                                         (if (and (= :handoff op) (compare-and-set! first-handoff true false))
                                           (do (deref gate 5000 nil) {:id id :status :indeterminate})
                                           ((:request! t) handle id op payload))))))
        rt (show/create-runtime
            {:model (control/new-show {:show-id :late-receipt :transport {:playing? true :beat 0.0 :bpm 120.0}
                                       :registry registry :pages {:pads page}
                                       :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
             :sink {:send! (fn [_ _])} :workspace-options nil :live-runs false
             :sync-options {:live-factory factory}})
        manager (connections/sync (:connections rt))
        f {:rt rt :ls ls :manager manager :serial (atom 0)}
        mode #(get-in (sync/export-state manager) [:config :live :mode])]
    (try
      (at! f 0)
      (start-bridge! f)
      (show/sync-action! rt :handoff {:mode :live})      ; A: its receipt is late
      (show/sync-action! rt :handoff {:mode :lighting})  ; B
      (show/sync-action! rt :handoff {:mode :live})      ; C
      (session/flush! manager)
      (deliver gate true)
      (let [deadline (+ (System/currentTimeMillis) 5000)]
        (while (and (not= 2 (count (filter #{:handoff} @requests))) (< (System/currentTimeMillis) deadline))
          (Thread/sleep 10)))
      (session/flush! manager)
      (Thread/sleep 50)
      (session/flush! manager)
      (is (= :live (mode)) "A's lost receipt did not undo C")
      (is (= :live (:mode @ls)))
      (finally (show/stop! rt)))))

(deftest a-short-note-whose-off-shares-the-batch-ends
  (let [{:keys [rt] :as f} (fixture)]
    (try
      (let [[host] (sent! f)
            ev (fn [t e] (show/live-capture-playback! rt (merge {:channel 1 :origin :live-playback :track-id (:track-id host)
                                                                 :track-name (:name host) :time-ms t} e)))]
        (testing "note-on and note-off 5 ms apart reach one owner cycle and one batch: the cue still ends"
          (ev 1000 {:type :note-on :note 36 :velocity 127})
          (ev 1005 {:type :note-off :note 36 :velocity 0})
          (at! f 12)
          (at! f 13)
          (is (= [] (capture-instances rt))))
        (testing "on, off, on within the window: one run stays, the one the last note-on started"
          (ev 2000 {:type :note-on :note 36 :velocity 127})
          (ev 2003 {:type :note-off :note 36 :velocity 0})
          (ev 2006 {:type :note-on :note 36 :velocity 127})
          (at! f 14)
          (at! f 15)
          (is (= [[:red :live-capture-clip]] (capture-instances rt)))
          (ev 3000 {:type :note-off :note 36 :velocity 0})
          (at! f 16)
          (is (= [] (capture-instances rt)))))
      (finally (show/stop! rt)))))

(deftest a-refused-start-up-handoff-takes-the-surface-back
  (let [{:keys [rt ls manager] :as f} (fixture)
        mode #(get-in (sync/export-state manager) [:config :live :mode])]
    (try
      (at! f 0)
      ;; Saved settings want Live mode; the companion starts in lighting and
      ;; refuses the handoff the bridge sends to bring it in line.
      (apply fake/inject-fault! ls :handoff (repeat 3 :refuse))
      (show/sync-action! rt :configure {:config {:live {:enabled? true :mode :live}} :page-id "pads"})
      (show/sync-action! rt :start {})
      (let [deadline (+ (System/currentTimeMillis) 5000)]
        (while (and (not= :lighting (mode)) (< (System/currentTimeMillis) deadline))
          (at! f 1)
          (Thread/sleep 25)))
      (is (some #(= :handoff (first %)) (:requests @ls)) "the bridge sent the start-up handoff")
      (is (= :lighting (mode)) "its refusal took the surface back")
      (is (= :lighting (:mode @ls)))
      (finally (show/stop! rt)))))

(deftest only-a-recent-companion-status-confirms-forwarding
  (let [{:keys [rt ls manager] :as f} (fixture)]
    (try
      (let [[host] (sent! f)]
        (await-companion! f 12 #(and (= (:track-id host) (:capture-host %)) (:capture-playing? %)))
        (is (true? (:companion-host? (playback rt))))
        (note! f :note-on 36)
        (at! f 12)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (testing "when inspections keep failing the last status ages out: nothing confirms forwarding"
          (apply fake/inject-fault! ls :inspect (repeat 200 :refuse))
          (await-companion! f 13 nil?)
          (is (nil? (:companion-host? (playback rt))) "Studio waits for the companion's status")
          (is (= :executed (:status (show/focus-capture! rt {:handoff? true}))))
          (at! f 14)
          (at! f 15)
          (is (= [] (capture-instances rt)) "the handoff into Live released the run")
          (is (false? (:live-mode-return? (playback rt))))))
      (finally (show/stop! rt)))))

(deftest concurrent-captures-never-lose-a-layout-address-or-share-an-id
  (let [{:keys [rt] :as f} (fixture)
        state (:phrase-capture rt)]
    (try
      (at! f 0)
      (perform! f)
      ;; Bar 1 holds red's launch, bar 2 blue's: two captures that each add
      ;; one cue to an empty layout, raced the way Push and Studio can race.
      (dotimes [round 100]
        (swap! state assoc :layout {} :captures 0 :last nil)
        (let [go (promise)
              a (future @go (show/capture-action! rt :capture {:bars 1 :end-beat 4}))
              b (future @go (show/capture-action! rt :capture {:bars 1 :end-beat 8}))
              _ (deliver go true)
              ra (deref a 5000 ::hung)
              rb (deref b 5000 ::hung)]
          (when (or (not= #{1 2} (hash-set (:capture-id ra) (:capture-id rb)))
                    (not= #{:red :blue} (set (keys (:cues (:layout @state))))))
            (is false (str "round " round ": ids " [(:capture-id ra) (:capture-id rb)]
                           ", cues " (keys (:cues (:layout @state))))))))
      (is (= 2 (:captures @state)))
      (is (= #{:red :blue} (set (keys (:cues (:layout @state))))))
      (finally (show/stop! rt)))))

(deftest a-lost-release-across-hand-back-clears-on-the-next-clip-note
  (let [{:keys [rt] :as f} (fixture)]
    (try
      (let [[host] (sent! f)]
        (await-companion! f 12 #(and (= (:track-id host) (:capture-host %)) (:capture-playing? %)))
        (note! f :note-on 36)
        (at! f 13)
        (is (= :executed (:status (show/focus-capture! rt {:handoff? true}))))
        (at! f 14)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        ;; Simulate a loop edit that suppressed the original note-off.
        (show/sync-action! rt :handoff {:mode :lighting})
        (at! f 15)
        (note! f :note-on 36)
        (at! f 16)
        (is (= [[:red :live-capture-clip]] (capture-instances rt)))
        (note! f :note-off 36)
        (at! f 17)
        (is (empty? (capture-instances rt))))
      (finally (show/stop! rt)))))

(deftest restart-readback-keeps-a-held-note-on-the-confirmed-capture-host
  (let [{:keys [rt ls manager] :as f} (fixture)
        owner-blocked (promise)
        release-owner (promise)
        inspect-blocked (promise)
        release-inspect (promise)
        emit! session/emit!]
    (try
      (let [[host] (sent! f)
            run (:active @(:state manager))
            request! (get-in @(:resources run) [:live :transport :request!])]
        (is (= :executed (:status (show/focus-capture! rt {:handoff? true}))))
        ;; Park periodic polling so the barrier holds only the fresh inspect
        ;; scheduled by rebind, after invalidating the unsent Lighting handoff.
        (reset! (:next-poll run) Long/MAX_VALUE)
        (let [drained (promise)]
          (is (session/enqueue-io! manager run #(deliver drained true)))
          (is (true? (deref drained 5000 false))))
        (swap! (:resources run) assoc-in [:live :transport :request!]
               (fn [handle id op args]
                 (when (and (= :inspect op) (not (realized? inspect-blocked)))
                   (deliver inspect-blocked true)
                   (is (true? (deref release-inspect 10000 false))))
                 (request! handle id op args)))
        (with-redefs [session/emit! (fn [m run event]
                                     (when (and (identical? m manager) (= :surface/mode (:type event))
                                                (= :lighting (:mode event)) (not (realized? owner-blocked)))
                                       (deliver owner-blocked true)
                                       (is (true? (deref release-owner 10000 false))))
                                     (emit! m run event))]
          (is (:accepted? (show/sync-action! rt :handoff {:mode :lighting})))
          (is (true? (deref owner-blocked 5000 false)))
          (let [reply (show/submit! rt {:op :show/restart :command-id "capture-restart"})]
            (show/tick! rt 5000)
            (is (= :accepted (:status (deref reply 5000 {})))))
          (deliver release-owner true)
          (is (true? (deref inspect-blocked 5000 false)))
          (is (:accepted? (note! f :note-on 36)))
          (at! f 12)
          (at! f 13)
          (is (= [[:red :live-capture-clip]] (capture-instances rt)))
          (deliver release-inspect true)
          (await-companion! f 14 #(and (= (:track-id host) (:capture-host %)) (:capture-playing? %)))
          (at! f 15)
          (is (= :live (:mode @ls) (get-in (sync/export-state manager) [:config :live :mode])))
          (is (= [[:red :live-capture-clip]] (capture-instances rt))
              "Fresh confirmed playback keeps the new epoch's held note")
          (is (:accepted? (note! f :note-off 36)))
          (at! f 16)
          (at! f 17)
          (is (empty? (capture-instances rt)) "The clip's note-off still releases it")))
      (finally
        (deliver release-owner true)
        (deliver release-inspect true)
        (show/stop! rt)))))


(deftest setup-keeps-addresses-allocated-while-the-companion-answers
  (let [{:keys [rt] :as f} (fixture)
        entered (promise)
        resume (promise)
        setup! live-capture/setup!]
    (try
      (at! f 0)
      (start-bridge! f)
      (let [red (show/submit! rt :command {:op :cue/launch :cue-id :red :source performer
                                           :launch {:mode :persistent}})]
        (at! f 1)
        (is (= :accepted (:status (deref red 2000 nil)))))
      (at! f 4)
      (show/capture-phrase! rt {:bars 1 :end-beat 4})
      (is (= #{:red} (set (keys (get-in @(:phrase-capture rt) [:layout :cues])))))
      (with-redefs [live-capture/setup! (fn [connection desired conflict]
                                          (deliver entered true)
                                          (when-not (deref resume 5000 false) (throw (ex-info "Setup barrier timed out" {})))
                                          (setup! connection desired conflict))]
        (let [reply (future (show/setup-live-capture! rt))]
          (try
            (is (true? (deref entered 5000 false)))
            (let [blue (show/submit! rt :command {:op :cue/launch :cue-id :blue :source performer
                                                  :launch {:mode :persistent}})]
              (at! f 5)
              (is (= :accepted (:status (deref blue 2000 nil)))))
            (at! f 8)
            (show/capture-phrase! rt {:bars 1 :end-beat 8})
            (let [allocated (:layout @(:phrase-capture rt))]
              (is (= #{:red :blue} (set (keys (:cues allocated)))))
              (deliver resume true)
              (is (:ready? (deref reply 5000 nil)))
              (let [{:keys [layout last player]} @(:phrase-capture rt)]
                (is (= allocated layout (:layout last) (:layout player)))))
            (finally (deliver resume true)))))
      (finally (show/stop! rt)))))

(deftest loading-a-show-during-live-setup-retires-the-pending-send
  (let [{:keys [rt] :as f} (fixture)
        entered (promise)
        resume (promise)
        writes (atom 0)
        setup! live-capture/setup!]
    (try
      (at! f 0)
      (let [saved (show/export-show-source rt)]
        (perform! f)
        (start-bridge! f)
        (with-redefs [live-capture/setup! (fn [conn desired conflict]
                                            (let [verdict (setup! conn desired conflict)]
                                              (deliver entered true)
                                              (when-not (deref resume 10000 false)
                                                (throw (ex-info "No show replacement" {})))
                                              verdict))
                      live-capture/write! (fn [& _] (swap! writes inc) {:clips []})]
          (let [result (future
                         (try
                           (show/send-capture! rt {:bars 2 :end-beat 8})
                           (catch clojure.lang.ExceptionInfo ex (ex-data ex))))]
            (try
              (is (true? (deref entered 10000 false)))
              (let [loaded (show/submit! rt :import {:source saved})]
                (show/tick! rt 4500)
                (is (= :accepted (:status (deref loaded 5000 nil)))))
              (deliver resume true)
              (is (= {:http/status 409 :reason :show-replaced} (deref result 5000 nil)))
              (is (zero? @writes))
              (is (= [{} nil nil nil nil nil]
                     ((juxt :layout :desired :setup :binding :sent :player) @(:phrase-capture rt))))
              (finally (deliver resume true))))))
      (finally (show/stop! rt)))))

(deftest loading-a-show-retires-a-send-waiting-for-the-capture-lock
  (let [{:keys [rt] :as f} (fixture)
        entered (promise)
        queued (promise)
        resume (promise)
        setup-calls (atom 0)
        connection-calls (atom 0)
        setup! live-capture/setup!
        bridge-connection show/live-bridge-connection
        outcome (fn [operation]
                  (try (operation) (catch clojure.lang.ExceptionInfo ex (ex-data ex))))
        stale {:http/status 409 :reason :show-replaced}
        capture-state #(select-keys @(:phrase-capture rt) [:layout :captures :last :setup :sent :player])]
    (try
      (at! f 0)
      (let [saved (show/export-show-source rt)]
        (perform! f)
        (start-bridge! f)
        (with-redefs [show/live-bridge-connection (fn [runtime & [admit?]]
                                                    (let [connection (bridge-connection runtime admit?)]
                                                      (when (= 2 (swap! connection-calls inc))
                                                        (deliver queued true))
                                                      connection))
                      live-capture/setup! (fn [connection desired conflict]
                                            (if (= 1 (swap! setup-calls inc))
                                              (let [verdict (setup! connection desired conflict)]
                                                (deliver entered true)
                                                (when-not (deref resume 10000 false)
                                                  (throw (ex-info "Setup barrier timed out" {})))
                                                verdict)
                                              (throw (ex-info "Queued send reached setup" {:test :stale-setup}))))]
          (let [first-setup (future (outcome #(show/setup-live-capture! rt)))]
            (try
              (is (true? (deref entered 10000 false)))
              (let [send (future (outcome #(show/send-capture! rt {:bars 2 :end-beat 8})))
                    _ (is (true? (deref queued 10000 false)) "Send resolved the old bridge before the import")
                    loaded (show/submit! rt :import {:source saved})]
                (show/tick! rt 4500)
                (is (= :accepted (:status (deref loaded 5000 nil))))
                (perform! (assoc f :manager (connections/sync (:connections rt))))
                (is (= :captured (:status (show/capture-phrase! rt {:bars 2 :end-beat 8}))))
                (let [before (capture-state)]
                  (deliver resume true)
                  (is (= stale (deref first-setup 5000 nil)))
                  (is (= stale (deref send 5000 nil)))
                  (is (= before (capture-state)) "The queued request left the new capture alone")
                  (is (= 1 @setup-calls))))
              (finally (deliver resume true))))))
      (finally (show/stop! rt)))))
