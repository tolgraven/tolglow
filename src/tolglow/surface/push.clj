(ns tolglow.surface.push
  "Plumbing the Push 2 and Push 3 surface mappings share (#706): one
  selection between a cue grid and the Afterglow profile's edit target, a
  host outbox that is sent outside the session lock, the Capture button, and
  the session connect scaffolding. Nothing here knows a MIDI address; the
  device namespaces (tolglow.surface.push-2, tolglow.surface.push-3) decode
  their own events and pass this namespace device-independent values.

  The grid state of a session lives under ::grid in its Afterglow profile
  state. Its selection keys: :adopted, the committed value last applied;
  :edited, the profile target last seen; :publishing, a profile target
  waiting to be committed; :outbox, the publish request for the host."
  (:require [afterglow.control.devices.session :as session]
            [afterglow.control.devices.transports :as transports]
            [taoensso.timbre :as timbre]
            [tolglow.surface.link :as link]))

(def own-ops
  "Owner ops a surface sends for itself; their receipts never reach the
  Afterglow profile's :ack."
  #{:control-surface/layout :control-surface/bank :instance/move-after})

(defn timeline-zoom-commands
  "Relative detents zoom closer clockwise and farther counterclockwise."
  [steps]
  (if (zero? steps) [] [{:op :timeline/zoom :steps steps}]))

(defn running? [model id] (= :running (get-in model [:instances id :phase])))

(defn fence
  "Stamp grid command templates with the model's show identity, so the
  session refuses them after a show change."
  [model commands]
  (mapv #(merge % (select-keys model [:show-id :epoch])) commands))

(defn isolate
  "Wrap an Afterglow profile so that its :input, :feedback, :stop, :ack,
  :reconcile, :stale-input and :reset-model run on the state without the
  surface's own keys, which are put back on their results. (:advance,
  :display-presented and :start still see them; they only assoc onto the
  state.) It separates the profile from the add-ons, not the add-ons from
  each other: each add-on keeps its own state key."
  [own-keys profile]
  (let [strip #(apply dissoc % own-keys)
        own #(select-keys % own-keys)
        result (fn [f] (fn [state & args]
                         (let [r (apply f (strip state) args)]
                           (if (and r (contains? r :state)) (update r :state merge (own state)) r))))
        local (fn [f] (fn [state & args] (merge (apply f (strip state) args) (own state))))]
    (reduce (fn [p [k wrap]] (if-let [f (get p k)] (assoc p k (wrap f)) p))
            profile
            [[:input result] [:feedback result] [:stop result] [:ack result]
             [:reconcile result] [:stale-input local] [:reset-model local]])))

(defn guarded-stop
  "A surface add-on's :stop. The underlying stop (the Afterglow profile and
  any add-ons below) always runs first and its result is kept; own then adds
  this add-on's teardown to it as (own state result disconnected?). If own
  throws, the add-on's teardown is logged and dropped, never the result
  below it, so held cues, gesture ends and the profile's restore bytes
  still go out. reset returns the add-on's state cleared on a result."
  [underlying own reset]
  (let [underlying (or underlying (fn [state & _] {:state state}))]
    (fn [state model envelope disconnected?]
      (let [result (or (underlying state model envelope disconnected?) {:state state})]
        (try (own state result disconnected?)
             (catch Exception error
               (timbre/warn error "Push surface add-on teardown failed; the profile's teardown still runs")
               (update result :state reset)))))))

;; ---------------------------------------------------------------------------
;; One selection. The surface's committed :selected and the launch the
;; Afterglow profile edits (:selected-instance) are kept equal both ways.

(defn point-at
  "Make a running launch what the Push encoders and display edit. A change
  of launch drops the touches held on the old one, as the Push 2 profile
  does when it changes its own target."
  [state model id]
  (cond-> (-> state
              (assoc :selected-instance id :selected-cue (get-in model [:instances id :cue-id]))
              (assoc-in [::grid :edited] id))
    (and (contains? state :touch-order) (not= id (:selected-instance state)))
    (assoc :touches {} :touch-order [])))

(defn adopt-selection
  "A committed selection change (a pad, Studio, the REPL or a linked member)
  points the encoders at that launch and drops a pending publish, including
  a request already in the outbox."
  [state model v]
  (let [[kind id :as selected] (:selected v)]
    (if (= selected (get-in state [::grid :adopted]))
      state
      (cond-> (update state ::grid assoc :adopted selected :publishing nil :outbox nil)
        (and (= :instance kind) (running? model id)) (point-at model id)))))

(defn follow-committed
  "Before the profile's feedback: adopt a committed change, and when the
  profile's own target is no longer running (a Push pad just stopped it),
  point back at the committed launch instead of letting the display fall
  back to another one."
  [state model v]
  (let [state (adopt-selection state model v)
        [kind id] (:selected v)
        current (:selected-instance state)]
    (if (and (some? current) (not= current id) (not (running? model current))
             (= :instance kind) (running? model id))
      (point-at state model id)
      state)))

(def ^:private retry-refreshes
  "Refreshes to wait for a published selection to commit before sending it
  again (about 200 ms at the 10 ms cadence)."
  20)

(def ^:private max-retries 3)

(defn track-selection
  "After the profile's feedback, against the committed model it saw: a
  running target the profile picked itself (a launch pad and its ack, a cue
  gesture, the display's fallback to the latest launch) becomes a pending
  publish of the shared selection. It is put in the outbox once the surface
  is attached, so a target picked before attach commits is published too.
  If it has not committed after retry-refreshes refreshes (a refusal), it
  is sent again, at most max-retries times. Feedback never dispatches: the
  host sends the outbox outside the session lock (see publisher)."
  [state model v envelope]
  (let [grid (::grid state) current (:selected-instance state) committed (:selected v)
        state (if (= current (:edited grid))
                state
                (update state ::grid assoc :edited current :emitted? false :waited 0 :retries 0 :outbox nil
                        :publishing (when (and (some? current) (running? model current)
                                               (not= [:instance current] committed))
                                      [:instance current])))
        {:keys [publishing emitted? waited retries]} (::grid state)
        emit (fn [state] (update state ::grid assoc :emitted? true :waited 0
                                 :outbox {:id (:command-id envelope) :selected publishing :over committed}))]
    (cond
      (nil? publishing) state
      (= publishing committed) (update state ::grid assoc :publishing nil :outbox nil)
      (not (running? model (second publishing))) (update state ::grid assoc :publishing nil :outbox nil)
      (not (:attached? v)) state
      (not emitted?) (emit state)
      (and (>= (inc (or waited 0)) retry-refreshes) (< (or retries 0) max-retries))
      (-> state emit (update-in [::grid :retries] (fnil inc 0)))
      :else (update-in state [::grid :waited] (fnil inc 0)))))

(defn select-pressed
  "After a Select pad: point the encoders at the chosen launch, even when it
  is already the committed selection, and record it as adopted."
  [state model [kind id :as selection]]
  (cond-> state
    (and (= :instance kind) (running? model id))
    (-> (point-at model id) (assoc-in [::grid :adopted] selection))))

;; ---------------------------------------------------------------------------
;; Capture button (#671)

(defn- capture-button-state [state pressed? command-id]
  (let [held? (get-in state [::capture :held?])]
    (cond
      (and pressed? (not held?))
      (cond-> (assoc-in state [::capture :held?] true)
        command-id (assoc-in [::capture :id] command-id))

      (and (not pressed?) held?)
      (update state ::capture dissoc :held?)

      :else state)))

(defn with-capture-button
  "Claim a configured button. button-state returns true for down, false for
  up and nil for other inputs. Each new press queues one host capture for
  the publisher. Stale input updates the hold without queuing a take."
  [{:keys [input stale-input] :as profile} button-state]
  (assoc profile
         :unique-command-prefix? true
         :input (fn [state event model envelope]
                  (if-some [pressed? (button-state state event)]
                    {:state (capture-button-state state pressed? (:command-id envelope))}
                    (input state event model envelope)))
         :stale-input (fn [state event envelope]
                        (if-some [pressed? (button-state state event)]
                          (capture-button-state state pressed? nil)
                          (if stale-input (stale-input state event envelope) state)))))

(defn with-period-outbox
  "Queue the presented Period Apply for typed dispatch outside session input."
  [{:keys [input reset-model] :as profile}]
  (assoc profile
         :input (fn [state event model envelope]
                  (let [result (input state event model envelope)
                        period? #(= :modulation-bind (:op %))]
                    (if-let [command (some #(when (period? %) %) (:commands result))]
                      (-> result
                          (update :state assoc ::period-outbox (merge command (select-keys envelope [:command-id :show-id :epoch])))
                          (update :commands #(into [] (remove period?) %)))
                      result)))
         :reset-model (fn [state]
                        (dissoc (if reset-model (reset-model state) state) ::period-outbox))))

;; ---------------------------------------------------------------------------
;; LED colours

(defn nearest-palette-index
  "The palette index whose [r g b] (0-1) is nearest color. Black entries
  are never chosen, so a lit control stays visible; of equally near entries
  the highest index wins. nil for a palette with no lit entry."
  [palette color]
  (when-let [lit (seq (remove (fn [[_ rgb]] (every? zero? rgb)) palette))]
    (key (apply min-key (fn [[_ rgb]] (reduce + (map #(let [d (- (double %1) (double %2))] (* d d)) rgb color)))
                (sort-by key lit)))))

(def default-vector-colors
  "The colour each vector component's LED aims for, in component order:
  saturated versions of the hues of the rings Studio draws the components in
  (control-geometry/ring-colors: rust, green, blue, lilac), so that a palette
  of a few strong colours still tells them apart."
  [[1.0 0.25 0.0] [0.25 1.0 0.0] [0.0 0.4 1.0] [0.7 0.2 1.0]])

(defn valid-vector-leds?
  "Whether :leds of a vector takeover is nil or {:colors [[r g b] ...]}, one
  0-1 colour per component (repeating)."
  [leds]
  (let [unit? #(and (number? %) (<= 0 % 1))]
    (or (nil? leds)
        (and (map? leds) (every? #{:colors} (keys leds))
             (let [colors (:colors leds)]
               (or (nil? colors)
                   (and (vector? colors) (seq colors)
                        (every? #(and (sequential? %) (= 3 (count %)) (every? unit? %)) colors))))))))

(defn vector-color
  "The target colour of a component's LED: its :leds :colors entry, else
  default-vector-colors, repeating."
  [leds {:keys [component]}]
  (let [colors (or (seq (:colors leds)) default-vector-colors)]
    (nth colors (mod component (count colors)))))

;; ---------------------------------------------------------------------------
;; Host outbox

(defn grid-state
  "A session's cue grid state: :mode, :source, :shown, held pads and the
  selection outbox."
  [device]
  (get-in (session/snapshot device) [:local ::grid]))

(defn- committed-selection [model! surface-id viewport]
  (try (get-in (link/window (model!) surface-id viewport) [:layout :selected])
       (catch Exception _ ::unavailable)))

(defn- publisher
  "A function that sends a session's newest outbox requests once, even when
  the scheduler and the MIDI input thread both call it.
  - Selection: sent only while it is still the pending target and the
    committed selection is still the one it was queued over: a newer Studio,
    REPL or pad choice that landed in between wins, and the next refresh
    adopts it. Through :publish! (command -> nil, must not wait on the
    owner), or :dispatch! without it.
  - Capture: each press runs the host :capture! (no arguments) once.
  - Period: after a displayed Apply, submit the guarded owner edit once."
  [session-ref {:keys [publish! dispatch! model! capture!] :as options} viewport period-result]
  (let [sent-id (atom nil)
        captured-id (atom nil)
        surface-id (:surface-id options (:session-id options))]
    (fn []
      (when (realized? session-ref)
        (let [{:keys [status generation local]} (session/snapshot @session-ref)
              {:keys [publishing] {:keys [id selected over]} :outbox} (::grid local)
              capture (get-in local [::capture :id])
              period (::period-outbox local)
              seen @sent-id
              seen-capture @captured-id
              seen-period @period-result]
          (when (and id (not= id seen) (= publishing selected)
                     (= over (committed-selection model! surface-id viewport))
                     (compare-and-set! sent-id seen id))
            ((or publish! dispatch!)
             {:op :control-surface/layout :target surface-id :viewport viewport :set {:selected selected}}))
          (when (and capture capture! (not= capture seen-capture) (compare-and-set! captured-id seen-capture capture))
            (capture!))
          (when (and (= :active status) period dispatch! (not= (:command-id period) (:id seen-period)))
            (let [current (session/snapshot @session-ref)
                  claim {:id (:command-id period) :generation generation :receipt {:status :pending}}]
              (when (and (= :active (:status current)) (= generation (:generation current))
                         (= period (get-in current [:local ::period-outbox]))
                         (compare-and-set! period-result seen-period claim))
                (let [receipt (try (dispatch! period)
                                   (catch Exception error
                                     (timbre/warn error "Push Period dispatch failed")
                                     {:status :rejected :reason :device-dispatch-failed}))]
                  (compare-and-set! period-result claim (assoc claim :receipt receipt)))))))))))

(defn period-receipt
  "Read the most recent Period Apply receipt for this active device. A queued
  owner response returns :pending without waiting on the show."
  [device]
  (when-let [result (::period-result device)]
    (let [{:keys [status local generation]} (session/snapshot device)
          {:keys [id receipt] :as apply-result} @result]
      (when (and (= :active status) (= generation (:generation apply-result))
                 (= id (get-in local [::period-outbox :command-id])))
        (let [response (if-let [completion (:completion receipt)]
                         (deref completion 0 (dissoc receipt :completion))
                         receipt)]
          (assoc response :request-id id))))))

(defn publish-pending!
  "Send this session's outbox, if it holds a request not yet sent. Runs
  outside the session lock, after a refresh or an input, so feedback never
  waits on the show owner. Returns the device."
  [device]
  (when-let [publish (::publish device)] (publish))
  device)

(defn refresh!
  "afterglow session/refresh!, then publish-pending!."
  [device]
  (session/refresh! device)
  (publish-pending! device))

(defn connect-session!
  "Open a session for profile with the publisher wrapped around its refresh
  schedule and MIDI input. Without :schedule! it refreshes every :refresh-ms
  (default-refresh-ms), and without :midi or :transport it opens the selected
  MIDI ports. With :schedule! nil call refresh! instead of afterglow
  session/refresh!."
  [options profile viewport default-refresh-ms]
  (let [session-ref (promise)
        period-result (atom nil)
        publish (publisher session-ref options viewport period-result)
        schedule (if (contains? options :schedule!) (:schedule! options)
                     (transports/scheduler (get options :refresh-ms default-refresh-ms)))
        midi (cond (:midi options) (:midi options)
                   (:transport options) (:transport options)
                   :else (transports/midi-transport options))
        options (assoc options
                       :profile profile
                       :schedule! (when schedule (fn [refresh] (schedule (fn [] (refresh) (publish)))))
                       :midi (update midi :open! (fn [open!] (fn [receive!] (open! (fn [input] (receive! input) (publish)))))))
        device (assoc (session/create options) ::publish publish ::period-result period-result)]
    (deliver session-ref device)
    (session/open! device)))
