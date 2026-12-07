(ns tolglow.surface.pad-takeover
  "Pad ownership for a Push overlay that takes the pads while it is open
  (the step overlay, the macro draft). Each pad's release and pressure go to
  whoever took its press: a pad held when the overlay opens stays with the
  layers below, and one pressed in the overlay stays with the overlay even
  after it closes. The value is a map {:down :own :foreign} of pad
  control IDs, kept in the overlay's own state.")

(def initial {:down #{} :own #{} :foreign #{}})

(defn pad-event? [{:keys [type]}] (contains? #{:pad :poly-pressure} type))

(defn opened
  "The overlay opens: pads already down (and not its own) stay below."
  [{:keys [down own] :as takeover}]
  (assoc takeover :foreign (set (remove (set own) down))))

(defn- released [takeover control-id]
  (-> takeover (update :down disj control-id) (update :own disj control-id) (update :foreign disj control-id)))

(defn route
  "Where a pad event goes, and the takeover after it: [:below t], [:mine t]
  (the overlay acts on it) or [:swallow t] (a late release of the overlay's
  own press). Non-pad events are [:other takeover]."
  [takeover open? {:keys [type control-id pressed?] :as event}]
  (let [takeover (merge initial takeover)
        press? (and (= :pad type) pressed?)
        release? (and (= :pad type) (not pressed?))
        tracked (cond press? (update takeover :down conj control-id)
                      release? (update takeover :down disj control-id)
                      :else takeover)]
    (cond
      (not (pad-event? event)) [:other takeover]
      (contains? (:foreign takeover) control-id) [:below (cond-> tracked release? (released control-id))]
      (and (not open?) (contains? (:own takeover) control-id)) [:swallow (cond-> tracked release? (released control-id))]
      open? [:mine (cond press? (update tracked :own conj control-id)
                         release? (released tracked control-id)
                         :else tracked)]
      :else [:below tracked])))

(defn stale
  "Track a pad event that arrived while input was stale, so ownership stays exact."
  [takeover {:keys [type control-id pressed?]}]
  (let [takeover (merge initial takeover)]
    (cond
      (not= :pad type) takeover
      pressed? (update takeover :down conj control-id)
      :else (released takeover control-id))))
