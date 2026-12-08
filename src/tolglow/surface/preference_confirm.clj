(ns tolglow.surface.preference-confirm
  "A controller's own confirmation of a like, dislike or keep press (#838).

  Studio's toast names the agent change a press counted for; a press from a
  Push button shows the same sentence on the Push's display and flashes the
  button it came from, so the player sees what was credited without looking
  away. The session already receives the owner's receipt for each command it
  sent (:ack); this wrap keeps the last :preference/signal receipt, and for
  hold-ms the display carries :notice {:text :tone} over whatever view is up
  and the pressed button blinks in the tone's colour, then the button's own
  LED comes back."
  (:require [tolglow.studio.actions :as actions]
            [tolglow.surface.push :as push]))

(def hold-ms
  "How long the display shows the confirmation."
  2500)

(def flash-ms
  "Half a flash period of the pressed button, and how long it flashes: two
  blinks."
  (* 4 150))

(def ^:private blink-ms 150)

(def tones
  "Colour of each tone on the button (the display styles it itself)."
  {:liked [0 1 0] :disliked [1 0 0] :neutral [0.5 0.5 0.5]})

(def push-palette
  "The palette entries both Pushes' factory palettes share (Ableton's
  documented defaults), for the flash."
  {0 [0 0 0] 122 [1 1 1] 123 [0.5 0.5 0.5] 124 [0.25 0.25 0.25] 125 [0 0 1] 126 [0 1 0] 127 [1 0 0]})

(def ^:private verbs {:like "Liked" :dislike "Disliked" :keep "Kept"})

(defn notice
  "The display notice for a receipt of a :preference/signal command:
  {:text :tone}. tone is :liked (like or keep, credited, weighs 1),
  :disliked (dislike, credited, weighs 1) or :neutral (nothing credited, a
  weight of 0, another signal, or a refusal, which shows its message)."
  [command receipt]
  (let [signal (some-> (:signal command) keyword)
        result (:result receipt)
        accepted? (= :accepted (some-> (:status receipt) keyword))
        counts? (and accepted? (:bound result) (number? (:weight result)) (pos? (:weight result)))]
    (if accepted?
      {:text (actions/preference-toast (verbs signal (str "Recorded " (some-> signal name))) result)
       :tone (cond (not counts?) :neutral (= :dislike signal) :disliked :else :liked)}
      {:text (or (:message receipt) "The show refused the press.") :tone :neutral})))

(defn- address-key [message] (when (and (vector? message) (= 3 (count message))) [(first message) (second message)]))

(defn wrap
  "Wrap a Push profile, outside the bindings that send the presses.
  button: event -> pressed button id or nil; address: id -> its LED
  {:channel :controller} or nil; palette: velocity -> [r g b]. The display
  notice applies when the profile draws a display (display? true)."
  [profile {:keys [button address palette display?]}]
  (let [{:keys [input feedback ack stop]} profile]
    (cond-> (assoc profile
                   :input (fn [state event model envelope]
                            (let [result (input state event model envelope)
                                  id (button event)]
                              (cond-> result
                                (and id (some #(= :preference/signal (:op %)) (:commands result)))
                                (assoc-in [:state ::pressed] id))))
                   :ack (fn [state command receipt]
                          (if (= :preference/signal (:op command))
                            {:state (assoc state ::confirm {:notice (notice command receipt) :button (::pressed state) :at nil})
                             :commands []}
                            (if ack (ack state command receipt) {:state state :commands []}))))
      feedback
      (assoc :feedback
             (fn [state model envelope]
               (let [base (feedback state model envelope)
                     current (:state base state)
                     time (long (or (:time-ms envelope) 0))
                     confirm (cond-> (::confirm current) (and (::confirm current) (nil? (:at (::confirm current)))) (assoc :at time))
                     age (when confirm (- time (:at confirm)))
                     ;; The last LED message each address got from below, to give the button back.
                     below (reduce (fn [m message] (if-let [k (address-key message)] (assoc m k message) m))
                                   (::below current {}) (:midi base))
                     {:keys [channel controller]} (when confirm (some-> (:button confirm) address))
                     led (when controller [(bit-or 0xb0 (or channel 0)) controller])
                     flashing? (and led (< age flash-ms))
                     led-value (when flashing?
                                 (if (odd? (quot age blink-ms)) 0
                                     (push/nearest-palette-index palette (tones (get-in confirm [:notice :tone])))))
                     flashed (::flashed current)
                     restore (when (and flashed (not flashing?)) (or (get below flashed) (conj flashed 0)))
                     showing? (and display? confirm (< age hold-ms))
                     view (when display? (or (:display base) (get-in current [:controls :last-display]) (:last-display current)))
                     decorated (when (and showing? view) (assoc view :notice (:notice confirm)))
                     drawn (::drawn current)
                     display (cond decorated (when (or (:display base) (not= decorated drawn)) decorated)
                                   drawn view)
                     midi (cond-> (vec (if led (remove #(= led (address-key %)) (:midi base)) (:midi base)))
                            (and led-value (not= led-value (::sent-value current))) (conj (conj led led-value))
                            restore (conj restore))]
                 (cond-> (assoc base :midi midi
                                :state (cond-> (assoc current ::below below ::drawn decorated
                                                      ::flashed (when flashing? led) ::sent-value (when flashing? led-value))
                                         confirm (assoc ::confirm confirm)
                                         (and confirm (>= age (max hold-ms flash-ms))) (dissoc ::confirm)))
                   display (assoc :display display)))))
      stop
      (assoc :stop (fn [state model envelope disconnected?]
                     (let [result (or (stop state model envelope disconnected?) {:state state})]
                       (update result :state dissoc ::pressed ::confirm ::below ::drawn ::flashed ::sent-value)))))))
