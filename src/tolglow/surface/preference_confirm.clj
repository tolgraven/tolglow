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

(def ^:private blink-ms
  "Half a blink of the pressed button."
  150)

(def flash-ms
  "How long the pressed button flashes: two blinks. On a white-only button
  the tone's colour reads as brightness, so it only blinks."
  (* 4 blink-ms))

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
        ;; Afterglow merges a domain operation's result into its receipt.
        result (select-keys receipt [:bound :weight :event-id])
        accepted? (= :accepted (some-> (:status receipt) keyword))
        counts? (and accepted? (:bound result) (number? (:weight result)) (pos? (:weight result)))]
    (if accepted?
      {:text (actions/preference-toast (verbs signal (str "Recorded " (some-> signal name))) result)
       :tone (cond (not counts?) :neutral (= :dislike signal) :disliked :else :liked)}
      {:text (or (:message receipt) "The show refused the press.") :tone :neutral})))

(defn- address-key [message] (when (and (vector? message) (= 3 (count message))) [(first message) (second message)]))

(def ^:private state-keys [::pressed ::confirm ::below ::view-below ::drawn ::flashed ::sent-value])

(defn wrap
  "Wrap a Push profile, outside the bindings that send the presses.
  button: event -> pressed button id or nil; address: id -> its LED
  {:channel :controller} or nil; palette: velocity -> [r g b]. The display
  notice applies when the profile draws a display (display? true): over
  the last view any inner layer drew, which comes back when it ends. While
  the button flashes, what lower layers send it waits; the last of that
  goes out once the flash ends."
  [profile {:keys [button address palette display?]}]
  (let [{:keys [input feedback ack stop]} profile]
    (cond-> (assoc profile
                   :input (fn [state event model envelope]
                            (let [result (input state event model envelope)]
                              (if (some #(= :preference/signal (:op %)) (:commands result))
                                ;; nil when the press came from a pad or knob: then no button flashes.
                                (assoc result :state (assoc (:state result state) ::pressed (button event)))
                                result)))
                   :ack (fn [state command receipt]
                          (if (= :preference/signal (:op command))
                            {:state (-> state
                                        (assoc ::confirm {:notice (notice command receipt) :button (::pressed state) :at nil})
                                        (dissoc ::pressed))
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
                     led (when (and controller (< age flash-ms)) [(bit-or 0xb0 (or channel 0)) controller])
                     led-value (when led
                                 (if (odd? (quot age blink-ms)) 0
                                     (push/nearest-palette-index palette (tones (get-in confirm [:notice :tone])))))
                     flashed (::flashed current)
                     ;; A flash that ended, or that another press took over, gets its own light back.
                     restore (when (and flashed (not= flashed led)) (or (get below flashed) (conj flashed 0)))
                     ;; The view the inner layers last drew, not only Afterglow's own.
                     view-below (when display? (or (:display base) (::view-below current)
                                                   (get-in current [:controls :last-display]) (:last-display current)))
                     showing? (and display? confirm (< age hold-ms))
                     decorated (when (and showing? view-below) (assoc view-below :notice (:notice confirm)))
                     drawn (::drawn current)
                     display (cond decorated (when (or (:display base) (not= decorated drawn)) decorated)
                                   drawn view-below)
                     midi (cond-> (vec (remove #(let [k (address-key %)] (and k (or (= k led) (= k flashed)))) (:midi base)))
                            restore (conj restore)
                            (and led (not= [led led-value] (::sent-value current))) (conj (conj led led-value)))]
                 (cond-> (assoc base :midi midi
                                :state (cond-> (assoc current ::below below ::view-below view-below ::drawn decorated
                                                      ::flashed led ::sent-value (when led [led led-value]))
                                         confirm (assoc ::confirm confirm)
                                         (and confirm (>= age (max hold-ms flash-ms))) (dissoc ::confirm)))
                   display (assoc :display display)))))
      stop
      (assoc :stop (fn [state model envelope disconnected?]
                     (let [result (or (stop state model envelope disconnected?) {:state state})
                           flashed (::flashed state)]
                       (cond-> (update result :state #(apply dissoc (or % state) state-keys))
                         ;; A button caught mid-flash goes back to what it showed, unless an
                         ;; inner layer's stop already set it (e.g. turned it off).
                         (and flashed (not disconnected?)
                              (not-any? #(and (vector? %) (= flashed (address-key %))) (:midi result)))
                         (update :midi (fnil conj []) (or (get (::below state) flashed) (conj flashed 0))))))))))
