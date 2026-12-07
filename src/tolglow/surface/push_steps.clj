(ns tolglow.surface.push-steps
  "Push 3 step overlay (#554): the pads show the steps of a sequence, one per
  captured pad in reading order (top-left first), a page at a time. Hold the
  mute button and tap a step to mute or unmute it in the saved sequence and
  its running playback, through the owner's shared :composition-step
  command. While the overlay is open the pads never launch or audition a
  cue.

  Each pad names its step by ID as the overlay last drew it, so a tap edits
  that step even when Studio or the REPL changed the sequence since. While
  Mute is held the pads keep their steps (held-view); a step deleted
  meanwhile goes dark and a tap on it does nothing. Paging stops at the first
  and last page, and the page is clamped when steps are deleted.

  Device-independent apart from the pad orientation and LED bytes, which
  the caller passes in (see tolglow.surface.push-3)."
  (:require [taoensso.timbre :as timbre]
            [tolglow.composition.sequence :as sequence]
            [tolglow.surface.push :as push]))

(def option-keys
  "The keys of :step-editor: :button toggles the overlay, :mute-button is
  held to mute, :page-buttons [previous next] page through steps and
  :sequence-id fixes the sequence (else the most recently started run)."
  #{:button :mute-button :page-buttons :sequence-id})

(def step-colors
  "Pad colours: a cue step grey, an empty step dim, a muted step red. The
  step playing now pulses."
  {:cue [0.5 0.5 0.5] :empty [0.25 0.25 0.25] :muted [1 0 0]})

(defn target
  "The sequence the overlay edits: :sequence-id when it names a saved
  sequence, else the most recently started running sequence. Returns
  {:id :slots :run} with the slots playback uses, or nil."
  [model sequence-id]
  (let [runs (filter (fn [[_ run]] (and (:spec run) (= (:epoch run) (:epoch model))))
                     (:composition-runs model))
        ;; Only a saved sequence: the owner's step edit needs one, so a run
        ;; whose ID was deleted or replaced by a macro is not offered.
        saved? (fn [id] (= :sequence (get-in model [:compositions id :mode])))
        id (or sequence-id (some-> (last (sort-by (fn [[id run]] [(:started-at-ms run) (pr-str id)])
                                                  (filter (comp saved? key) runs))) key))
        run (get (into {} runs) id)
        definition (or (:definition run) (get-in model [:compositions id]))]
    (when (and (some? id) (saved? id) (= :sequence (:mode definition)))
      {:id id :slots (:slots definition) :run run})))

(defn reading-order
  "Captured pad positions ordered top row first, left to right, given the
  device's position -> viewport [column row] mapping."
  [pads viewport-position]
  (sort-by (fn [xy] (let [[column row] (viewport-position xy)] [row column])) (keys pads)))

(defn page-count [step-count page-size]
  (max 1 (quot (+ step-count (dec page-size)) page-size)))

(defn- playing-id [run]
  (let [state (:state run)]
    (when (and run (get-in run [:playback :started?]) (not (:vacated? state)) (not (:done? state)))
      (some-> (get-in run [:spec :steps (:step-index state)]) :id sequence/step-key))))

(defn- intent [playing step]
  (when step
    {:color (get step-colors (cond (:muted? step) :muted
                                   (= "empty" (some-> (:kind step) name)) :empty
                                   :else :cue))
     :animation (if (= playing (sequence/step-key (:id step))) :pulse :static)}))

(defn page-view
  "{:page :pages :pads {xy {:step-id :intent}}} for the clamped page."
  [{:keys [slots run]} order page]
  (let [size (max 1 (count order))
        pages (page-count (count slots) size)
        page (max 0 (min page (dec pages)))
        playing (playing-id run)]
    {:page page :pages pages
     :pads (into {} (map (fn [xy step] [xy {:step-id (:id step) :intent (intent playing step)}])
                         order (drop (* page size) slots)))}))

(defn held-view
  "The pads keep the steps they showed while Mute is held, so a tap never
  lands on a step that slid under the finger. A step deleted meanwhile goes
  dark and a tap on it does nothing."
  [{:keys [slots run]} pad-steps page pages]
  (let [playing (playing-id run)
        by-key (into {} (map (juxt (comp sequence/step-key :id) identity)) slots)]
    {:page page :pages pages
     :pads (into {} (map (fn [[xy id]] [xy {:step-id id :intent (intent playing (by-key (sequence/step-key id)))}]))
                 pad-steps)}))

(defn- muted?
  "Whether the step is muted now, or nil when the sequence no longer has it."
  [model sequence-id step-id]
  (when-let [step (some #(when (= (sequence/step-key step-id) (sequence/step-key (:id %))) %)
                        (:slots (target model sequence-id)))]
    (boolean (:muted? step))))

(defn- track-down
  "Pads held down now, so opening the overlay knows which releases it owes below."
  [result {:keys [type control-id pressed?]}]
  (if (and (= :pad type) (contains? result :state))
    (update-in result [:state ::steps :down] (if pressed? (fnil conj #{}) disj) control-id)
    result))

(declare step-input*)

(defn- step-input [options underlying state event model envelope]
  (track-down (step-input* options underlying state event model envelope) event))

(defn- step-input* [{:keys [button mute-button page-buttons sequence-id]} underlying state event model envelope]
  (let [{:keys [type control-id pressed?]} event
        steps (::steps state)
        [previous next] page-buttons
        own-button? (and (= :button type) (contains? (set (remove nil? [button mute-button previous next])) control-id))]
    (cond
      (and own-button? (= button control-id))
      {:state (cond-> state
                ;; Pads already down when the overlay opens stay with the layers below.
                (and pressed? (not (:open? steps)))
                (update ::steps assoc :open? true :foreign (set (remove (set (:own steps)) (:down steps))))
                (and pressed? (:open? steps)) (update ::steps assoc :open? false))}

      (and own-button? (= mute-button control-id))
      {:state (assoc-in state [::steps :mute-held?] (boolean pressed?))}

      own-button?
      {:state (cond-> state
                ;; Paging waits for Mute's release: held pads keep their steps.
                (and pressed? (:open? steps) (not (:mute-held? steps)))
                (update-in [::steps :page] #(max 0 (min (+ (or % 0) (if (= previous control-id) -1 1))
                                                        (dec (:pages steps 1))))))}

      ;; A pad held when the overlay opened keeps its release and pressure
      ;; below; one pressed in the overlay keeps its release here, even
      ;; after the overlay closes.
      (and (#{:pad :poly-pressure} type) (contains? (:foreign steps) control-id))
      (let [result (or (underlying state event model envelope) {:state state})
            steps (cond-> steps (and (= :pad type) (not pressed?)) (-> (update :foreign disj control-id)
                                                                         (update :own disj control-id)))]
        (cond-> result (contains? result :state) (assoc-in [:state ::steps] steps)))

      (and (#{:pad :poly-pressure} type) (not (:open? steps)) (contains? (:own steps) control-id))
      {:state (cond-> state (and (= :pad type) (not pressed?)) (update-in [::steps :own] disj control-id))}

      (and (:open? steps) (#{:pad :poly-pressure} type))
      (let [state (cond-> state
                    (= :pad type) (update-in [::steps :own] (if pressed? (fnil conj #{}) disj) control-id))
            step-id (get-in steps [:pads control-id])
            sequence (:sequence-id steps)]
        {:state state
         :commands (if (and (= :pad type) pressed? (:mute-held? steps) (some? step-id) (some? sequence))
                     (let [current (muted? model sequence step-id)]
                       (if (nil? current)
                         []
                         (push/fence model [{:op :composition/step :id sequence :step-op :set-muted
                                             :step-id step-id :muted? (not current)}])))
                     [])})

      :else (let [result (or (underlying state event model envelope) {:state state})]
              ;; Only this overlay writes ::steps; keep it whatever the layers below return.
              (cond-> result (contains? result :state) (assoc-in [:state ::steps] steps))))))

(defn- step-feedback [{:keys [layout leds button page-buttons sequence-id pad-message button-message viewport-position
                             pad-caches]}
                      underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        steps (::steps state)
        open? (:open? steps)
        found (when open? (target model sequence-id))
        {:keys [page pages pads]} (cond
                                    (nil? found) {:page 0 :pages 1 :pads {}}
                                    (and (:mute-held? steps) (= (:id found) (:sequence-id steps)) (seq (:pads steps)))
                                    (held-view found (:pads steps) (:page steps 0) (:pages steps 1))
                                    :else
                                    (page-view found (reading-order (:pads layout) viewport-position) (:page steps 0)))
        sent (:sent steps {})
        [previous next] page-buttons
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               ;; A closed overlay turns off only what it lit.
                               (when (or open? (contains? sent [:pad xy]))
                                 [[:pad xy] (pad-message leds note (get-in pads [xy :intent]))]))
                             (:pads layout))
                       (for [[id on?] [[button open?] [previous (and open? (pos? page))]
                                       [next (and open? (< page (dec pages)))]]
                             :when id]
                         [[:button id] (button-message leds (get-in layout [:buttons id]) on?)])))
        messages (mapv val (filter (fn [[k message]] (not= message (get sent k))) (sort-by (comp pr-str key) desired)))
        pad-notes (set (map :note (vals (:pads layout))))
        pad-led? (fn [[status note]] (and (#{0x80 0x90} (bit-and status 0xf0)) (contains? pad-notes note)))
        closing? (and (not open?) (some #(= :pad (first %)) (keys sent)))
        current (cond-> current
                  ;; The layers below repaint what this overlay covered.
                  closing? (#(reduce (fn [state k] (assoc state k {})) % pad-caches)))
        sent (cond-> sent closing? (#(into {} (remove (comp #{:pad} first key)) %)))]
    (-> base
        ;; While open the overlay owns every pad LED.
        (cond-> open? (update :midi #(into [] (remove pad-led?) %)))
        (assoc :state (assoc current ::steps (assoc steps :page page :pages pages
                                                    :sent (merge sent (cond->> desired closing? (remove (comp #{:pad} first key))
                                                                                closing? (into {})))
                                                    :sequence-id (:id found)
                                                    :pads (into {} (map (fn [[xy {:keys [step-id]}]] [xy step-id])) pads))))
        (update :midi (fnil into []) messages))))

(def initial-state {:open? false :page 0 :pages 1 :mute-held? false :pads {} :sent {} :down #{} :foreign #{} :own #{}})

(defn- reset-steps [state] (assoc state ::steps (assoc initial-state :sent (get-in state [::steps :sent] {}))))

(defn- step-stop [{:keys [leds button-message]} state result disconnected?]
  (let [lit (keep (fn [[k message]]
                    (when-not (or (= 0x80 (first message)) (= (:button-off leds) (peek message)))
                      (case (first k)
                        :pad [0x80 (second message) 0]
                        :button [(first message) (second message) (:button-off leds)])))
                  (sort-by (comp pr-str key) (get-in state [::steps :sent])))]
    (cond-> (update result :state assoc ::steps initial-state)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn with-step-overlay
  "Wrap a Push profile with the step overlay. options: the :step-editor keys
  (option-keys) and :layout, :leds, :pad-message, :button-message and
  :viewport-position from the device namespace."
  [profile options]
  (let [{:keys [input feedback stop reset-model stale-input ack initial-state]} profile]
    (assoc profile
           :initial-state (assoc (or initial-state {}) ::steps tolglow.surface.push-steps/initial-state)
           :input (partial step-input options input)
           :feedback (partial step-feedback options feedback)
           :stop (push/guarded-stop stop (partial step-stop options) #(assoc % ::steps tolglow.surface.push-steps/initial-state))
           :reset-model (fn [state] (reset-steps (if reset-model (reset-model state) state)))
           :stale-input (fn [state event envelope]
                          ;; A mute release lost while stale must not leave Mute held.
                          (let [{:keys [type control-id pressed?]} event
                                state (cond
                                        (and (= :button type) (= (:mute-button options) control-id) (not pressed?))
                                        (assoc-in state [::steps :mute-held?] false)
                                        ;; Keep pad ownership exact through stale input too.
                                        (= :pad type)
                                        (update state ::steps
                                                (fn [steps]
                                                  (if pressed?
                                                    (update steps :down (fnil conj #{}) control-id)
                                                    (-> steps (update :down disj control-id) (update :own disj control-id)
                                                        (update :foreign disj control-id)))))
                                        :else state)]
                            (if stale-input (stale-input state event envelope) state)))
           :ack (fn [state command receipt]
                  (if (= :composition/step (:op command))
                    (do (when (or (not= :accepted (:status receipt)) (false? (:live? receipt)))
                          (timbre/warn "Push step edit did not reach playback" (select-keys command [:id :step-id])
                                       (select-keys receipt [:status :code :message :live-refusal])))
                        {:state state :commands []})
                    (if ack (ack state command receipt) {:state state :commands []}))))))
