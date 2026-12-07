(ns tolglow.surface.push-macro-draft
  "Push 3 macro draft overlay (#546): compose a composition macro from the
  pads without playing anything. Open it with :button; while open, a pad
  adds the cue under it to the draft, a second tap removes it, and tapping
  it again re-adds it at the end, which is how slots are reordered.
  Capture replaces the draft with the running cues and their current
  parameter values, one slot per cue. Save stores the draft as a new macro (:push-macro-N)
  through the owner's :composition-draft command, and Cancel discards it;
  both close the overlay. Closing with :button keeps the draft for later.

  While the overlay is open and the draft has slots, the Room auditions it
  (a :scene-draft staged as preview-draft-id: the slots launched on a
  private copy of the show), restaged on every change and discarded when
  the overlay closes. Live output never changes until a saved macro is
  launched.

  The pads never launch a cue on the live show while the overlay is open. Every
  other control passes through, so the page buttons still browse pages. A
  pad with a cue lights dim, and one whose cue is in the draft lights white
  (every pad of that cue, when a page shows it more than once).

  The display lists the draft's slots, one per encoder column; touching an
  encoder shows that slot's parameter values, and the encoders edit nothing
  while the overlay is open.

  Called a macro draft, never an action: \"action macro\" is the separate
  recorded-actions feature (#1326)."
  (:require [taoensso.timbre :as timbre]
            [afterglow.control.pages :as pages]
            [tolglow.composition :as composition]
            [tolglow.registry :as registry]
            [tolglow.surface.pad-takeover :as takeover]
            [tolglow.surface.push :as push]))

(def option-keys
  "The keys of :macro-editor: :button opens and closes the overlay,
  :save-button and :cancel-button end the draft, and the optional
  :capture-button fills it from the running cues."
  #{:button :save-button :cancel-button :capture-button})

(def shown-slots
  "Slots the display lists, one per encoder column."
  8)

(def draft-colors {:cue [0.2 0.2 0.2] :member [1 1 1]})

(def initial-state {:open? false :slots [] :saving nil :previewed nil :touched nil :encoders-held #{} :shown nil :sent {}
                    :takeover takeover/initial})

(def preview-draft-id
  "The Room draft the overlay auditions in. The Room holds one draft at a
  time, so while Studio stages its own the preview is refused (and logged)."
  "push-macro-draft")

(def ^:private max-preview-slots
  "A Room draft stages at most 32 operations; a longer draft is not previewed."
  32)

(defn- preview-commands
  "Keep the Room audition on the open draft: restage it whenever its slots
  change, discard it when the overlay closes or empties. Returns [draft
  commands]. The audition renders privately; live output never changes."
  [identity draft]
  (let [wanted (when (and (:open? draft) (seq (:slots draft)) (<= (count (:slots draft)) max-preview-slots))
                 (:slots draft))]
    (cond
      (= wanted (:previewed draft)) [draft []]
      wanted [(assoc draft :previewed wanted)
              (push/fence identity [{:op :scene-draft/stage :draft-id preview-draft-id
                                  :operations (mapv (fn [{:keys [cue-id params]}]
                                                      {:op :cue/launch :cue-id cue-id
                                                       :launch {:mode :persistent :params (or params {})}})
                                                    wanted)}])]
      :else [(assoc draft :previewed nil)
             (push/fence identity [{:op :scene-draft/discard :draft-id preview-draft-id}])])))

(defn- with-preview
  "Add the Room preview commands to a result. identity holds the :show-id and
  :epoch to fence them with: the model, or the command being acknowledged."
  [identity result]
  (if (and result (contains? result :state) (get-in result [:state ::draft]))
    (let [[draft commands] (preview-commands identity (get-in result [:state ::draft]))]
      (-> result (assoc-in [:state ::draft] draft) (update :commands (fnil into []) commands)))
    result))

(defn captured
  "The draft Capture makes: the running cues in render order, one slot per
  cue (its first instance), since a draft holds each cue once."
  [model]
  (:slots (reduce (fn [{:keys [seen] :as acc} {:keys [cue-id] :as slot}]
                    (if (seen cue-id) acc (-> acc (update :seen conj cue-id) (update :slots conj slot))))
                  {:seen #{} :slots []}
                  (:slots (composition/running-slots model)))))

(defn pad-cue
  "The cue under a pad ([x y], bottom origin) on the page the device shows."
  [state model [x y]]
  (let [controls (:controls state state)
        [left bottom] (:origin controls [0 0])]
    (pages/cue-id-at model (:page-id controls) [(+ left x) (+ bottom y)])))

(defn- param-label [schema param] (or (:name schema) (if (keyword? param) (name param) (str param))))

(defn display-overlay
  "The display's :pad-overlay for an open draft: up to shown-slots slots (cue
  name, colour, how many parameter values it carries) and, for the slot under
  a touched encoder, its parameter values by name."
  [model {:keys [slots touched previewed]}]
  (let [cue (fn [id] (get-in model [:registry :cues id]))
        label (fn [id] (or (:name (cue id)) (if (keyword? id) (name id) (str id))))
        inspected (when (and (some? touched) (< touched (min shown-slots (count slots)))) (nth slots touched))]
    (cond-> {:layout :macro-draft :title "Macro draft" :count (count slots) :preview? (some? previewed)
             :more (max 0 (- (count slots) shown-slots))
             :slots (vec (map-indexed (fn [i {:keys [cue-id params]}]
                                        {:index i :name (label cue-id) :color (:color (cue cue-id))
                                         :param-count (count params) :touched? (= i touched)})
                                      (take shown-slots slots)))}
      inspected
      (assoc :inspect
             (let [{:keys [cue-id params]} inspected
                   schemas (:params (registry/cue-effect (:registry model) (cue cue-id)))]
               {:index touched :name (label cue-id)
                :params (vec (for [[param value] (sort-by (comp str key) params)]
                               {:name (param-label (get schemas param) param) :value value}))})))))

(defn toggle
  "Add the cue at the end of the draft, or remove every slot for it."
  [slots cue-id]
  (if (some #(= cue-id (:cue-id %)) slots)
    (filterv #(not= cue-id (:cue-id %)) slots)
    (conj (vec slots) {:cue-id cue-id :params {}})))

(defn- close [state] (update state ::draft assoc :open? false :touched nil))

(defn- draft-input [{:keys [button save-button cancel-button capture-button encoders]} underlying state event model envelope]
  (let [{:keys [type control-id pressed?]} event
        draft (::draft state)
        open? (:open? draft)
        own (set (remove nil? [button save-button cancel-button capture-button]))
        own-button? (and (= :button type) (contains? own control-id))
        [route takeover] (takeover/route (:takeover draft) open? event)
        below (fn [draft]
                (let [result (or (underlying state event model envelope) {:state state})]
                  ;; Only this overlay writes ::draft; keep it whatever the layers below return.
                  (cond-> result (contains? result :state) (assoc-in [:state ::draft] draft))))
        column (when (#{:encoder :encoder-touch} type) (first (keep-indexed #(when (= %2 control-id) %1) encoders)))]
    (cond
      (and own-button? (not pressed?)) {:state state :commands []}

      ;; Open, the encoders inspect draft slots and never edit the live show. A
      ;; touch begun before opening releases below; one begun here stays here.
      (and (some? column) (= :encoder-touch type) (not pressed?)
           (not (contains? (:encoders-held draft) control-id)))
      (below draft)

      (and (some? column) (= :encoder-touch type) (not pressed?))
      {:state (update state ::draft #(-> % (update :encoders-held disj control-id)
                                         (cond-> (= column (:touched %)) (assoc :touched nil))))
       :commands []}

      (and open? (some? column) (= :encoder-touch type))
      {:state (update state ::draft #(-> % (update :encoders-held conj control-id) (assoc :touched column)))
       :commands []}

      (and (some? column) (or open? (contains? (:encoders-held draft) control-id)))
      {:state state :commands []}

      (and own-button? (= button control-id))
      {:state (if open?
                (close state)
                ;; Pads already down when the overlay opens stay with the layers below.
                (update state ::draft #(-> % (assoc :open? true) (update :takeover takeover/opened))))
       :commands []}

      ;; Save, Cancel and Capture act only while the draft is open.
      (and own-button? (not open?)) {:state state :commands []}

      (and own-button? (= cancel-button control-id))
      {:state (-> state close (assoc-in [::draft :slots] [])) :commands []}

      (and own-button? (= capture-button control-id))
      {:state (assoc-in state [::draft :slots] (captured model)) :commands []}

      (and own-button? (= save-button control-id))
      ;; One save at a time: a second press before the receipt would save it twice.
      (if (and (seq (:slots draft)) (nil? (:saving draft)))
        {:state (assoc-in state [::draft :saving] (:slots draft))
         :commands (push/fence model [{:op :composition/save-draft :slots (:slots draft)}])}
        {:state state :commands []})

      (= :below route) (below (assoc draft :takeover takeover))

      (= :swallow route) {:state (assoc-in state [::draft :takeover] takeover) :commands []}

      (= :mine route)
      (let [cue-id (when (and (= :pad type) pressed?) (pad-cue state model control-id))]
        {:state (cond-> (assoc-in state [::draft :takeover] takeover)
                  (some? cue-id) (update-in [::draft :slots] toggle cue-id))
         :commands []})

      :else (below draft))))

(defn- draft-feedback [{:keys [layout leds button save-button cancel-button capture-button pad-message button-message
                               pad-caches]}
                       underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        draft (::draft state)
        open? (:open? draft)
        members (set (map :cue-id (:slots draft)))
        sent (:sent draft {})
        intent (fn [xy]
                 (when-let [cue-id (and open? (pad-cue current model xy))]
                   {:color (if (members cue-id) (:member draft-colors) (:cue draft-colors)) :animation :static}))
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               ;; A closed overlay turns off only what it lit.
                               (when (or open? (contains? sent [:pad xy]))
                                 [[:pad xy] (pad-message leds note (intent xy))]))
                             (:pads layout))
                       (for [[id on?] [[button open?] [save-button (and open? (seq members))]
                                       [cancel-button open?] [capture-button open?]]
                             :when id]
                         [[:button id] (button-message leds (get-in layout [:buttons id]) (boolean on?))])))
        messages (mapv val (filter (fn [[k message]] (not= message (get sent k))) (sort-by (comp pr-str key) desired)))
        pad-notes (set (map :note (vals (:pads layout))))
        pad-led? (fn [[status note]] (and (#{0x80 0x90} (bit-and status 0xf0)) (contains? pad-notes note)))
        closing? (and (not open?) (some #(= :pad (first %)) (keys sent)))
        current (cond-> current
                  ;; The layers below repaint what this overlay covered.
                  closing? (#(reduce (fn [state k] (if (vector? k) (assoc-in state k {}) (assoc state k {}))) % pad-caches)))
        kept (if closing? (into {} (remove (comp #{:pad} first key)) (merge sent desired)) (merge sent desired))
        ;; The display shows the draft over whatever view the device last drew.
        view (or (:display base) (get-in current [:controls :last-display]) (:last-display current))
        shown (:shown draft)
        decorated (when (and open? view) (assoc view :pad-overlay (display-overlay model draft)))
        display (cond decorated (when (or (:display base) (not= decorated shown)) decorated)
                      shown view)]
    (cond-> (-> base
                ;; While open the overlay owns every pad LED.
                (cond-> open? (update :midi #(into [] (remove pad-led?) %)))
                (assoc :state (assoc current ::draft (assoc draft :sent kept :shown decorated)))
                (update :midi (fnil into []) messages))
      display (assoc :display display))))

(defn- draft-stop [{:keys [leds]} state result disconnected?]
  (let [previewed? (some? (get-in state [::draft :previewed]))
        lit (keep (fn [[k message]]
                    (when-not (or (= 0x80 (first message)) (= (:button-off leds) (peek message)))
                      (case (first k)
                        :pad [0x80 (second message) 0]
                        :button [(first message) (second message) (:button-off leds)])))
                  (sort-by (comp pr-str key) (get-in state [::draft :sent])))]
    (cond-> (update result :state assoc ::draft initial-state)
      (not disconnected?) (update :midi (fnil into []) lit)
      ;; The Room drops the audition whichever way the session ends.
      previewed? (update :commands (fnil into []) [{:op :scene-draft/discard :draft-id preview-draft-id}]))))

(defn with-macro-draft
  "Wrap a Push profile with the macro draft overlay. options: the
  :macro-editor keys (option-keys) and :layout, :leds, :pad-message,
  :button-message and :encoders (encoder IDs in column order, for
  inspecting slots) from the device namespace, and :pad-caches, the state
  keys (or key paths) of the LED caches below to clear on closing so those
  layers repaint the pads."
  [profile options]
  (let [{:keys [input feedback stop reset-model stale-input ack initial-state]} profile]
    (assoc profile
           :initial-state (assoc (or initial-state {}) ::draft tolglow.surface.push-macro-draft/initial-state)
           :input (fn [state event model envelope]
                    (with-preview model (draft-input options input state event model envelope)))
           :feedback (partial draft-feedback options feedback)
           :stop (push/guarded-stop stop (partial draft-stop options)
                                    #(assoc % ::draft tolglow.surface.push-macro-draft/initial-state))
           ;; A new show keeps the draft closed and empty: its cues may not exist
           ;; there. Held pads keep their owner.
           :reset-model (fn [state]
                          (assoc (if reset-model (reset-model state) state)
                                 ::draft (merge tolglow.surface.push-macro-draft/initial-state
                                                (select-keys (::draft state) [:sent :takeover :shown :encoders-held]))))
           :stale-input (fn [state event envelope]
                          (let [state (if (= :pad (:type event)) (update-in state [::draft :takeover] takeover/stale event) state)]
                            (if stale-input (stale-input state event envelope) state)))
           :ack (fn [state command receipt]
                  (cond
                    (and (#{:scene-draft/stage :scene-draft/discard} (:op command))
                         (= preview-draft-id (:draft-id command)))
                    (do (when (= :scene-draft/stage (:op command))
                          (when-not (= :accepted (:status receipt))
                            (timbre/info "Push macro draft preview not staged" (select-keys receipt [:code :message]))))
                        {:state state :commands []})

                    (= :composition/save-draft (:op command))
                    ;; Closing on a save also ends the Room preview.
                    (with-preview
                     command
                     (let [sent (get-in state [::draft :saving])
                          state (assoc-in state [::draft :saving] nil)]
                      (if (#{:accepted :pending} (:status receipt))
                        ;; A pending receipt timed out waiting; the owner still saves it, so
                        ;; it closes like an accepted one rather than invite a second save.
                        (do (when (or (= :pending (:status receipt)) (seq (:skipped receipt)))
                              (timbre/info "Push macro draft save" (select-keys receipt [:status :id :skipped])))
                            {:state (cond-> (close state)
                                      ;; Slots tapped after Save stay for another draft.
                                      (= sent (get-in state [::draft :slots])) (assoc-in [::draft :slots] []))
                             :commands []})
                        ;; A refused save keeps the draft open to fix or cancel.
                        (do (timbre/warn "Push macro draft was not saved" (select-keys receipt [:status :code :message]))
                            {:state state :commands []}))))

                    :else (if ack (ack state command receipt) {:state state :commands []}))))))
