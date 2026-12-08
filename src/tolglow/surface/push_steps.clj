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
  (:require [afterglow.control.parameter-edit :as parameter-edit]
            [taoensso.timbre :as timbre]
            [tolglow.composition.sequence :as sequence]
            [tolglow.composition.sequence-edit :as sequence-edit]
            [tolglow.registry :as registry]
            [tolglow.surface.pad-takeover :as takeover]
            [tolglow.surface.push :as push]))

(def option-keys
  "The keys of :step-editor: :button toggles the overlay, :mute-button is
  held to mute, :page-buttons [previous next] page through steps and
  :sequence-id fixes the sequence (else the most recently started run). The
  optional :copy-button is held to copy steps: tap a source step, then tap
  each step to paste a copy after it; releasing without a paste duplicates
  the source in place. The optional :delete-button is held to delete each
  tapped step. The optional :duration-encoder, an unbound encoder, lengthens
  or shortens the picked step one note value per detent (duration-ladder),
  in sequences that count beats."
  #{:button :mute-button :page-buttons :sequence-id :copy-button :delete-button :duration-encoder})

(def duration-ladder
  "Step durations in beats the duration encoder moves through: a sixteenth
  note up to sixteen bars of 4/4."
  [1/4 1/2 3/4 1 3/2 2 3 4 6 8 12 16 24 32 48 64])

(defn next-duration
  "The ladder value delta rungs above beats (below for a negative delta),
  stopping at either end; nil when already there. A duration between two
  rungs counts the nearer rung on that side as the first."
  [beats delta]
  (let [rung (fn [beats] (if (pos? delta)
                           (first (filter #(> % beats) duration-ladder))
                           (last (filter #(< % beats) duration-ladder))))
        moved (last (take-while some? (take (inc (Math/abs (long delta))) (iterate #(some-> % rung) beats))))]
    (when (not= moved beats) moved)))

(def step-colors
  "Pad colours: a cue step grey, an empty step dim, a muted step red. The
  step playing now pulses."
  {:cue [0.5 0.5 0.5] :empty [0.25 0.25 0.25] :muted [1 0 0] :source [1 1 1]})

(defn target
  "The sequence the overlay edits: :sequence-id when it names a saved
  sequence, else the most recently started running sequence. Returns
  {:id :slots :run :definition} with the definition and slots playback
  uses, or nil."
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
      {:id id :slots (:slots definition) :run run :definition definition})))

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
    {:color (get step-colors (cond (:copy-source? step) :source
                                   (:muted? step) :muted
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

(defn- step-beats
  "The step's duration in beats in the definition the overlay shows (the
  run's while it plays), or nil when the sequence counts milliseconds or no
  longer has the step."
  [model sequence step-id]
  (when-let [definition (:definition (target model sequence))]
    (try (let [{:keys [unit value]} (sequence-edit/step-duration definition step-id)]
           (when (= :beats unit) value))
         (catch clojure.lang.ExceptionInfo _ nil))))

(defn- copy-command [model sequence step-id after-id]
  (push/fence model [(cond-> {:op :composition/step :id sequence :step-op :copy :step-id step-id}
                       after-id (assoc :after-id after-id))]))

(defn- duration-text [{:keys [duration duration-ms duration-beats]}]
  ;; A step without a duration plays one beat, as sequence normalization gives it.
  (let [[unit value] (cond (map? duration) (first duration) duration-ms [:ms duration-ms] duration-beats [:beats duration-beats]
                           :else [:beats 1])
        number (if (and (number? value) (== value (Math/rint (double value)))) (long value) value)]
    (when unit
      (str number " " (case unit :ms "ms" :beats (if (= 1 number) "beat" "beats")
                        :bars (if (= 1 number) "bar" "bars") :phrases (if (= 1 number) "phrase" "phrases") (name unit))))))

(defn- find-step [slots step-id]
  (some #(when (= (sequence/step-key step-id) (sequence/step-key (:id %))) %) slots))

(defn step-params
  "The picked cue step's parameters in display and encoder-column order:
  each parameter its cue's effect declares, in the effect's :param-order
  (the rest after it by name), as {:param :name :schema :value :set?
  :locked?}. :value is the step's launch value (:locked?: encoders leave
  it), else its own (:set?), else the cue's, else the default. Empty for an
  empty step."
  [model step]
  (let [cue (get-in model [:registry :cues (:cue-id step)])
        effect (when cue (registry/cue-effect (:registry model) cue))
        schemas (:params effect)
        ordered (filter #(contains? schemas %) (:param-order effect))
        order (concat ordered (sort-by str (remove (set ordered) (keys schemas))))
        label #(if (keyword? %) (name %) (str %))]
    (into
     (vec (for [param order :let [schema (get schemas param)]]
           {:param param :name (or (:name schema) (label param)) :schema schema
            ;; Launch params override the step's, as validation and launch merge them.
            :value (get (merge {param (:default schema)} (:params cue) (:saved-params cue) (:params step)
                               (get-in step [:launch :params])) param)
            :set? (contains? (:params step) param)
            :locked? (contains? (get-in step [:launch :params]) param)}))
     ;; Values the effect no longer declares stay visible, read-only.
     (for [[param value] (sort-by (comp str key) (:params step)) :when (not (contains? schemas param))]
       {:param param :name (label param) :schema nil :value value :set? true :locked? true}))))

(defn- numeric? [schema] (#{:number :integer} (:type schema)))

(defn display-overlay
  "The display's :pad-overlay while the overlay is open: the sequence, its
  page, and the step a plain tap picked (cue, duration, mute, whether it is
  playing and its parameter values by name; a value an encoder is editing
  shows as :editing?)."
  [model {:keys [id slots run]} {:keys [selected page pages copy? delete? duration? draft]}]
  (let [cue (fn [cue-id] (get-in model [:registry :cues cue-id]))
        index (when selected (first (keep-indexed #(when (= (sequence/step-key selected) (sequence/step-key (:id %2))) %1) slots)))
        step (when index (nth slots index))
        label #(if (keyword? %) (name %) (str %))]
    (cond-> {:layout :step-editor :title (or (get-in model [:compositions id :name]) (label id))
             :page (inc (or page 0)) :pages (or pages 1) :count (count slots) :copy? (boolean copy?)
             :delete? (boolean delete?) :duration? (boolean duration?)}
      step (assoc :selected
                  {:index index
                   :name (if (= "empty" (some-> (:kind step) name)) "Empty step"
                             (or (:name (cue (:cue-id step))) (some-> (:cue-id step) label) "Step"))
                   :duration (duration-text step) :muted? (boolean (:muted? step))
                   :playing? (boolean (when-let [playing (playing-id run)] (= playing (sequence/step-key (:id step)))))
                   :params (vec (for [{:keys [param name value set?]} (step-params model step)
                                      :let [editing? (and draft (= param (:param draft)))]]
                                  (cond-> {:name name :value (if editing? (:value draft) value) :set? set?}
                                    editing? (assoc :editing? true))))}))))

(defn- draft-command
  "The :set-param command for a pending encoder value, or []."
  [model {:keys [sequence step-id param value] :as draft}]
  (if draft
    (push/fence model [{:op :composition/step :id sequence :step-op :set-param :step-id step-id :param param :value value}])
    []))

(defn- sent-key
  "[sequence step-id param value] of a committed draft."
  [{:keys [sequence step-id param value]}]
  [sequence step-id param value])

(defn- param-encoder-input
  "Parameter encoders while the overlay is open edit the picked cue step's
  parameters, column by column; nothing reaches the live show. The value
  shows at once and commits when the encoder is let go (at once on an
  encoder without touch). A touch begun before opening releases below."
  [{:keys [param-encoders]} below state event model]
  (let [{:keys [type control-id pressed? delta]} event
        steps (::steps state)
        column (first (keep-indexed #(when (= %2 control-id) %1) param-encoders))
        held? (contains? (:encoders-held steps) control-id)
        picked (when (and (:selected steps) (= (:sequence-id steps) (:selected-sequence steps)))
                 (find-step (:slots (target model (:sequence-id steps))) (:selected steps)))
        {:keys [param schema value locked?]} (get (step-params model picked) column)
        draft (:param-draft steps)
        ;; The owner applies a commit asynchronously: step on from the last
        ;; committed value until the model shows it.
        sent (:param-sent steps)
        value (if (and sent (= [(:sequence-id steps) (:selected steps) param] (pop sent))) (peek sent) value)]
    (cond
      (and (= :encoder-touch type) (not pressed?) (not held?)) (below steps)

      (and (= :encoder-touch type) (not pressed?))
      {:state (update state ::steps #(-> % (update :encoders-held disj control-id)
                                         (cond-> (= column (:column draft)) (assoc :param-draft nil :param-sent (sent-key draft)))))
       :commands (if (= column (:column draft)) (draft-command model draft) [])}

      (and (:open? steps) (= :encoder-touch type))
      {:state (update-in state [::steps :encoders-held] (fnil conj #{}) control-id) :commands []}

      (and (:open? steps) (= :encoder type) picked (numeric? schema) (not locked?) (number? delta) (not (zero? delta)))
      (let [same? (and draft (= column (:column draft)) (= (:selected steps) (:step-id draft)))
            current (if same? (:value draft) value)
            edited (try (parameter-edit/edit schema current delta {:mode :relative}) (catch clojure.lang.ExceptionInfo _ nil))
            next-draft (when (some? edited)
                         {:column column :sequence (:sequence-id steps) :step-id (:selected steps) :param param :value edited})
            ;; Another column's or step's pending value commits first.
            flushed (if (and draft (not same?)) (draft-command model draft) [])]
        (cond
          (nil? next-draft) {:state state :commands []}
          held? {:state (update state ::steps assoc :param-draft next-draft
                                :param-sent (if (seq flushed) (sent-key draft) sent))
                 :commands flushed}
          :else {:state (update state ::steps assoc :param-draft nil :param-sent (sent-key next-draft))
                 :commands (into flushed (draft-command model next-draft))}))

      (or (:open? steps) held?) {:state state :commands []}

      :else (below steps))))

(defn- step-input [{:keys [button mute-button page-buttons copy-button delete-button duration-encoder param-encoders
                           close-buttons close-passes?]
                    :as options}
                   underlying state event model envelope]
  (let [{:keys [type control-id pressed? delta]} event
        steps (::steps state)
        [previous next] page-buttons
        ;; Closed, the overlay keeps only its toggle; Mute, Delete, Copy and
        ;; paging go to the layers below (which may share them, #1447), except
        ;; the release of one held while open.
        modifier? (and (= :button type) (contains? (set (remove nil? [mute-button copy-button delete-button])) control-id))
        ;; A modifier pressed while closed is still held for the overlay, but its
        ;; press and release go below.
        below-held? (contains? (:below-held steps) control-id)
        own-button? (and (= :button type)
                         (or (= button control-id)
                             (and modifier? (if pressed? (:open? steps) (not below-held?)))
                             (and (:open? steps) (contains? (set (remove nil? [previous next])) control-id))))
        ;; Open, a close button (the cue grid's Session) closes the overlay.
        close? (and (= :button type) pressed? (:open? steps) (contains? close-buttons control-id)
                    (not (some #{control-id} [mute-button copy-button delete-button previous next])))
        duration? (and (some? duration-encoder) (= duration-encoder control-id) (#{:encoder :encoder-touch} type))
        param-encoder? (and (#{:encoder :encoder-touch} type) (some #{control-id} param-encoders))
        [route takeover] (takeover/route (:takeover steps) (:open? steps) event)
        below (fn [steps]
                (let [result (or (underlying state event model envelope) {:state state})]
                  ;; Only this overlay writes ::steps; keep it whatever the layers below return.
                  (cond-> result (contains? result :state) (assoc-in [:state ::steps] steps))))]
    (cond
      (and modifier? (not own-button?))
      (let [flag (condp = control-id mute-button :mute-held? delete-button :delete-held? copy-button :copy-held?)
            steps (cond-> (-> steps (assoc flag (boolean pressed?))
                              (update :below-held (fnil (if pressed? conj disj) #{}) control-id))
                    ;; Copy's source and paste live only while it is held.
                    (= flag :copy-held?) (assoc :copy-source nil :copy-sequence nil :pasted? false))]
        (below steps))

      close?
      (let [closed (update state ::steps assoc :open? false :selected nil :selected-sequence nil :param-draft nil :param-sent nil)
            commands (draft-command model (:param-draft steps))
            result (if (and close-passes? (close-passes? state))
                     (let [result (or (underlying closed event model envelope) {:state closed})]
                       (cond-> result (contains? result :state) (assoc-in [:state ::steps] (::steps closed))))
                     {:state closed :commands []})]
        (update result :commands #(into (vec commands) %)))

      (and own-button? (= button control-id))
      {:state (cond-> state
                ;; Pads already down when the overlay opens stay with the layers below.
                (and pressed? (not (:open? steps))) (update ::steps #(-> % (assoc :open? true) (update :takeover takeover/opened)))
                (and pressed? (:open? steps)) (update ::steps assoc :open? false :selected nil :selected-sequence nil
                                                      :param-draft nil :param-sent nil))
       ;; Closing commits a value an encoder still holds.
       :commands (if (and pressed? (:open? steps)) (draft-command model (:param-draft steps)) [])}

      (and own-button? (= mute-button control-id))
      {:state (assoc-in state [::steps :mute-held?] (boolean pressed?))}

      (and own-button? (= delete-button control-id))
      {:state (assoc-in state [::steps :delete-held?] (boolean pressed?))}

      ;; Open, the duration encoder edits only the picked step; it never reaches the show.
      param-encoder? (param-encoder-input options below state event model)

      (and duration? (:open? steps))
      {:state state
       :commands (let [sequence (:sequence-id steps)
                       step-id (:selected steps)
                       beats (when (and (= :encoder type) (number? delta) (not (zero? delta)) step-id
                                        (= sequence (:selected-sequence steps)))
                               (step-beats model sequence step-id))
                       duration (when beats (next-duration beats delta))]
                   (if duration
                     (push/fence model [{:op :composition/step :id sequence :step-op :set-duration
                                         :step-id step-id :duration {:beats duration}}])
                     []))}

      (and own-button? (= copy-button control-id))
      (let [{:keys [copy-source copy-sequence pasted?]} steps]
        {:state (update state ::steps assoc :copy-held? (boolean pressed?) :copy-source nil :copy-sequence nil :pasted? false)
         ;; A release with a source but no paste duplicates the source in place,
         ;; in the sequence it was picked from, while that still has it.
         :commands (if (and (not pressed?) (:open? steps) copy-source (not pasted?)
                            (= copy-sequence (:sequence-id steps)) (some? (muted? model copy-sequence copy-source)))
                     (copy-command model copy-sequence copy-source nil)
                     [])})

      own-button?
      {:state (cond-> state
                ;; Paging waits for Mute's, Delete's or Copy's release: held pads keep their steps.
                (and pressed? (:open? steps) (not (:mute-held? steps)) (not (:delete-held? steps)) (not (:copy-held? steps)))
                (update-in [::steps :page] #(max 0 (min (+ (or % 0) (if (= previous control-id) -1 1))
                                                        (dec (:pages steps 1))))))}

      (= :below route) (below (assoc steps :takeover takeover))

      (= :swallow route) {:state (assoc-in state [::steps :takeover] takeover)}

      (= :mine route)
      (let [step-id (get-in steps [:pads control-id])
            sequence (:sequence-id steps)]
        (cond
          (not (and (= :pad type) pressed? (some? step-id) (some? sequence)))
          {:state (assoc-in state [::steps :takeover] takeover) :commands []}

          (:mute-held? steps)
          {:state (assoc-in state [::steps :takeover] takeover)
           :commands (let [current (muted? model sequence step-id)]
                       (if (nil? current)
                         []
                         (push/fence model [{:op :composition/step :id sequence :step-op :set-muted
                                             :step-id step-id :muted? (not current)}])))}

          ;; A sequence keeps its last step, so that tap sends nothing.
          (:delete-held? steps)
          (let [deletable? (and (some? (muted? model sequence step-id)) (< 1 (count (:slots (target model sequence)))))]
            {:state (cond-> (assoc-in state [::steps :takeover] takeover)
                      ;; A deleted step no longer shows on the display.
                      (and deletable? (= sequence (:selected-sequence steps))
                           (= (sequence/step-key step-id) (some-> (:selected steps) sequence/step-key)))
                      (update ::steps assoc :selected nil :selected-sequence nil)
                      ;; A value pending on the deleted step goes with it.
                      (and deletable? (= (some-> (get-in steps [:param-draft :step-id]) sequence/step-key) (sequence/step-key step-id)))
                      (update ::steps assoc :param-draft nil))
             :commands (if deletable?
                         (push/fence model [{:op :composition/step :id sequence :step-op :delete :step-id step-id}])
                         [])})

          ;; Copy held: the first tap picks the source, each later tap pastes after its step.
          (and (:copy-held? steps) (nil? (:copy-source steps)))
          {:state (update state ::steps assoc :takeover takeover :copy-source step-id :copy-sequence sequence) :commands []}

          (:copy-held? steps)
          ;; Only into the sequence the source came from, while it still has the source.
          (if (and (= sequence (:copy-sequence steps)) (some? (muted? model sequence (:copy-source steps))))
            {:state (update state ::steps assoc :takeover takeover :pasted? true)
             :commands (copy-command model sequence (:copy-source steps) step-id)}
            {:state (update state ::steps assoc :takeover takeover :copy-source nil :copy-sequence nil)
             :commands []})

          ;; A plain tap picks the step the display inspects; a second tap clears it.
          :else (let [same? (and (= sequence (:selected-sequence steps))
                                 (= (sequence/step-key step-id) (some-> (:selected steps) sequence/step-key)))]
                  ;; A value an encoder still holds commits before the pick moves.
                  {:state (update state ::steps assoc :takeover takeover :param-draft nil :param-sent nil
                                  :selected (when-not same? step-id) :selected-sequence (when-not same? sequence))
                   :commands (draft-command model (:param-draft steps))})))

      :else (below steps))))

(defn- step-feedback [{:keys [layout leds button page-buttons copy-button delete-button duration-encoder sequence-id
                             pad-message button-message
                             viewport-position pad-caches shared-buttons]}
                      underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        steps (::steps state)
        open? (:open? steps)
        source (some-> (:copy-source steps) sequence/step-key)
        ;; The copy source lights white until Copy is released.
        found (some-> (when open? (target model sequence-id))
                      (update :slots (partial mapv #(cond-> % (= source (sequence/step-key (:id %))) (assoc :copy-source? true)))))
        {:keys [page pages pads]} (cond
                                    (nil? found) {:page 0 :pages 1 :pads {}}
                                    ;; Held Mute, Delete or Copy: pads keep their steps, so a tap lands where the finger aims.
                                    (and (or (:mute-held? steps) (:delete-held? steps) (:copy-held? steps))
                                         (= (:id found) (:sequence-id steps))
                                         (seq (:pads steps)))
                                    (held-view found (:pads steps) (:page steps 0) (:pages steps 1))
                                    :else
                                    (page-view found (reading-order (:pads layout) viewport-position) (:page steps 0)))
        ;; Closed, buttons a layer below shares are its to light.
        sent (cond->> (:sent steps {})
               (and (not open?) (seq shared-buttons))
               (into {} (remove (fn [[[kind id]]] (and (= :button kind) (contains? shared-buttons id))))))
        [previous next] page-buttons
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               ;; A closed overlay turns off only what it lit.
                               (when (or open? (contains? sent [:pad xy]))
                                 [[:pad xy] (pad-message leds note (get-in pads [xy :intent]))]))
                             (:pads layout))
                       (for [[id on?] [[button open?] [copy-button open?] [delete-button open?] [previous (and open? (pos? page))]
                                       [next (and open? (< page (dec pages)))]]
                             :when (and id (or open? (not (contains? shared-buttons id))))]
                         [[:button id] (button-message leds (get-in layout [:buttons id]) on?)])))
        messages (mapv val (filter (fn [[k message]] (not= message (get sent k))) (sort-by (comp pr-str key) desired)))
        pad-notes (set (map :note (vals (:pads layout))))
        pad-led? (fn [[status note]] (and (#{0x80 0x90} (bit-and status 0xf0)) (contains? pad-notes note)))
        shared-addresses (into #{} (keep #(when-let [{:keys [channel controller]} (get-in layout [:buttons %])]
                                             [(bit-or 0xb0 channel) controller]))
                               shared-buttons)
        shared-led? (fn [[status controller]] (contains? shared-addresses [status controller]))
        closing? (and (not open?) (some #(= :pad (first %)) (keys sent)))
        current (cond-> current
                  ;; The layers below repaint what this overlay covered.
                  closing? (#(reduce (fn [state k] (assoc state k {})) % pad-caches)))
        sent (cond-> sent closing? (#(into {} (remove (comp #{:pad} first key)) %)))
        ;; The display shows the sequence and the picked step over the device's last view.
        view (or (:display base) (get-in current [:controls :last-display]) (:last-display current))
        shown (:shown steps)
        picked (when (and found (= (:id found) (:selected-sequence steps))) (:selected steps))
        ;; Once the model shows the last committed value, encoders read the model again.
        param-sent (:param-sent steps)
        caught-up? (when-let [[sequence step-id param value] param-sent]
                     (= value (some #(when (= param (:param %)) (:value %))
                                    (step-params model (find-step (:slots (target model sequence)) step-id)))))
        steps (cond-> steps caught-up? (assoc :param-sent nil))
        decorated (when (and open? found view)
                    (assoc view :pad-overlay (display-overlay model found {:selected picked
                                                                                       :page page :pages pages
                                                                                       :draft (:param-draft steps)
                                                                                       :copy? (some? copy-button)
                                                                                       :delete? (some? delete-button)
                                                                                       ;; Only where a turn would act.
                                                                                       :duration? (and (some? duration-encoder) (some? picked)
                                                                                                       (some? (step-beats model (:id found) picked)))})))
        display (cond decorated (when (or (:display base) (not= decorated shown)) decorated)
                      shown view)]
    (cond-> (-> base
        ;; While open the overlay owns every pad LED and the buttons it shares.
        (cond-> open? (update :midi #(into [] (remove (some-fn pad-led? shared-led?)) %)))
        (assoc :state (assoc current ::steps (assoc steps :page page :pages pages
                                                    :sent (merge sent (cond->> desired closing? (remove (comp #{:pad} first key))
                                                                                closing? (into {})))
                                                    :sequence-id (:id found) :shown decorated
                                                    :pads (into {} (map (fn [[xy {:keys [step-id]}]] [xy step-id])) pads))))
        (update :midi (fnil into []) messages))
      display (assoc :display display))))

(def initial-state {:open? false :page 0 :pages 1 :mute-held? false :delete-held? false :copy-held? false :below-held #{}
                    :param-draft nil :param-sent nil :encoders-held #{}
                    :copy-source nil :copy-sequence nil
                    :pasted? false :selected nil :selected-sequence nil :shown nil
                    :pads {} :sent {} :takeover takeover/initial})

(defn- reset-steps
  "A new show closes the overlay. Its LED cache and held pads' owners stay."
  [state]
  (assoc state ::steps (merge initial-state (select-keys (::steps state) [:sent :takeover :shown :encoders-held :below-held]))))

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
  :viewport-position from the device namespace, and optionally
  :close-buttons, buttons below whose press closes the open overlay, passed
  on to the layers below when (:close-passes? state), and :shared-buttons,
  its buttons a layer below also uses, which it leaves unlit when closed."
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
                                state (cond-> state
                                        (and (= :button type) (not pressed?))
                                        (update-in [::steps :below-held] (fnil disj #{}) control-id))
                                state (cond
                                        (and (= :button type) (= (:mute-button options) control-id) (not pressed?))
                                        (assoc-in state [::steps :mute-held?] false)
                                        (and (= :button type) (= (:delete-button options) control-id) (not pressed?))
                                        (assoc-in state [::steps :delete-held?] false)
                                        ;; A lost Copy release drops the source without pasting.
                                        (and (= :button type) (= (:copy-button options) control-id) (not pressed?))
                                        (update state ::steps assoc :copy-held? false :copy-source nil :copy-sequence nil :pasted? false)
                                        ;; A lost encoder release drops its uncommitted value.
                                        (and (= :encoder-touch type) (not pressed?)
                                             (contains? (get-in state [::steps :encoders-held]) control-id))
                                        (update state ::steps
                                                (fn [steps]
                                                  (cond-> (update steps :encoders-held disj control-id)
                                                    (= (get-in steps [:param-draft :column])
                                                       (first (keep-indexed #(when (= %2 control-id) %1) (:param-encoders options))))
                                                    (assoc :param-draft nil))))
                                        ;; Keep pad ownership exact through stale input too.
                                        (= :pad type)
                                        (update-in state [::steps :takeover] takeover/stale event)
                                        :else state)]
                            (if stale-input (stale-input state event envelope) state)))
           :ack (fn [state command receipt]
                  (if (= :composition/step (:op command))
                    (do (when (or (not= :accepted (:status receipt)) (false? (:live? receipt)))
                          (timbre/warn "Push step edit did not reach playback" (select-keys command [:id :step-id])
                                       (select-keys receipt [:status :code :message :live-refusal])))
                        {:state state :commands []})
                    (if ack (ack state command receipt) {:state state :commands []}))))))
