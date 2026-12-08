(ns tolglow.studio.audio-lfo
  "Audio-shaped LFOs (#676). Reads the shared :audio-lfos projection and sends
  the same :audio-lfo/* owner commands as the REPL. The source chart draws the
  last window the capture worker measured; the LFO chart draws the morph from
  the previous shape to the target, as the owner samples it at this frame's
  transport beat. A linked knob can drive an LFO's band and morph time: the
  card links one with the same :knob/* commands and turns it like the Knobs
  panel. See docs/audio-shaped-lfo.md."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [tolglow.studio.audio-lfo-drafts :as drafts]
            [tolglow.studio.events :as events]
            [tolglow.studio.ui.status :as ui-status]
            [tolglow.studio.knobs :as knobs]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.numeric-display :as display]
            [tolglow.studio.parameter-widgets :as widgets]
            [tolglow.transit :as wire]
            [tolglow.visualization.musical-grid :as musical-grid]
            [tolglow.studio.ui.row :as row]))

(def ^:private ui-path [:ui :audio-lfo])

(def bands [["sub" "Sub · 20–60 Hz"] ["bass" "Bass · 60–250 Hz"] ["low-mid" "Low mid · 250–800 Hz"]
            ["mid" "Mid · 0.8–2.5 kHz"] ["high" "High · 2.5–8 kHz"] ["full" "Full range"]])

(def extract-modes [["envelope" "Envelope across the window"] ["cycle" "One pitch cycle"]])

(def windows [["beats-1" "1 beat" {:beats 1}] ["bars-1" "1 bar" {:bars 1}] ["bars-2" "2 bars" {:bars 2}]
              ["phrases-1" "1 phrase" {:phrases 1}]])

(def morphs [["beats-1" "1 beat" {:beats 1}] ["bars-1/2" "½ bar" {:bars 0.5}] ["bars-1" "1 bar" {:bars 1}]
             ["bars-2" "2 bars" {:bars 2}] ["bars-4" "4 bars" {:bars 4}]])

(def silence-policies [["hold" "Hold the last shape"] ["release" "Release to rest"]])

(def statuses {"ok" "Shaping" "silent" "Silent" "low-confidence" "Low confidence" "waiting" "Waiting for a whole window"})

(def ^:private status-tones {"ok" :success "silent" :warning "low-confidence" :warning})

(defn- finite? [x] (and (number? x) (js/isFinite x)))

(defn- preset-amount? [amount preset]
  (if (wire/fraction? amount)
    ;; The small whole and half-unit presets can be checked by multiplication.
    ;; Keep large fractions in their original form rather than rounding a ratio.
    (let [n (js/Number (:numerator amount))
          d (js/Number (:denominator amount))]
      (and (js/Number.isSafeInteger n) (js/Number.isSafeInteger d) (= n (* preset d))))
    (= amount preset)))

(defn duration-key
  "The select key for a preset duration. A custom duration has no preset key."
  [choices duration]
  (when-let [[unit amount] (first duration)]
    (some (fn [[key _ period]]
            (when-let [preset (get period (keyword unit))]
              (when (preset-amount? amount preset) key)))
          choices)))

(defn window-label
  "A musical duration such as {:bars 1} as \"1 bar\" or {:beats 2} as \"2 beats\"."
  ([duration] (window-label duration display/number-label))
  ([duration format-number]
   (if-let [[unit amount] (first duration)]
     (let [unit (events/wire-id unit)
           text (if (wire/fraction? amount) (pr-str amount) (format-number amount))]
       (str text " " (if (= text "1") (subs unit 0 (dec (count unit))) unit)))
     "—")))

(def ^:private current-duration "current")

(defn duration-choices [choices duration]
  (if (duration-key choices duration)
    choices
    (into [[current-duration (window-label duration str)]] choices)))

(defn- choice-value [choices key] (some (fn [[k _ value]] (when (= k key) value)) choices))

(defn form-of
  "Editable form values from a projected LFO configuration."
  [config]
  {:band (events/wire-id (:band config "bass")) :extract (events/wire-id (:extract config "envelope"))
   :window (or (duration-key windows (:window config)) current-duration)
   :morph (or (duration-key morphs (:morph config)) current-duration)
   :smoothing (str (:smoothing config 0)) :on-silence (events/wire-id (:on-silence config "hold"))})

(defn configure-payload
  "Build a partial owner command from the operator's edited fields. A
  projected custom period is display-only and keeps its exact value upstream."
  [lfo-id edits]
  (let [smoothing (when (contains? edits :smoothing) (js/parseFloat (:smoothing edits)))
        window (choice-value windows (:window edits))
        morph (choice-value morphs (:morph edits))]
    (if (and (some? smoothing) (not (and (finite? smoothing) (<= 0 smoothing 0.95))))
      {:error "Smoothing keeps 0 to 0.95 of the previous shape."}
      {:fields {:lfo-id (keyword (events/wire-id lfo-id))
                :config (cond-> (update-vals (select-keys edits [:band :extract :on-silence]) keyword)
                          window (assoc :window window)
                          morph (assoc :morph morph)
                          (some? smoothing) (assoc :smoothing smoothing))}})))

;; Linked knobs (#676) ------------------------------------------------------------

(def knob-fields [["band" "Band"] ["morph" "Morph time"]])

(def morph-beats
  "Morph endpoints for a knob link, in beats. The link steps through preferred
  musical ratios between them."
  [["0.25" "¼ beat" 0.25] ["0.5" "½ beat" 0.5] ["1" "1 beat" 1] ["2" "2 beats" 2] ["4" "4 beats" 4] ["8" "8 beats" 8]])

(defn knob-form-defaults [field]
  (if (= "morph" field) {:field "morph" :from "1" :to "8"} {:field "band" :from "sub" :to "high"}))

(defn- knob-label [field] (some (fn [[k text]] (when (= k field) text)) knob-fields))

(defn knob-link-payload
  "The shared link or create command, using the typed ID selected in the form."
  [lfo form choices]
  (let [{:keys [field from to knob]} (merge (knob-form-defaults (:field form "band")) form)
        knob-id (some #(when (= knob (:value %)) (:id %)) choices)
        lfo-key (events/wire-id (:id lfo))
        range (case field
                "morph" [(choice-value morph-beats from) (choice-value morph-beats to)]
                "band" (mapv #(when (some (fn [[value]] (= value %)) bands) (keyword %)) [from to])
                nil)
        link (cond-> {:id (str lfo-key "-" field)
                      :destination {:kind :audio-lfo :lfo-id (keyword lfo-key) :field (keyword field)}
                      :range range}
               (= "morph" field) (assoc :quantize {:ratios :preferred}))
        taken (set (map (comp events/wire-id :id) choices))]
    (cond
      (and (nil? knob-id) (not= "new" knob)) {:error "Choose a knob, or a new one."}
      (or (nil? range) (some nil? range) (= (first range) (second range))) {:error "Choose two different endpoints."}
      (= "new" knob) [:knob/create {:knob-id (first (remove taken (map #(str "knob-" %) (iterate inc 1))))
                                    :name (str (get-in lfo [:config :name] lfo-key) " " (str/lower-case (knob-label field)))
                                    :links [link]}]
      :else [:knob/link {:knob-id knob-id :link link}])))

(defn new-lfo-id
  "A keyword ID from a display name that no projected LFO already uses."
  [name lfos]
  (let [base (events/slug name)
        base (str/replace base #"[^a-z0-9-]" "-")
        taken (set (map (comp events/wire-id :id) lfos))]
    (first (remove taken (cons base (map #(str base "-" %) (iterate inc 2)))))))

(defn trace-points
  "SVG polyline points for a shape in a 0 0 100 40 box. Signed values span
  -1..1 around the middle; unsigned values 0..1 from the bottom."
  [values signed?]
  (let [values (vec (filter finite? values))
        n (count values)]
    (when (> n 1)
      (let [peak (if signed? (max 1.0e-9 (apply max (map js/Math.abs values))) 1.0)]
        (str/join " " (map-indexed (fn [i v]
                                     (str (.toFixed (* 100 (/ i (dec n))) 2) ","
                                          (.toFixed (if signed? (- 20 (* 18 (/ v peak))) (- 38 (* 36 v))) 2)))
                                   values))))))

(defn analysed-label
  "Where the last window's analysis ends, as the REPL's :analysed-until-beat
  and :tail-guard read: a cycle stops its tail a guard before the bar line
  (#912); an envelope reads its whole window."
  [{:keys [analysed-until-beat tail-guard]}]
  (if-not (finite? analysed-until-beat)
    "—"
    (str "beat " (.toFixed analysed-until-beat 3)
         (when (finite? (:ms tail-guard))
           (str " · guard " (.toFixed (:ms tail-guard) 1) " ms" (when (:clamped? tail-guard) " (clamped)"))))))

(defn- cyclic [table] (when (seq table) (conj (vec table) (first table))))

;; Events

(defn- send [db op fields]
  (let [[effect request] (events/command db op fields nil nil)]
    {:db (update-in db ui-path dissoc :error)
     :fx [[effect (assoc request :on-failure [::failed])]]}))

(rf/reg-event-db ::failed (fn [db [_ message]] (assoc-in db (conj ui-path :error) (str message))))

(rf/reg-event-db ::edit (fn [db [_ path value]] (assoc-in db (into ui-path path) value)))

(defn edit-form [form field value]
  (if (and (#{:window :morph} field) (= value current-duration))
    (dissoc form field)
    (assoc form field value)))

(rf/reg-event-db ::edit-field
  (fn [db [_ owner id field value]]
    (if (drafts/current? db owner id)
      (update-in db (conj drafts/path id)
                 (fn [form]
                   (cond-> (-> form (assoc :owner owner) (update :edits edit-form field value))
                     (:pending form) (update-in [:pending :edited-after] (fnil conj #{}) field))))
      db)))

(rf/reg-event-fx ::apply [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ owner id]]
    (let [path (conj drafts/path id)
          {:keys [edits pending] :as form} (get-in db path)]
      (when (and (= owner (:owner form)) (drafts/connected? db)
                 (drafts/current? db owner id) (not (drafts/pending? form)))
        (let [{:keys [error fields]} (configure-payload id edits)]
          (cond
            error {:db (assoc-in db (conj path :error) error)}
            (seq (:config fields))
            (let [command-id (if (and (:uncertain? pending) (empty? (:edited-after pending)))
                               (:command-id pending) unique)
                  result [::apply-result owner id unique]
                  [effect request] (events/command db :audio-lfo/configure
                                                  (assoc fields :show-id (:show-id owner) :command-id command-id)
                                                  (conj result :receipt))]
              {:db (assoc-in db path (-> form (dissoc :error)
                                        (assoc :pending {:request-id unique :command-id command-id})))
               :fx [[effect (assoc request :typed? true :on-failure (conj result :refused)
                                          :on-uncertain (conj result :uncertain))]]})
            :else {:db (update-in db drafts/path dissoc id)}))))))

(defn- unconfirmed [form]
  (-> form
      (assoc-in [:pending :uncertain?] true)
      (assoc :error "The show has not confirmed Apply. Review the current setting before retrying.")))

(rf/reg-event-db ::apply-result
  (fn [db [_ owner id request-id outcome reply]]
    (let [path (conj drafts/path id)
          {:keys [pending]} (get-in db path)]
      (if (and (drafts/current? db owner id) (= request-id (:request-id pending)))
        (case outcome
          :refused (update-in db path #(assoc (dissoc % :pending) :error (events/error-message reply)))
          :uncertain (update-in db path unconfirmed)
          :receipt (if (and (= "accepted" (:status reply))
                            (= (:command-id pending) (:command-id reply))
                            (= (:epoch owner) (:epoch reply))
                            (= (projection/presentation (:show-id owner)) (:show-id reply))
                            (= (events/wire-id id) (:lfo-id reply))
                            (integer? (:revision reply)))
                     (-> db (assoc-in (into path [:pending :accepted-revision]) (:revision reply)) drafts/settle)
                     (update-in db path unconfirmed)))
        db))))

(rf/reg-event-fx ::create
  (fn [{:keys [db]} _]
    (let [name (str/trim (str (get-in db (conj ui-path :new-name))))]
      (if (str/blank? name)
        {:db (assoc-in db (conj ui-path :error) "Name the LFO first.")}
        (-> (send db :audio-lfo/configure {:lfo-id (keyword (new-lfo-id name (get-in db [:show :audio-lfos])))
                                          :name name :config {}})
            (assoc-in [:db :ui :audio-lfo :new-name] ""))))))

(rf/reg-event-fx ::remove
  (fn [{:keys [db]} [_ lfo-id]]
    (send db :audio-lfo/remove {:lfo-id (keyword (events/wire-id lfo-id))})))

(rf/reg-event-db ::edit-link
  (fn [db [_ owner id field value]]
    (if (drafts/current? db owner id)
      (update-in db (conj drafts/link-path id)
                 (fn [draft]
                   (let [fields (:fields draft)
                         fields (if (= :field field)
                                  (assoc (knob-form-defaults value) :knob (:knob fields))
                                  (assoc fields field value))]
                     (assoc (dissoc draft :error) :owner owner :fields fields))))
      db)))

(rf/reg-event-fx ::link-knob [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db unique]} [_ owner id]]
    (let [path (conj drafts/link-path id)
          {:keys [fields request-id] :as draft} (get-in db path)
          view (get-in db [:server-projection :view])]
      (when (and (= owner (:owner draft)) (drafts/current? db owner id)
                 (drafts/connected? db) (nil? request-id))
        (let [lfo (some #(when (= id (:id %)) %) (:audio-lfos view))
              result (knob-link-payload lfo fields (knobs/options (get-in view [:knobs :knobs])))]
          (if-let [error (:error result)]
            {:db (assoc-in db (conj path :error) error)}
            (let [[op body] result
                  reply [::link-result owner id unique]
                  [effect request] (events/command db op (assoc body :show-id (:show-id owner))
                                                    (conj reply :receipt) (:epoch owner) nil (:runtime-id owner))]
              {:db (assoc-in db path (assoc (dissoc draft :error) :request-id unique :submitted fields))
               :fx [[effect (assoc request :typed? true :on-failure (conj reply :failed))]]})))))))

(rf/reg-event-db ::link-result
  (fn [db [_ owner id request-id outcome reply]]
    (let [path (conj drafts/link-path id)
          draft (get-in db path)]
      (if (and (drafts/current? db owner id) (= request-id (:request-id draft)))
        (let [accepted? (and (= :receipt outcome) (= "accepted" (:status reply)))
              finished (dissoc draft :request-id :submitted)]
          (cond
            (not accepted?) (assoc-in db path (assoc finished :error (events/error-message reply)))
            (= (:submitted draft) (:fields draft)) (update-in db drafts/link-path dissoc id)
            :else (assoc-in db path finished)))
        db))))

;; Views

(defn- input-value [event] (.. event -target -value))

(defn- source-chart [{:keys [input last config]} meter]
  (let [{:keys [kind values duration-ms]} input
        pcm? (= "pcm" (events/wire-id kind))
        window (:window last)
        span (when (and (finite? (:start-beat window)) (finite? (:end-beat window)))
               (- (:end-beat window) (:start-beat window)))
        grid (when (and span (not pcm?))
               (musical-grid/grid {:start-beat 0.0 :span-beats span :meter meter}))]
    [:figure.audio-lfo-chart.source
     [:figcaption [:span "Source band"]
      [:small (cond pcm? (str "two periods · " (.toFixed (or duration-ms 0) 1) " ms")
                    span (str "envelope over " (window-label (:window config)))
                    :else "no window yet")]]
     (if-let [points (trace-points (if pcm? values (let [peak (apply max 1.0e-9 values)] (map #(/ % peak) values))) pcm?)]
       [:svg {:view-box "0 0 100 40" :preserve-aspect-ratio "none" :role "img"
              :aria-label (if pcm? "Band-isolated waveform at the end of the last window"
                              "Band level across the last window")}
        [widgets/grid-lines grid #(* 100 (:position %)) 0 40]
        (when pcm? [:line.zero {:x1 0 :x2 100 :y1 20 :y2 20 :vector-effect "non-scaling-stroke"}])
        [:polyline.source-trace {:points points :vector-effect "non-scaling-stroke"}]]
       [:div.audio-lfo-empty "Waiting for a whole window of captured audio"])]))

(defn- lfo-chart [{:keys [from to current history progress morph-beats]}]
  (let [line (fn [class table] (when-let [points (trace-points (cyclic table) false)]
                                 [:polyline {:class class :points points :vector-effect "non-scaling-stroke"}]))
        p (if (finite? progress) progress 1)]
    [:figure.audio-lfo-chart.shape
     [:figcaption [:span "LFO cycle"]
      [:small (if (< p 1)
                (str "morphing " (js/Math.round (* 100 p)) "% of " (some-> morph-beats (.toFixed 2)) " beats")
                "settled on the target")]]
     [:svg {:view-box "0 0 100 40" :preserve-aspect-ratio "none" :role "img"
            :aria-label (str "One LFO cycle: previous shapes, target and the current morph at "
                             (js/Math.round (* 100 p)) " percent")}
      (for [[index table] (map-indexed vector history)]
        ^{:key index} [line "history" table])
      [line "from" from]
      [line "target" to]
      [line "current" current]]
     [:div.audio-lfo-progress {:role "progressbar" :aria-valuemin 0 :aria-valuemax 100
                               :aria-valuenow (js/Math.round (* 100 p)) :aria-label "Morph progress"}
      [:i {:style {:width (str (* 100 p) "%")}}]]]))

(defn- metric [label value] [:span.audio-lfo-metric [:small label] [:strong value]])

(defn- select [label value choices change!]
  [:label label
   [:select {:value value :on-change change!}
    (for [[key text] choices] ^{:key key} [:option {:value key} text])]])

(defn- knob-section
  "The knobs that drive this LFO, each with its slider, and a form to link one."
  [owner id lfo-name links draft choices knob-values connected?]
  (let [form (:fields draft)
        {:keys [field from to knob]} (merge (knob-form-defaults (:field form "band")) form)
        edit! (fn [key] #(rf/dispatch [::edit-link owner id key (input-value %)]))
        endpoints (if (= "morph" field) morph-beats bands)
        labels (into {} (map (juxt :id :label)) choices)]
    [:div.audio-lfo-knobs
     (for [{:keys [knob-id knob-name link-id value field]} links
           :let [name (get labels knob-id knob-name)
                 value (get knob-values knob-id value)
                 destination (knob-label (events/wire-id field))]]
       ^{:key (pr-str [knob-id link-id])}
       [:label.audio-lfo-knob {:data-knob-id (events/wire-id knob-id) :data-field (events/wire-id field)}
        [:span (str name " → " (str/lower-case destination))
         [:output (.toFixed (js/Number value) 3)]]
        [:input {:type "range" :min 0 :max 1 :step 0.001 :value value :disabled (not connected?)
                 :aria-label (str name " knob on " lfo-name " " (str/lower-case destination))
                 :on-change #(rf/dispatch [::knobs/set-value knob-id (js/parseFloat (input-value %)) owner])}]])
     [:div.audio-lfo-form.audio-lfo-knob-form
      [select "Knob drives" field knob-fields (edit! :field)]
      [select "From" from endpoints (edit! :from)]
      [select "To" to endpoints (edit! :to)]
      [select "Knob" (or knob "") (into [["" "Choose…"] ["new" "New knob"]]
                                        (map (juxt :value :label)) choices)
       (edit! :knob)]
      [:button.button {:data-icon "link" :type "button" :disabled (or (not connected?) (:request-id draft) (str/blank? knob))
                       :on-click #(rf/dispatch [::link-knob owner id])} "Link knob"]]
     (when-let [error (:error draft)] [:p.knob-error {:role "alert"} error])]))

(defn- lfo-card [ui owner lfo meter connected? {:keys [durations links]} choices knob-values]
  (let [key (events/wire-id (:id lfo))
        id (keyword key)
        draft (get-in ui [:forms id])
        last (:last lfo)
        config (merge (:config lfo) durations)
        form (merge (form-of config) (:edits draft))
        edit! (fn [field] #(rf/dispatch [::edit-field owner id field (input-value %)]))
        status (events/wire-id (:status lfo))]
    [:article.audio-lfo-card {:data-lfo-id key :data-status status}
     [:div.audio-lfo-head
      [:strong (:name config)]
      [:span.audio-lfo-band (:band-label lfo)]
      [ui-status/<status-badge> {:status (status-tones status) :class "audio-lfo-status" :props {:data-status status}}
       (get statuses status status)]
      [:button.text-button {:data-icon "trash-2" :type "button" :disabled (not connected?) :aria-label (str "Remove audio LFO " (:name config))
                            :on-click #(rf/dispatch [::remove (:id lfo)])} "Remove"]]
     [:div.audio-lfo-metrics
      [metric "Waveform" (events/wire-id (:waveform-id lfo))]
      [metric "Level" (if (finite? (:level-db last)) (str (.toFixed (:level-db last) 1) " dBFS") "—")]
      [metric "Confidence" (if (finite? (:confidence last)) (str (js/Math.round (* 100 (:confidence last))) "%") "—")]
      [metric "Pitch" (if (finite? (:frequency-hz last)) (str (.toFixed (:frequency-hz last) 1) " Hz") "—")]
      [metric "Late by" (if (finite? (:latency-beats last)) (str (.toFixed (:latency-beats last) 3) " beats") "—")]
      [metric "Analysed to" (analysed-label last)]
      [metric "Shapes" (str (:commits lfo 0))]]
     [:div.audio-lfo-charts [source-chart (assoc lfo :config config) meter] [lfo-chart lfo]]
     [:div.audio-lfo-form
      [select "Band" (:band form) bands (edit! :band)]
      [select "Shape from" (:extract form) extract-modes (edit! :extract)]
      [select "Window" (:window form) (duration-choices windows (:window config)) (edit! :window)]
      [select "Morph over" (:morph form) (duration-choices morphs (:morph config)) (edit! :morph)]
      [:label "Smoothing"
       [:input {:type "range" :min 0 :max 0.95 :step 0.05 :value (:smoothing form) :on-change (edit! :smoothing)}]]
      [select "In silence" (:on-silence form) silence-policies (edit! :on-silence)]
      [:button.button {:data-icon "check" :type "button" :disabled (or (not connected?) (drafts/pending? draft))
                       :on-click #(rf/dispatch [::apply owner id])} "Apply"]]
     (when (drafts/pending? draft) [:p.small.muted {:role "status"} "Waiting for the show to confirm Apply."])
     (when-let [error (:error draft)] [:p.knob-error {:role "alert"} error])
     [knob-section owner id (:name config) links (get-in ui [:knob-forms id]) choices knob-values connected?]]))

(rf/reg-sub ::view
  (fn [db _]
    (let [view (get-in db [:server-projection :view])
          knob-list (get-in view [:knobs :knobs])]
      {:lfos (get-in db [:show :audio-lfos])
       :details (into {} (map (fn [{:keys [id config knobs]}]
                                [(events/wire-id id) {:durations (select-keys config [:window :morph]) :links knobs}]))
                      (:audio-lfos view))
       :meter (get-in db [:show :transport :meter]) :choices (knobs/options knob-list)
       :knob-values (into {} (map (fn [knob] [(:id knob) (or (knobs/draft-value db knob) (:value knob))])) knob-list)
       :connected? (drafts/connected? db) :owner (drafts/owner db) :ui (get-in db ui-path)})))

(defn panel
  "Connections panel listing every audio-shaped LFO. It subscribes to its own
  slice of the projection, since the Connections view passes only a few keys."
  []
  (let [{:keys [lfos meter connected? ui details owner choices knob-values]} @(rf/subscribe [::view])
        error (:error ui)]
    [:section.audio-lfo-panel.panel {:aria-label "Audio-shaped LFOs"}
     [:div.panel-top [:strong "Audio LFOs"]
      [:span.small.muted "A band of the captured input, one shape per window, morphing into a waveform for any LFO"]]
     [:div.audio-lfo-body
      (if (seq lfos)
        (for [lfo lfos :let [id (events/wire-id (:id lfo))]]
          ^{:key id} [lfo-card ui owner lfo meter connected? (get details id) choices knob-values])
        [:p.small.muted "No audio LFOs yet. Each one appears as a waveform in the LFO picker."])
      [:div.audio-lfo-create
       [:input {:type "text" :placeholder "New audio LFO name" :aria-label "New audio LFO name"
                :value (or (:new-name ui) "")
                :on-change #(rf/dispatch [::edit [:new-name] (input-value %)])
                :on-key-down #(when (= "Enter" (.-key %)) (rf/dispatch [::create]))}]
       [:button.button {:data-icon "plus" :type "button" :disabled (not connected?) :on-click #(rf/dispatch [::create])} "Add audio LFO"]]
      (when error [:p.knob-error {:role "alert"} error])]]))

(defn row
  "Audio LFOs as a Connections row."
  []
  (let [n (count (:lfos @(rf/subscribe [::view])))]
    [row/row {:id "connections/audio-lfos" :title "Audio LFOs" :status (if (pos? n) :success :faint)
              :values [["" (if (pos? n) (str n (if (= 1 n) " LFO" " LFOs")) "none")]]}
     [panel]]))
