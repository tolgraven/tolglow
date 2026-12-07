(ns tolglow.studio.stems
  "Instrument stems (#675) in the audio input panel. The editor adds :stems to
  the capture configuration; each live card shows the stem's level, onsets,
  bleed and tempo gate from the capture status, and what it drives. Routing
  buttons submit the same event subscriber and patch saves as tolglow.stems
  in the REPL (route-onset!, route-level!, route-knob!), built by tolglow.audio.stem-routes. See docs/stems.md."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.audio.stem-routes :as stem-routes]
            [tolglow.studio.events :as events]
            [tolglow.studio.patchbay :as patchbay]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.subscriber-editor]))

(def max-stems 16)

(def preset-labels
  {:kick "Kick" :snare "Snare" :hats "Hats" :bass "Bass" :guitar "Guitar" :vocals "Vocals" :keys "Keys" :full "Full range"})

(defn- wire [x] (events/wire-id x))

(defn- text [event] (.. event -target -value))

(defn form-rows
  "Editable stem rows from a saved capture configuration. Detector settings
  set from the REPL ride along unchanged as :overrides."
  [config]
  (mapv (fn [{:keys [id channel preset] :as stem}]
          (cond-> {:id (wire id) :channel (str channel) :preset (if preset (wire preset) "full")}
            (seq (dissoc stem :id :channel :preset)) (assoc :overrides (dissoc stem :id :channel :preset))))
        (:stems config)))

(defn payload
  "Validated :stems for a capture of `channels` channels, or nil without rows.
  Throws a readable error, as the rest of the audio form does."
  [rows channels]
  (when (seq rows)
    (when (> (count rows) max-stems) (throw (js/Error. "Use at most 16 stems.")))
    (let [stems (mapv (fn [{:keys [id channel preset overrides]}]
                        (let [id (str/trim (str id)) n (js/Number channel)]
                          (when-not (re-matches #"[a-z][a-z0-9-]{0,31}" id)
                            (throw (js/Error. (str "Name stems in lowercase, such as kick or bass-di (\"" id "\")."))))
                          (when-not (and (js/Number.isInteger n) (<= 1 n channels))
                            (throw (js/Error. (str "Stem " id " needs a channel from 1 to " channels "."))))
                          (merge overrides {:id (keyword id) :channel n :preset (keyword (or (not-empty preset) "full"))})))
                      rows)]
      (when-not (apply distinct? (map :id stems)) (throw (js/Error. "Each stem needs its own name.")))
      stems)))

(defn- edit! [path value] (rf/dispatch-sync [:connections/edit path value]))

(defn current-spec
  "The running patch exactly as saved: the projection's EDN source keeps
  keyword identities that the JSON view turns into text."
  [db]
  (when-let [source (get-in db [:show :patch :source])]
    (try (reader/read-string source) (catch :default _ nil))))

(defn- show-owner [db]
  (projection/identity-of (or (get-in db [:server-projection :view]) (:show db))))

(defn- owned-edit [db route]
  (let [edit (get-in db [:stems route])]
    (when (= (:owner edit) (show-owner db)) edit)))

(defn- subscriber-definitions [db]
  (get-in db [:server-projection :view :event-subscribers :subscribers] []))

(defn- onset-ready? [db]
  (and (get-in db [:connection :connected?]) (not (:awaiting-full? db))
       (map? (get-in db [:server-projection :view :event-subscribers]))
       (vector? (subscriber-definitions db))))

(defn- edit-onset [{:keys [db unique]} owner operation notice]
  (when (and (= owner (show-owner db)) (onset-ready? db)
             (nil? (:request-id (owned-edit db :onset-route))))
    (let [request {:owner owner :request-id unique}]
      {:db (assoc-in db [:stems :onset-route] request)
       :subscribers/http {:body (assoc operation :runtime-id (:runtime-id owner) :expected-epoch (:epoch owner))
                          :ok [:stems/onset-result request notice]
                          :fail [:stems/onset-result request nil]}})))

(rf/reg-event-fx :stems/route-onset [(rf/inject-cofx :studio/unique)]
  (fn [coeffects [_ owner stem cue-id]]
    (edit-onset coeffects owner {:op :save :subscriber (stem-routes/onset-subscriber (keyword stem) (keyword cue-id))}
                (str "Every " stem " onset now launches " cue-id "."))))

(rf/reg-event-fx :stems/unroute-onset [(rf/inject-cofx :studio/unique)]
  (fn [coeffects [_ owner subscriber]]
    (when-let [id (:id subscriber)]
      (edit-onset coeffects owner {:op :remove :id id :expected-subscriber subscriber}
                  (str "Removed " (wire id) ".")))))

(rf/reg-event-fx :stems/onset-result
  (fn [{:keys [db]} [_ request notice reply]]
    (when (and request (= request (owned-edit db :onset-route)))
      (let [finished {:owner (:owner request)}
            accepted? (and notice (= :accepted (:status reply)))]
        (cond-> {:db (assoc-in db [:stems :onset-route]
                               (if accepted? (assoc finished :notice notice)
                                   (assoc finished :error (events/error-message reply))))}
          (and (not accepted?) (:stream-id db) (onset-ready? db))
          (assoc :studio/stream-reply [(:stream-id db) {:op :resync}]))))))

(defn- save-stem-patch [{:keys [db unique]} build-spec notice]
  (let [owner (show-owner db)]
    (when-not (or (:request-id (owned-edit db :onset-route)) (:request-id (owned-edit db :patch-route)))
      (let [request {:owner owner :request-id unique}
            spec (build-spec (current-spec db))]
        {:db (assoc-in db [:stems :patch-route] request)
         :studio/http {:path "/api/patch/save"
                       :body {:runtime-id (:runtime-id owner) :expected-epoch (:epoch owner)
                              :source (pr-str spec) :enable? true}
                       :on-success [:stems/route-result request notice]
                       :on-failure [:stems/route-result request nil]}}))))

(rf/reg-event-fx :stems/route-level [(rf/inject-cofx :studio/unique)]
  (fn [coeffects [_ stem cue-id param]]
    (save-stem-patch coeffects
                     #(stem-routes/with-level-route % (keyword stem) (keyword cue-id) (keyword param) {})
                     (str "Saved the " stem " level route to " cue-id " · " param "."))))

(rf/reg-event-fx :stems/route-knob [(rf/inject-cofx :studio/unique)]
  (fn [{:keys [db] :as coeffects} [_ stem knob]]
    (when-let [choice (some #(when (= knob (:value %)) %) (patchbay/knob-options db))]
      (save-stem-patch coeffects
                       #(stem-routes/with-knob-route % (keyword stem) (:id choice) {})
                       (str "Saved the " stem " level route to knob " (:label choice) ".")))))

(rf/reg-event-db :stems/route-result
  (fn [db [_ request notice reply]]
    (if (and request (= request (owned-edit db :patch-route)))
      (let [finished {:owner (:owner request)}]
        (assoc-in db [:stems :patch-route]
                  (if (and notice (contains? #{:accepted "accepted"} (:status reply)))
                    (assoc finished :notice notice)
                    (assoc finished :error (events/error-message reply)))))
      db)))

(rf/reg-sub :stems/show
  (fn [db _]
    {:show (:show db) :knobs (patchbay/knob-options db) :spec (current-spec db)
     :subscriber-definitions (subscriber-definitions db)
     :onset {:owner (show-owner db) :ready? (onset-ready? db) :edit (owned-edit db :onset-route)}
     :patch-route (owned-edit db :patch-route)}))

(defn- level-text [level-db] (if (number? level-db) (str (.toFixed level-db 1) " dB") "—"))

(defn- route-lines [cues knobs {:keys [onsets ports]} {:keys [owner ready? edit by-id]}]
  (let [cue-name (fn [id] (or (some #(when (= (wire id) (wire (:id %))) (:name %)) cues) (wire id)))
        knob-name (fn [id] (or (some #(when (= id (:id %)) (:label %)) knobs) (wire id)))]
    (concat
     (for [{:keys [subscriber-id enabled? actions]} onsets
           {:keys [op select]} actions :when (= "cue/launch" (wire op))]
       ^{:key (str "onset-" (wire subscriber-id))}
       [:li.stem-route {:data-kind "onset"}
        [:span (str "Onset → launch " (str/join ", " (map cue-name (:ids select))) (when-not enabled? " · disabled"))]
        [:button.icon-button {:data-icon "x" :type "button" :aria-label (str "Remove " (wire subscriber-id))
                              :disabled (or (not ready?) (:request-id edit))
                              :on-click #(rf/dispatch [:stems/unroute-onset owner (get by-id subscriber-id)])}]])
     (for [{:keys [route-id feature cue-id param knob-id]} ports]
       ^{:key (str "port-" (pr-str route-id))}
       [:li.stem-route {:data-kind (if knob-id "knob" "level")}
        [:span (str (str/capitalize (wire feature)) " → "
                    (if knob-id (str "knob " (knob-name knob-id))
                        (str (cue-name cue-id) " · " (wire param))))]]))))

(defn- route-form [stem show knobs busy? onset]
  (let [choice (r/atom {:cue "" :param "" :knob ""})]
    (fn [stem show knobs busy? {:keys [owner ready?]}]
      (let [{:keys [cue param knob]} @choice
            params (patchbay/parameter-options show cue)]
        [:div.stem-route-form
         [:label [:span "Cue"]
          [:select {:aria-label (str stem " cue") :value cue :on-change #(swap! choice assoc :cue (text %) :param "")}
           [:option {:value ""} "Choose a cue"]
           (for [c (:cues show)] ^{:key (wire (:id c))} [:option {:value (wire (:id c))} (or (:name c) (wire (:id c)))])]]
         [:button.button {:data-icon "play" :type "button" :disabled (or busy? (not ready?) (str/blank? cue))
                          :on-click #(rf/dispatch [:stems/route-onset owner stem cue])} "Launch on onset"]
         [:label [:span "Parameter"]
          [:select {:aria-label (str stem " parameter") :value param :disabled (str/blank? cue)
                    :on-change #(swap! choice assoc :param (text %))}
           [:option {:value ""} "Numeric parameter"]
           (for [{:keys [id label]} params] ^{:key id} [:option {:value id} label])]]
         [:button.button {:data-icon "gauge" :type "button" :disabled (or busy? (str/blank? cue) (str/blank? param))
                          :on-click #(rf/dispatch [:stems/route-level stem cue param])} "Drive with level"]
         ;; A linked knob fans the level out to every destination it links (#675).
         [:label [:span "Knob"]
          [:select {:aria-label (str stem " knob") :value (or knob "") :on-change #(swap! choice assoc :knob (text %))}
           [:option {:value ""} "Linked knob"]
           (for [{:keys [value label]} knobs] ^{:key value} [:option {:value value} label])]]
         [:button.button {:data-icon "power" :type "button" :disabled (or busy? (str/blank? knob))
                          :on-click #(rf/dispatch [:stems/route-knob stem knob])} "Turn knob with level"]]))))

(defn- onset-lamp
  "Lights for a moment whenever the onset count advances. The timer starts
  in the update lifecycle and is cleared on unmount; render stays pure."
  []
  (let [lit? (r/atom false) timer (atom nil)
        flash! (fn [] (reset! lit? true)
                 (some-> @timer js/clearTimeout)
                 (reset! timer (js/setTimeout #(reset! lit? false) 180)))]
    (r/create-class
     {:display-name "StemOnsetLamp"
      :component-did-update (fn [this [_ previous]]
                              (let [[_ current] (r/argv this)]
                                (when (and (number? previous) (number? current) (> current previous)) (flash!))))
      :component-will-unmount (fn [_] (some-> @timer js/clearTimeout))
      :reagent-render (fn [_count] [:i.stem-onset {:class (when @lit? "lit") :aria-hidden true}])})))

(defn- stem-card [{:keys [id channel preset]} feature routes show knobs busy? onset]
  (let [count (:onset-count feature)
        stem (wire id) level (max 0 (min 1 (or (:level feature) 0)))]
    [:article.stem-card {:aria-label (str "Stem " stem)}
     [:div.stem-head
      [onset-lamp count]
      [:strong stem]
      [:span.stem-meta (str "Ch " channel " · " (get preset-labels (keyword (wire preset)) (wire preset)))]]
     [:div.stem-level
      [:meter {:min 0 :max 1 :value level :aria-label (str stem " level")}]
      [:span (level-text (:level-db feature))]]
     [:div.stem-metrics
      [:div [:small "Onsets"] [:strong (or count "—")]]
      [:div [:small "Bleed rejected"] [:strong (or (:bleed-count feature) "—")]]
      [:div [:small "Gate"] [:strong (if (number? (:gate-ms feature))
                                       (str (js/Math.round (:gate-ms feature)) " ms"
                                            (when (number? (:bpm feature)) (str " @ " (js/Math.round (:bpm feature)) " BPM")))
                                       "—")]]
      [:div [:small "Last onset"] [:strong (if (number? (:last-onset-beat feature))
                                             (str "beat " (.toFixed (:last-onset-beat feature) 2)) "—")]]]
     (let [lines (route-lines (:cues show) knobs routes onset)]
       (if (seq lines) [:ul.stem-routes lines] [:p.small.muted "Not routed yet."]))
     [route-form stem show knobs busy? onset]]))

(defn- editor [s width running?]
  (let [rows (get-in s [:audio-form :stems] [])
        disabled? (or running? (contains? (:pending s) :audio-start))]
    [:div.stem-editor
     (for [[index {:keys [id channel preset]}] (map-indexed vector rows)]
       ^{:key index}
       [:div.stem-row
        [:label [:span "Name"] [:input {:value id :placeholder "kick" :disabled disabled? :max-length 32
                                        :on-change #(edit! [:audio-form :stems index :id] (str/lower-case (text %)))}]]
        [:label [:span "Channel"]
         [:select {:value channel :disabled disabled? :on-change #(edit! [:audio-form :stems index :channel] (text %))}
          (for [n (range 1 (inc (max 1 width)))] ^{:key n} [:option {:value (str n)} n])]]
        [:label [:span "Instrument"]
         [:select {:value preset :disabled disabled? :on-change #(edit! [:audio-form :stems index :preset] (text %))}
          (for [p stem-routes/presets] ^{:key p} [:option {:value (name p)} (preset-labels p)])]]
        [:button.icon-button {:data-icon "x" :type "button" :disabled disabled? :aria-label (str "Remove stem " (inc index))
                              :on-click #(edit! [:audio-form :stems] (vec (concat (take index rows) (drop (inc index) rows))))}]])
     [:button.text-button {:data-icon "plus" :type "button" :disabled (or disabled? (>= (count rows) max-stems))
                           :on-click #(edit! [:audio-form :stems]
                                             (conj (vec rows) {:id "" :channel (str (min (max 1 width) (inc (count rows)))) :preset "full"}))}
      "+ Add stem"]]))

(defn panel [s]
  (let [{:keys [show knobs spec subscriber-definitions onset patch-route]} @(rf/subscribe [:stems/show])
        onset (assoc onset :by-id (into {} (map (juxt :id identity)) subscriber-definitions))
        audio (:audio s) running? (contains? #{"starting" "running" "stopping"} (:state audio))
        width (js/Number (get-in s [:audio-form :channels]))
        configured (get-in audio [:config :stems])
        ;; Stem levels change on every frame; they arrive on the :connections lane.
        features (get-in (or (:audio-features @(rf/subscribe [:connections/live])) (:features audio)) [:stems])
        routes (stem-routes/routes subscriber-definitions spec)
        feature-of (fn [id] (or (get features (keyword (wire id))) (get features (wire id))))]
    [:details.stem-panel {:open (boolean (or (seq configured) (seq (get-in s [:audio-form :stems]))))}
     [:summary [:span.section-label "INSTRUMENT STEMS"]
      [:span.small.muted (if (seq configured) (str (count configured) " stems from this capture") "Name channels of a multichannel input")]]
     [:p.small.muted "Each stem reads one channel: its onsets can launch cues and its level can drive a parameter. While the transport is stopped, stems launch nothing and their routes hold."]
     ;; Stems are part of the capture configuration: edit them while stopped.
     (if (and running? (seq configured))
       [:p.small.muted "Stop capture to rename stems or change their channels."]
       [editor s width running?])
     (when (and running? (seq configured))
       [:div.stem-cards
        (for [stem configured]
          ^{:key (wire (:id stem))}
          [stem-card stem (feature-of (:id stem)) (get routes (keyword (wire (:id stem)))) show knobs
           (or (get-in onset [:edit :request-id]) (:request-id patch-route)) onset])])
     (when-let [error (get-in onset [:edit :error])] [:p.connection-error {:role "alert"} error])
     (when-let [notice (get-in onset [:edit :notice])] [:p.small {:role "status"} notice])
     (when-let [error (:error patch-route)] [:p.connection-error {:role "alert"} error])
     (when-let [notice (:notice patch-route)] [:p.small {:role "status"} notice])]))
