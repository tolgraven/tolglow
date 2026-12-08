(ns tolglow.studio.debug
  (:require [clojure.string :as str]
            [goog.dom :as dom]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.agent-observation :as observation]
            [tolglow.studio.debug-socket]
            [tolglow.studio.dmx-map :as dmx-map]
            [tolglow.studio.pretty :as pretty]
            [tolglow.studio.subscriber-editor :as editor]))

(def retention 320)

(defn label [value] (if (keyword? value) (subs (str value) 1) (str value)))

(defn- emit! [event] (rf/dispatch event))

(defn- value [event] (.. event -target -value))

(defn- displayed-rows [debug] (or (:frozen debug) (:rows debug) []))

(defn- active? [db handle] (= handle (get-in db [:debug :handle])))

(defn- reply [db message]
  (let [{:keys [handle generation runtime]} (:debug db)]
    [handle generation message runtime]))

(rf/reg-event-fx :debug/open
  (fn [{:keys [db]} [_ handle]]
    {:db (assoc db :debug {:handle handle :tab :events :rows [] :filters {} :status :connecting})
     :debug/connect handle :dispatch [:subscribers/load]}))
(rf/reg-event-fx :debug/close
  (fn [{:keys [db]} [_ handle]]
    (when (active? db handle)
      {:db (dissoc db :debug) :debug/disconnect true})))
(rf/reg-event-fx :debug/socket-open
  (fn [{:keys [db]} [_ handle generation]]
    (when (active? db handle)
      (let [db (update db :debug #(-> % (assoc :generation generation :status :connected) (dissoc :error)))]
        (cond-> {:db db}
          (some? (get-in db [:debug :universe]))
          (assoc :debug/send (reply db {:op :dmx/subscribe :universe (get-in db [:debug :universe])})))))))
(rf/reg-event-db :debug/disconnected
  (fn [db [_ handle reason]]
    (if (active? db handle)
      (update db :debug #(-> % (dissoc :generation :packet) (assoc :status :reconnecting :error reason))) db)))

(defn accept-events [debug {:keys [runtime-id cursor events skipped]}]
  (let [same? (= runtime-id (:runtime debug))
        last-id (if same? (get debug :cursor -1) -1)
        rows (if same? (:rows debug) [])
        new-rows (filter #(and (int? (:id %)) (< last-id (:id %) (inc cursor))) events)]
    (if (< cursor last-id) debug
      (cond-> (assoc debug :runtime runtime-id :cursor cursor
                           :rows (vec (take-last retention (into rows new-rows)))
                           :skipped (+ (if same? (:skipped debug 0) 0) (or skipped 0)))
        (and (:runtime debug) (not same?))
        (dissoc :frozen :frozen-cursor :selected :packet)))))

(rf/reg-event-fx :debug/frame
  (fn [{:keys [db]} [_ handle generation {:keys [protocol kind token cursor universe bytes] :as frame}]]
    (when (and (active? db handle) (= generation (get-in db [:debug :generation]))
               (= protocol "tolglow-debug/1"))
      (case kind
        :events (when (and (string? (:runtime-id frame)) (vector? (:events frame)) (nat-int? cursor))
                  (let [db (update db :debug accept-events frame)]
                    {:db db :debug/send (reply db {:op :ack :cursor cursor})}))
        :dmx (when (string? token)
               (cond-> {:debug/send (reply db {:op :dmx/ack :token token})}
                 (and (= universe (get-in db [:debug :universe]))
                      (= (:runtime-id frame) (get-in db [:debug :runtime]))
                      (or (nil? bytes) (= 512 (.-length bytes))))
                 (assoc :db (assoc-in db [:debug :packet] (select-keys frame [:frame-number :epoch :bytes])))))
        nil))))

(rf/reg-event-db :debug/filter
  (fn [db [_ k v]] (-> db (assoc-in [:debug :filters k] v) (assoc-in [:debug :limit] 50))))
(rf/reg-event-db :debug/toggle-filters
  (fn [db _] (update-in db [:debug :filters-open?] not)))
(rf/reg-fx :debug/focus
  (fn [id]
    (r/after-render #(some-> (or (dom/getElement id) (dom/getElement "debug-filters-toggle")) .focus))))
(rf/reg-event-fx :debug/clear-filters
  (fn [{:keys [db]} _]
    {:db (update db :debug assoc :filters {} :limit 50) :debug/focus "debug-filter-type"}))
(rf/reg-event-db :debug/more (fn [db _] (update-in db [:debug :limit] #(+ (or % 50) 50))))
(defn- row-id [id] (str "debug-event-" id))
(rf/reg-event-fx :debug/select-row
  (fn [{:keys [db]} [_ id]]
    {:db (assoc-in db [:debug :selected] id)
     :debug/focus (if id "debug-inspector-title" (row-id (get-in db [:debug :selected])))}))
(rf/reg-event-db :debug/bank (fn [db [_ n]] (assoc-in db [:debug :bank] n)))
(rf/reg-event-db :debug/freeze
  (fn [db _]
    (update db :debug #(if (:frozen %) (dissoc % :frozen :frozen-cursor)
                         (assoc % :frozen (:rows %) :frozen-cursor (:cursor %))))))
(rf/reg-event-fx :debug/tab
  (fn [{:keys [db]} [_ tab]]
    (let [db (assoc-in db [:debug :tab] tab)]
      (if (and (not= tab :dmx) (get-in db [:debug :universe]))
        {:db (update db :debug dissoc :universe :packet) :debug/send (reply db {:op :dmx/unsubscribe})}
        {:db db}))))
(rf/reg-event-fx :debug/universe
  (fn [{:keys [db]} [_ universe]]
    (let [db (update db :debug #(-> % (assoc :universe universe :bank 0) (dissoc :packet)))]
      {:db db :debug/send (reply db (if (some? universe) {:op :dmx/subscribe :universe universe}
                                     {:op :dmx/unsubscribe}))})))

(rf/reg-sub :debug/state (fn [db _] (:debug db)))
(rf/reg-sub :debug/universes (fn [db _] (get-in db [:show :output :universes])))

(rf/reg-sub :debug/rig-fixtures (fn [db _] (get-in db [:show :rig :fixtures])))

(rf/reg-sub :debug/universe (fn [db _] (get-in db [:debug :universe])))

(rf/reg-sub :debug/bank (fn [db _] (get-in db [:debug :bank] 0)))

;; Rig layout of the selected universe. Derived once per rig/universe change,
;; not per DMX packet, so every cell gets an identical slot between packets.
(rf/reg-sub :debug/universe-slots :<- [:debug/rig-fixtures] :<- [:debug/universe]
  (fn [[fixtures universe] _] (when (some? universe) (dmx-map/universe-slots fixtures universe))))

(rf/reg-sub :debug/bank-labels :<- [:debug/universe-slots]
  (fn [slots _] (when slots (mapv #(dmx-map/bank-label slots %) (range 8)))))

(rf/reg-sub :debug/bank-layout :<- [:debug/universe-slots] :<- [:debug/bank]
  (fn [[slots bank] _]
    (when-let [start (when slots (* dmx-map/bank-size bank))]
      {:slots (subvec slots start (+ start dmx-map/bank-size))
       :runs (dmx-map/bank-runs slots start)
       :legend (into [] (comp (keep :style) (distinct)) (subvec slots start (+ start dmx-map/bank-size)))})))

(def filter-fields [[:type "Event type"] [:category "Category"] [:emitter "Emitter"] [:subscribers "Subscriber"]])

(defn- emitter-label [id]
  ;; EDN keeps keyword and string IDs distinct in the select's string values.
  (when (some? id) (pr-str id)))

(defn- field-values [row k]
  (case k
    :subscribers (map label (:subscribers row))
    :emitter (keep emitter-label [(get-in row [:emitter :id])])
    [(label (get row k))]))

(defn matches? [filters row]
  (every? (fn [[k selected]] (or (str/blank? selected) (some #{selected} (field-values row k)))) filters))

(defn- format-clock [stamp]
  (if (instance? js/Date stamp)
    (let [part #(-> % str (.padStart 2 "0"))]
      (str (part (.getHours stamp)) ":" (part (.getMinutes stamp)) ":" (part (.getSeconds stamp))
           "." (.padStart (str (.getMilliseconds stamp)) 3 "0"))) "—"))

(defn- filter-choice-label [field choice]
  (if (= field :emitter)
    (str choice (if (str/starts-with? choice ":") " (keyword)" " (text)"))
    choice))

(defn- filters [rows selections]
  [:div.debug-filters
   (for [[k title] filter-fields
         :let [selected (get selections k "")
               options (cond-> (set (mapcat #(field-values % k) rows)) (seq selected) (conj selected))]]
     ^{:key k} [:label title
                [:select {:id (str "debug-filter-" (name k)) :aria-label title :value selected :on-change #(emit! [:debug/filter k (value %)])}
                 [:option {:value ""} "All"]
                 (for [choice (sort options)]
                   ^{:key choice} [:option {:value choice} (filter-choice-label k choice)])]])])

(defn- subscribers-label [v]
  (cond (nil? v) "Unobserved" (empty? v) "None" :else (str/join ", " (map label v))))

(defn- event-toolbar
  "Filters and Pause for the feed. How many events the feed holds is in the
  view's status line; this says how many of them the list shows only when
  that is fewer (a filter, or older events not asked for yet)."
  [{:keys [filters-open? filters frozen cursor frozen-cursor]} shown total held]
  (let [active (keep (fn [[field title]]
                       (when-let [choice (not-empty (get filters field))]
                         (str title " · " choice)))
                     filter-fields)]
    [:div.debug-event-tools
     [:span.debug-count (when (< shown held) (str shown " of " total (if (seq active) " matching" " shown")))]
     [:button#debug-filters-toggle.button {:type "button" :aria-expanded (boolean filters-open?)
                      :aria-controls "debug-filter-controls"
                      :title (when (seq active) (str/join ", " active))
                      :on-click #(emit! [:debug/toggle-filters])}
      "Filters" (when (seq active) [:span.debug-filter-count (count active)])]
     [:button.button {:type "button" :aria-pressed (some? frozen) :on-click #(emit! [:debug/freeze])}
      (if frozen (str "Resume · " (- (or cursor 0) (or frozen-cursor 0)) " new") "Pause feed")]]))

(defn- event-list [debug]
  (let [rows (displayed-rows debug)
        visible (into [] (filter #(matches? (:filters debug) %)) (rseq rows))
        shown (take (:limit debug 50) visible)
        selected (some #(when (= (:id %) (:selected debug)) %) rows)]
    [:<>
     [event-toolbar debug (count shown) (count visible) (count rows)]
     [:div#debug-filter-controls {:hidden (not (:filters-open? debug))}
      (when (:filters-open? debug)
        [:div.debug-filter-panel
         [filters rows (:filters debug)]
         (when (some (comp seq val) (:filters debug))
           [:button.button.debug-clear {:data-icon "eraser" :type "button" :on-click #(emit! [:debug/clear-filters])} "Clear filters"])])]
     (when selected
       [:section.debug-inspector
        [:div.debug-feed-tools [:h3#debug-inspector-title {:tab-index -1} (label (:type selected))] [:button.button {:data-icon "x" :on-click #(emit! [:debug/select-row nil])} "Close detail"]]
        [:dl (for [[k v] [["Event" (:id selected)] ["Category" (label (:category selected))]
                          ["Emitter" (pr-str (:emitter selected))]
                          ["Subscribers" (subscribers-label (:subscribers selected))]
                          ["Delivery" (case (:delivery selected) :observed "Observed" :matched "Matched" "Unobserved")]
                          ["Timestamp" (some-> (:timestamp selected) .toISOString)]
                          ["Beat" (get-in selected [:time :beat])] ["Frame" (get-in selected [:time :frame-number])]
                          ["Epoch" (get-in selected [:time :epoch])]]]
               ^{:key k} [:div [:dt k] [:dd (str (or v "—"))]])]
        [:pre (pretty/edn (:data selected))]])
     (if (seq visible)
       [:div.debug-event-list
        [:div.debug-table-head
         [:span "Local time"] [:span "Event"] [:span.debug-emitter-heading "Category · emitter"] [:span "Subscribers"]]
        (for [{:keys [id timestamp type category emitter subscribers]} shown]
          ^{:key id} [:button.debug-row {:id (row-id id) :type "button" :data-category (label category) :aria-pressed (= (:id selected) id)
                                         :on-click #(emit! [:debug/select-row (when (not= id (:id selected)) id)])}
                      [:time {:date-time (when (instance? js/Date timestamp) (.toISOString timestamp))} (format-clock timestamp)]
                      [:span.debug-event-name [:strong (label type)]
                       [:small (str (label category) " · " (or (emitter-label (:id emitter)) "—"))]]
                      [:span.debug-recipients {:title (str "Subscribers · " (subscribers-label subscribers))}
                       (subscribers-label subscribers)]])]
       [:p.debug-empty (if (seq rows) "No events match these filters." "Waiting for emitted events.")])
     (when (< (count shown) (count visible))
       [:button.button {:data-icon "eye" :on-click #(emit! [:debug/more])} "Show older events"])
     ]))

(defn- level-pct [v] (str (* 100 (/ v 255)) "%"))

(defn- channel-tip [n v {:keys [id name attribute part]}]
  (str "Channel " n ", value " v
       (when (some? id) (str " · " name " · "
                     (case part :reserved "reserved by footprint"
                           :fine (str (dmx-map/label attribute) " fine")
                           (dmx-map/label attribute))))))

(defn- channel-cell [i v slot]
  (let [{:keys [kind label tint icon axis]} (:style slot)
        part (:part slot)
        n (inc i)
        tip (channel-tip n v slot)]
    [:div.debug-channel
     {:aria-label tip
      :title tip
      :data-kind (cond (= part :reserved) "reserved" kind (name kind))
      :data-part (some-> part name)
      :data-axis (some-> axis name)
      :style (cond-> {"--level" (level-pct v)
                      "gridRow" (+ 2 (* 2 (quot (mod i dmx-map/bank-size) dmx-map/columns)))
                      "gridColumn" (inc (mod i dmx-map/columns))}
               tint (assoc "--tint" tint)
               (= kind :hue) (assoc "--tint" (str "oklch(.72 .1 " (js/Math.round (* 360 (/ v 255))) ")")))}
     [:small n] [:strong v]
     (when (and slot (not= part :reserved))
       [:span.debug-channel-fn
        (when icon [:span.icon {:data-icon icon :aria-hidden true}])
        label (when (= part :fine) [:sup "fine"])])]))

(defn- fixture-run [{:keys [order name row column span continued? continues?]}]
  [:<>
   [:div.debug-fixture {:data-parity (if (even? order) "even" "odd")
                        :data-continued continued? :data-continues continues?
                        :aria-hidden true
                        :style {"gridRow" (str (inc (* 2 row)) " / span 2")
                                "gridColumn" (str (inc column) " / span " span)}}]
   [:span.debug-fixture-name {:data-continued continued?
                              :style {"gridRow" (inc (* 2 row))
                                      "gridColumn" (str (inc column) " / span " span)}}
    name]])

(defn- dmx-legend [styles]
  (when (seq styles)
    [:ul.debug-dmx-legend {:aria-label "Channel functions in this bank"}
     (for [{:keys [kind label tint icon]} styles]
       ^{:key (str kind label)} [:li {:data-kind (name kind) :style (when tint {"--tint" tint})}
                      (if icon [:span.icon {:data-icon icon :aria-hidden true}] [:i])
                      label])]))

(defn- dmx [debug]
  (let [universes @(rf/subscribe [:debug/universes])
        channel-bank (:bank debug 0) start (* dmx-map/bank-size channel-bank) packet (:packet debug)
        data (:bytes packet)
        bank-labels @(rf/subscribe [:debug/bank-labels])
        {:keys [slots runs legend]} @(rf/subscribe [:debug/bank-layout])]
    [:section.debug-dmx
     [:div.debug-feed-tools
      [:label "Output universe" [:select {:aria-label "Output universe" :value (str (:universe debug))
                                         :on-change #(let [v (value %)] (emit! [:debug/universe (when (seq v) (js/Number v))]))}
                                [:option {:value ""} "Select universe"]
                                (for [u universes] ^{:key u} [:option {:value (str u)} (str "Universe " u)])]]
      (when data [:span.debug-count (str "Frame " (:frame-number packet))])]
     (if data
       [:<> [:div.debug-dmx-head
             [:label.debug-bank "Channel bank" [:select {:aria-label "Channel bank" :value channel-bank :on-change #(emit! [:debug/bank (js/Number (value %))])}
                                                (for [i (range 8)] ^{:key i} [:option {:value i} (nth bank-labels i)])]]
             [dmx-legend legend]]
        [:div.debug-channels
         (for [run runs]
           ^{:key (str "f" (:row run) "-" (:column run))} [fixture-run run])
         (for [i (range start (+ start dmx-map/bank-size))]
           ^{:key i} [channel-cell i (aget data i) (nth slots (- i start))])]]
       [:p.debug-empty (cond (empty? universes) "No patched output universes."
                             (nil? (:universe debug)) "Select a universe to inspect its 512 output channels."
                             packet "This universe has no committed packet." :else "Waiting for a committed DMX packet.")])]))

(defn status-parts
  "The feed in one line beside the title, as its parts: its connection, how
  many events it holds, and (only when there are any) how many the host
  dropped before they reached this browser."
  [debug]
  (let [held (count (displayed-rows debug)) missed (or (:skipped debug) 0)]
    (cond-> [(case (:status debug) :connected "Connected" :reconnecting "Reconnecting" "Connecting")
             (str held (if (= 1 held) " event" " events") (when (:frozen debug) ", paused"))]
      (pos? missed) (conj (str missed " missed upstream")))))

(defn- status-line [debug]
  (let [[state held missed] (status-parts debug)]
    [:p.debug-status {:data-state (name (or (:status debug) :connecting))}
     [:span.debug-status__state state]
     [:span held]
     (when missed [:span.debug-gap missed])]))

(defn panel []
  (r/with-let [handle (str (random-uuid))
               _ (emit! [:debug/open handle])]
    (let [debug @(rf/subscribe [:debug/state])]
      [:section#view-debug.view.debug-view
       [:header.debug-heading [:h1 "Debug"] [status-line debug]]
       [:div.debug-tabs {:aria-label "Debug views"}
        (for [[k title] [[:events "Event feed"] [:subscribers "Subscribers"] [:dmx "DMX output"]
                         [:observation "Agent observation"]]]
          ^{:key k} [:button {:type "button" :aria-pressed (= k (:tab debug))
                              :on-click #(emit! [:debug/tab k])} title])]
       (when (:error debug) [:p.debug-gap {:role "status"} (:error debug)])
       (case (:tab debug)
         :subscribers [editor/panel]
         :dmx [dmx debug]
         :observation [observation/panel]
         [event-list debug])])
    (finally (emit! [:debug/close handle]))))
