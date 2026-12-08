(ns tolglow.studio.push-light
  "Light mode of Studio's Push panel (#1441): a Push 3 button's animation as
  colour stops on a strip, with a CSS timing function after each stop, saved
  to the show as [:settings :controllers :button-animations {:push-3 {button
  shorthand}}] plus :animation-css, which running Push 3 sessions pick up
  live. The panel's keys run the same CSS natively, at the show's tempo.

  The editor model is {:animations {button parsed-animation} :keyframes {name
  frames}} (tolglow.surface.css-animation shapes), built-in keyframes
  included; a button edited away from built-in or shared keyframes gets its
  own, named push-<button>."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.surface.css-animation :as css]
            [tolglow.studio.keyframe-editor :as keyframe-editor]
            [tolglow.studio.ui.knob :as knob]))

(def max-buttons "Palette slots 100-120 (tolglow.surface.push-3-animations/slots)." 21)

(def presets
  "[id label shorthand]: the built-in animations, then Off and Custom."
  [[:off "Off" nil]
   [:blink "Blink" "1beat linear infinite tolglow-blink"]
   [:pulse "Pulse" "2beats ease-in-out infinite tolglow-pulse"]
   [:breathe "Breathe" "4beats ease-in-out infinite tolglow-breathe"]
   [:custom "Custom" nil]])

(defn- wire-key [k] (if (keyword? k) k (keyword (str/replace (str k) #"^:" ""))))

(defn- built-in? [n] (contains? css/built-in n))

(defn own-name [button] (str "push-" (name button)))

(defn stored
  "The editor model of a show's :controllers settings."
  [controllers]
  (let [kinds (:button-animations controllers)
        by-button (when (map? kinds) (some #(get kinds %) [:push-3 "push-3"]))]
    {:animations (into {} (keep (fn [[b s]] (when (string? s) [(wire-key b) (css/parse-animation s)]))) by-button)
     :keyframes (merge css/built-in (css/parse-keyframes (str (:animation-css controllers))))}))

(defn- built-in-copy? [keyframes n] (and (built-in? n) (= (get keyframes n) (get css/built-in n))))

(defn payload
  "The :controllers settings values that store model: every button's
  shorthand (beats and bars kept, CSS defaults left out) and the keyframes
  they use, built-in ones only where the show changed them."
  [{:keys [animations keyframes]}]
  (let [used (into (sorted-set) (comp (map (comp :name val)) (remove #(built-in-copy? keyframes %))) animations)]
    {:button-animations {:push-3 (into (sorted-map) (map (fn [[b a]] [b (css/animation-css a {:musical-units? true :short? true})])) animations)}
     :animation-css (str/join "\n" (for [n used :when (seq (get keyframes n))] (css/keyframes-css n (get keyframes n))))}))

(defn frames [model button] (get-in model [:keyframes (get-in model [:animations button :name])]))

(defn preset-of
  "Which preset button's animation uses: one of presets' ids."
  [model button]
  (if-let [{n :name} (get-in model [:animations button])]
    (or (some (fn [[k _ s]] (when (and s (= n (:name (css/parse-animation s)))) k)) presets) :custom)
    :off))

(defn- used-by-others? [model button n]
  (some (fn [[b a]] (and (not= b button) (= n (:name a)))) (:animations model)))

(defn free-name
  "push-<button>, or push-<button>-2 and on when another button uses it."
  [model button]
  (let [own (own-name button)]
    (first (remove #(or (built-in? %) (used-by-others? model button %))
                   (cons own (map #(str own "-" %) (iterate inc 2)))))))

(defn- fork
  "model with button's keyframes its own: copied under a free name when they
  are built in or another button uses them too."
  [model button]
  (let [n (get-in model [:animations button :name])]
    (if (or (built-in? n) (used-by-others? model button n))
      (let [own (free-name model button)]
        (-> model (assoc-in [:keyframes own] (vec (get-in model [:keyframes n])))
            (assoc-in [:animations button :name] own)))
      model)))

(defn musical? [{:keys [duration]}] (boolean (or (:beats duration) (:bars duration))))

(defn set-preset [model button preset]
  (case preset
    :off (update model :animations dissoc button)
    :custom (if (get-in model [:animations button])
              (fork model button)
              (let [own (free-name model button)]
                (-> model
                    (assoc-in [:animations button] (css/parse-animation (str "2beats ease-in-out infinite " own)))
                    (assoc-in [:keyframes own] (get css/built-in "tolglow-pulse")))))
    (assoc-in model [:animations button]
              (css/parse-animation (some (fn [[k _ s]] (when (= k preset) s)) presets)))))

(defn set-field
  "model with one of button's animation fields (:duration :iterations
  :direction) set. A beats or bars length repeats forever: the Push counts it
  from the transport's first beat, so a finite count would be over."
  [model button k v]
  (if-let [a (get-in model [:animations button])]
    (let [a (assoc a k v)]
      (assoc-in model [:animations button] (cond-> a (musical? a) (assoc :iterations ##Inf))))
    model))

(defn sample-at
  "{prop value} button's keyframes give at progress p (0-1), whatever the
  animation's duration, direction or count."
  [animation fs p]
  (let [probe (assoc animation :duration {:ms 1000.0} :delay {:ms 0.0} :iterations 1.0 :direction :normal :fill :both)]
    (when (seq fs) (css/sample probe fs {:time-ms (* 1000.0 p)}))))

(defn color-at
  "[r g b a] shown at progress p (opacity folded into alpha), transparent
  where nothing shows."
  [animation fs p]
  (let [s (sample-at animation fs p)
        [r g b a] (or (:background-color s) (:color s) [0 0 0 0])]
    [r g b (* a (or (:opacity s) 1.0))]))

(defn led
  "The colour a Push LED shows for a sample: over black, as rgb() text."
  [[r g b a]]
  (let [byte #(js/Math.round (max 0 (min 255 (* a %))))]
    (str "rgb(" (byte r) ", " (byte g) ", " (byte b) ")")))

(defn hex [[r g b]]
  (apply str "#" (map #(.padStart (.toString (js/Math.round (max 0 (min 255 %))) 16) 2 "0") [r g b])))

(defn parse-hex [s]
  (when-let [[_ h] (re-matches #"#([0-9a-fA-F]{6})" (str s))]
    (mapv #(js/parseInt (subs h % (+ % 2)) 16) [0 2 4])))

(defn- per-mille [p] (/ (js/Math.round (* 1000 p)) 1000))

(defn- update-frames
  "model with f applied to button's keyframes, forked first only when f
  changes them."
  [model button f]
  (let [fs (vec (frames model button))
        changed (vec (f fs))]
    (if (= fs changed)
      model
      (let [m (fork model button)]
        (assoc-in m [:keyframes (get-in m [:animations button :name])] changed)))))

(defn add-stop
  "model with a stop at p (0-1) holding what shows there, splitting the
  segment it lands in (and keeping that segment's timing); unchanged when a
  stop is already within half a percent."
  [model button p]
  (let [a (get-in model [:animations button]) fs (vec (frames model button)) p (per-mille (max 0 (min 1 p)))]
    (if (or (nil? a) (empty? fs) (some #(< (js/Math.abs (- (:offset %) p)) 0.005) fs))
      model
      (let [before (last (filter #(<= (:offset %) p) fs))]
        (update-frames model button
                       (fn [fs] (sort-by :offset (conj fs (cond-> {:offset p :props (sample-at a fs p)}
                                                           (:timing before) (assoc :timing (:timing before)))))))))))

(defn stop-at [model button p] (some (fn [[i f]] (when (= p (:offset f)) i)) (map-indexed vector (frames model button))))

(defn move-stop
  "model with stop i at p, kept between its neighbours."
  [model button i p]
  (update-frames model button
                 (fn [fs] (if (< -1 i (count fs))
                            (let [lo (if (pos? i) (+ (:offset (nth fs (dec i))) 0.001) 0)
                                  hi (if (< i (dec (count fs))) (- (:offset (nth fs (inc i))) 0.001) 1)]
                              (assoc-in fs [i :offset] (per-mille (max lo (min hi p)))))
                            fs))))

(defn delete-stop [model button i]
  (update-frames model button #(if (and (> (count %) 1) (< -1 i (count %))) (into (subvec % 0 i) (subvec % (inc i))) %)))

(defn- color-prop
  "The colour property fs animate: background-color when any keyframe sets
  it (the Push reads that first), else color."
  [fs]
  (if (some #(contains? (:props %) :background-color) fs) :background-color :color))

(defn set-stop-color [model button i [r g b]]
  (update-frames model button
                 (fn [fs] (if (< -1 i (count fs))
                            (let [prop (color-prop fs)
                                  alpha (or (get-in fs [i :props prop 3]) 1)]
                              (assoc-in fs [i :props prop] [r g b alpha]))
                            fs))))

(defn set-stop-timing
  "model with the timing function from stop i to the next."
  [model button i curve]
  (update-frames model button #(if (< -1 i (count %)) (assoc-in % [i :timing] curve) %)))

(def easings
  "[id label curve] of the timing functions offered between stops."
  [[:linear "Linear" :linear]
   [:ease "Ease" (css/parse-timing "ease")]
   [:ease-in "Ease in" (css/parse-timing "ease-in")]
   [:ease-out "Ease out" (css/parse-timing "ease-out")]
   [:ease-in-out "Ease in and out" (css/parse-timing "ease-in-out")]
   [:hold "Hold" (css/parse-timing "step-end")]
   [:steps "Steps" {:type :steps :count 4 :position :jump-end}]
   [:curve "Curve" {:type :cubic-bezier :points [0.3 0 0.2 1]}]])

(defn easing-of [curve]
  (or (some (fn [[k _ c]] (when (= c curve) k)) (butlast (butlast easings)))
      (case (:type curve) :steps :steps :cubic-bezier :curve :linear)))

(defn css-text
  "button's animation as editable CSS: the shorthand, then its @keyframes."
  [model button]
  (let [{n :name :as a} (get-in model [:animations button])]
    (str "animation: " (css/animation-css a {:musical-units? true :short? true}) ";\n\n"
         (if (built-in-copy? (:keyframes model) n) (str "/* " n " is built in. */") (css/keyframes-css n (frames model button))))))

(defn apply-css-text
  "{:model m} with button's animation as text gives it, or {:error message}."
  [model button text]
  (let [[declaration shorthand] (re-find #"(?i)animation\s*:\s*([^;{}]+);?" (str text))
        ;; Without the declaration, so it isn't read as part of a rule's prelude.
        kfs (css/parse-keyframes (cond-> (str text) declaration (str/replace-first declaration "")))
        {n :name :as a} (some-> shorthand css/parse-animation)
        merged (merge (:keyframes model) kfs)]
    (cond
      (nil? a) {:error "Write the animation as \"animation: 2beats ease-in-out infinite name;\"."}
      (nil? n) {:error "Name the @keyframes the animation runs."}
      (seq (:unknown a)) {:error (str "Not understood in the animation: " (str/join " " (:unknown a)))}
      (some built-in? (keys kfs)) {:error (str (first (filter built-in? (keys kfs))) " is built in. Give your @keyframes another name.")}
      (empty? (get merged n)) {:error (str "No @keyframes " n " with any colour here or built in.")}
      (and (musical? a) (js/Number.isFinite (:iterations a)))
      {:error "A beats or bars length repeats forever (\"infinite\"): the Push counts it from the transport's first beat."}
      :else {:model (-> model (assoc-in [:animations button] a) (assoc :keyframes merged))})))

(defn- selector-safe? [button] (re-matches #"[a-z0-9-]+" (name button)))

(defn preview-css
  "CSS running each animation natively on the Push panel's keys, through the
  registered --key-color, at bpm (musical durations need a tempo). Frames at
  0% and 100% are always written, as the Push holds the end stops' colours
  there rather than the key's own."
  [model bpm beats-per-bar]
  (let [bpm (if (and (number? bpm) (pos? bpm)) bpm 120)
        beats-per-bar (if (and (number? beats-per-bar) (pos? beats-per-bar)) beats-per-bar 4)]
    (str/join "\n"
              (for [[b a] (sort-by key (:animations model))
                    :let [fs (frames model b) n (str "push-light-" (name b))
                          timings (into {} (keep (fn [f] (when (:timing f) [(:offset f) (:timing f)]))) fs)]
                    :when (and (seq fs) (selector-safe? b))]
                (str "@keyframes " n " {"
                     (apply str (for [offset (distinct (concat [0] (map :offset fs) [1]))]
                                  (str " " (* 100 offset) "% { --key-color: " (led (color-at a fs offset)) ";"
                                       (when-let [t (timings offset)] (str " animation-timing-function: " (css/timing-css t) ";")) " }")))
                     " }\n.push-mirror__key[data-button=\"" (name b) "\"] { animation: "
                     (css/animation-css (assoc a :name n :play-state :running) {:bpm bpm :beats-per-bar beats-per-bar})
                     "; }")))))

(defn strip-background
  "A linear-gradient of one cycle in hard bands, so steps keep their edges."
  [animation fs]
  (let [n 120]
    (str "linear-gradient(to right"
         (apply str (for [i (range n)]
                      (str ", " (led (color-at animation fs (/ (+ i 0.5) n))) " " (* 100 (/ i n)) "% " (* 100 (/ (inc i) n)) "%")))
         ")")))

(defn beat-ticks
  "Beat positions (0-1) inside one cycle of a musical duration, for up to 32 beats."
  [{:keys [duration]} beats-per-bar]
  (let [beats (or (:beats duration) (some-> (:bars duration) (* (or beats-per-bar 4))))]
    (when (and beats (<= 1 beats 32))
      (mapv #(/ % beats) (range 1 (js/Math.ceil beats))))))

;; ---------------------------------------------------------------------------
;; State and events
;;
;; :push-light holds :draft (an edited model), :base (the stored payload the
;; edits started from), :epoch (the show epoch they belong to) and :awaiting
;; {:payload :until} (what was just saved, shown until the show's settings
;; carry it, for a few seconds at most).

(def ^:private awaiting-ms 5000)

(defn view
  "{:model :draft? :dirty? :conflict?} for the editor state local over the
  stored model saved at show epoch, at now (ms)."
  [local saved epoch now]
  (let [{:keys [draft base awaiting]} (when (= epoch (:epoch local)) local)
        stored-payload (payload saved)
        draft-payload (some-> draft payload)
        waiting? (and awaiting (< now (:until awaiting)) (not= (:payload awaiting) stored-payload))
        shown (when (and draft (or waiting? (and (not awaiting) (not= draft-payload base)))) draft)]
    {:model (or shown saved)
     :draft? (some? shown)
     :dirty? (boolean (and shown (not awaiting) (not= draft-payload stored-payload)))
     :conflict? (boolean (and shown (not awaiting) (not= base stored-payload) (not= draft-payload stored-payload)))}))

(defn- epoch-of [db] (get-in db [:server-projection :view :epoch]))

(defn- saved-model [db] (stored (get-in db [:show :settings :controllers])))

(defn- view-of [db] (view (:push-light db) (saved-model db) (epoch-of db) (js/Date.now)))

(defn model [db] (:model (view-of db)))

(defn- set-draft
  "db with m as the edited model. Edits continue from the base the shown
  draft started on, or from what is stored; an edit back to it drops the draft."
  [db m]
  (let [{:keys [draft?]} (view-of db)
        base (if draft? (get-in db [:push-light :base]) (payload (saved-model db)))]
    (update db :push-light
            (fn [s] (let [s (dissoc s :css :error :awaiting)]
                      (if (= (payload m) base)
                        (dissoc s :draft :base)
                        (assoc s :draft m :base base :epoch (epoch-of db))))))))

(rf/reg-sub ::controllers (fn [db _] (get-in db [:show :settings :controllers])))

(rf/reg-sub ::local (fn [db _] (:push-light db)))

(rf/reg-sub ::epoch (fn [db _] (epoch-of db)))

;; Derived from the slices, so the stored CSS is parsed only when it changes.
(rf/reg-sub ::stored :<- [::controllers] (fn [controllers _] (stored controllers)))

(rf/reg-sub ::state
  :<- [::local] :<- [::stored] :<- [::epoch]
  (fn [[local saved epoch] _] (merge local (view local saved epoch (js/Date.now)))))

(rf/reg-sub ::tempo (fn [db _] [(get-in db [:show :transport :bpm]) (get-in db [:show :transport :meter :beats-per-bar])]))

(rf/reg-event-db ::mode (fn [db [_ mode]] (assoc-in db [:push-light :mode] mode)))

(rf/reg-event-db ::select
  (fn [db [_ button]] (update db :push-light assoc :selected button :stop 0 :css nil :error nil)))

(rf/reg-event-db ::stop (fn [db [_ i]] (assoc-in db [:push-light :stop] i)))

(rf/reg-event-db ::view (fn [db [_ view]] (update db :push-light assoc :view view :css nil :error nil)))

(rf/reg-event-db ::edit
  ;; f is one of this namespace's model fns; its first arguments are the model and the button.
  (fn [db [_ f & args]]
    (let [m (model db) changed (apply f m (get-in db [:push-light :selected]) args)]
      (if (= m changed) db (set-draft db changed)))))

(rf/reg-event-db ::add-stop
  (fn [db [_ p]]
    (let [button (get-in db [:push-light :selected])
          m (add-stop (model db) button p)]
      (-> (set-draft db m)
          (assoc-in [:push-light :stop] (or (stop-at m button (per-mille (max 0 (min 1 p)))) (get-in db [:push-light :stop])))))))

(rf/reg-event-db ::add-stop-after
  ;; Half way from the picked stop to the next (or to the end).
  (fn [db _]
    (let [{:keys [selected stop]} (:push-light db)
          fs (frames (model db) selected)
          from (:offset (nth fs (or stop 0) {:offset 0}))
          to (:offset (get fs (inc (or stop 0)) {:offset 1}))]
      (rf/dispatch [::add-stop (/ (+ from to) 2)])
      db)))

(rf/reg-event-db ::delete-stop
  (fn [db [_ i]]
    (let [m (delete-stop (model db) (get-in db [:push-light :selected]) i)]
      (-> (set-draft db m) (assoc-in [:push-light :stop] (max 0 (dec i)))))))

(rf/reg-event-db ::css (fn [db [_ text]] (assoc-in db [:push-light :css] text)))

(rf/reg-event-db ::apply-css
  (fn [db _]
    (let [{:keys [selected css]} (:push-light db)]
      (if (nil? css)
        db
        (let [{m :model error :error} (apply-css-text (model db) selected css)]
          (if error
            (assoc-in db [:push-light :error] error)
            (-> (set-draft db m) (assoc-in [:push-light :stop] 0))))))))

(rf/reg-event-db ::revert (fn [db _] (update db :push-light dissoc :draft :base :awaiting :css :error)))

(rf/reg-event-fx ::save
  (fn [{:keys [db]} _]
    (let [{m :model :keys [conflict?]} (view-of db)
          {:keys [runtime-id epoch]} (get-in db [:server-projection :view])]
      (cond
        conflict? {:db (assoc-in db [:push-light :error] "The show's stored lights changed since you started editing. Revert to load them, then edit again.")}
        (> (count (:animations m)) max-buttons)
        {:db (assoc-in db [:push-light :error] (str "At most " max-buttons " buttons can animate at once."))}
        :else
        {:db (update db :push-light assoc :pending? true :error nil)
         :fx [[:studio/http {:path "/api/settings" :typed? true
                             :body {:scope :controllers :values (payload m) :expected-epoch epoch :runtime-id runtime-id}
                             :timeout-ms 6000 :on-success [::saved (payload m)] :on-failure [::failed]}]]}))))

(rf/reg-event-db ::saved
  (fn [db [_ saved _ack]]
    ;; The draft stays shown until the show's settings carry what was saved,
    ;; unless it was edited again meanwhile.
    (update db :push-light (fn [s] (cond-> (dissoc s :pending?)
                                     (= saved (some-> (:draft s) payload))
                                     (assoc :awaiting {:payload saved :until (+ (js/Date.now) awaiting-ms)} :base saved))))))

(rf/reg-event-db ::failed (fn [db [_ error]] (update db :push-light assoc :pending? false :error (str error))))

;; ---------------------------------------------------------------------------
;; Views

(defn- pct [p] (str (* 100 p) "%"))

(defn- strip-p
  "Where client-x falls on the strip el, to the whole percent (the number
  field takes finer positions)."
  [el client-x]
  (let [rect (.getBoundingClientRect el)]
    (/ (js/Math.round (* 100 (max 0 (min 1 (/ (- client-x (.-left rect)) (max 1 (.-width rect))))))) 100)))

(def ^:private drag-threshold-rem
  "How far a press must travel before it moves a stop, so a click only picks it."
  0.3)

(defn- rem->px [n] (* n (js/parseFloat (.-fontSize (js/getComputedStyle (.-documentElement js/document))))))

(defn- focus-picked-stop!
  "After the stops re-render (Delete moves the pick), keep focus on the picked one."
  []
  (r/after-render #(some-> (.querySelector js/document ".push-light__stop--selected") (.focus))))

(defn- strip [button a fs selected-stop beats-per-bar]
  (r/with-let [drag (atom nil)]
    [:div.push-light__strip-wrap
     [:div.push-light__stops
      (doall
       (for [[i {:keys [offset]}] (map-indexed vector fs)
             :let [c (color-at a fs offset)]]
         ^{:key i}
         [:button.push-light__stop
          {:type "button" :style {:left (pct offset) "--stop-color" (led c)}
           :class (when (= i selected-stop) "push-light__stop--selected")
           :aria-pressed (= i selected-stop)
           :aria-label (str "Stop at " (js/Math.round (* 100 offset)) " percent, " (hex c)
                            ". Arrow keys move it, Delete removes it, Plus adds one after it.")
           :on-pointer-down (fn [e]
                              (.preventDefault e)
                              (.focus (.-currentTarget e))
                              (rf/dispatch [::stop i])
                              (.setPointerCapture (.-currentTarget e) (.-pointerId e))
                              (reset! drag {:i i :pointer (.-pointerId e) :x (.-clientX e) :moving? false}))
           :on-pointer-move (fn [e]
                              (when-let [{:keys [pointer x moving?]} @drag]
                                (when (and (= (.-pointerId e) pointer)
                                           (or moving? (> (js/Math.abs (- (.-clientX e) x)) (rem->px drag-threshold-rem))))
                                  (swap! drag assoc :moving? true)
                                  (let [el (.querySelector (.closest (.-currentTarget e) ".push-light__strip-wrap") ".push-light__strip")]
                                    (rf/dispatch-sync [::edit move-stop i (strip-p el (.-clientX e))])))))
           :on-pointer-up #(reset! drag nil)
           :on-pointer-cancel #(reset! drag nil)
           :on-key-down (fn [e]
                          (let [step (if (.-shiftKey e) 0.1 0.01)]
                            (case (.-key e)
                              "ArrowLeft" (do (.preventDefault e) (rf/dispatch [::edit move-stop i (- offset step)]))
                              "ArrowRight" (do (.preventDefault e) (rf/dispatch [::edit move-stop i (+ offset step)]))
                              ("Delete" "Backspace") (do (.preventDefault e) (rf/dispatch-sync [::delete-stop i]) (focus-picked-stop!))
                              ("+" "Insert") (do (.preventDefault e) (rf/dispatch [::add-stop-after]))
                              nil)))}]))]
     [:div.push-light__strip
      {:style {:background (strip-background a fs)}
       :role "img"
       :aria-label (str "One cycle of the " (name button) " light. Click to add a stop.")
       :on-click (fn [e] (rf/dispatch [::add-stop (strip-p (.-currentTarget e) (.-clientX e))]))}
      (for [t (beat-ticks a beats-per-bar)] ^{:key t} [:span.push-light__tick {:style {:left (pct t)}}])]]))

(def ^:private units [[:beats "beats" [0.25 0.5 1 2 3 4 6 8 16 32]] [:bars "bars" [1 2 4 8]] [:ms "ms" [100 250 500 1000 2000 4000 8000]]])

(defn- duration [a]
  (let [[unit amount] (or (some (fn [[k]] (when-let [v (get-in a [:duration k])] [k v])) units) [:ms 0])]
    [:div.push-light__duration
     [:label.push-light__field [:span "Length"]
      [knob/<step-knob> {:value amount :unit (if (= :ms unit) "ms" (name unit)) :positive? true
                         :steps (some (fn [[k _ steps]] (when (= k unit) steps)) units)
                         :label "Length of one cycle" :entry-label "Length value"
                         :on-change (fn [n _] (when (and (js/Number.isFinite n) (pos? n))
                                                (rf/dispatch [::edit set-field :duration {unit n}])))}]]
     [:label.push-light__field [:span "Unit"]
      [:select {:value (name unit)
                :on-change (fn [e] (let [k (keyword (.. e -target -value))]
                                     (rf/dispatch [::edit set-field :duration {k (if (= :ms k) 1000 (if (= :bars k) 1 2))}])))}
       (for [[k label] units] ^{:key k} [:option {:value (name k)} label])]]]))

(defn- timing-row [a]
  [:div.push-light__row
   [duration a]
   (let [n (:iterations a)
         current (if (js/Number.isFinite n) (str n) "infinite")
         ;; A beats or bars length repeats forever (set-field); other counts read as they are.
         options (if (musical? a) ["infinite"] (distinct (concat ["infinite" "1" "2" "3" "4" "8"] [current])))]
     [:label.push-light__field [:span "Repeat"]
      [:select {:value current :disabled (musical? a)
                :title (when (musical? a) "A beats or bars length repeats forever on the Push.")
                :on-change (fn [e] (let [v (.. e -target -value)]
                                     (rf/dispatch [::edit set-field :iterations (if (= v "infinite") ##Inf (js/Number v))])))}
       (for [v options]
         ^{:key v} [:option {:value v} (if (= v "infinite") "Forever" (str v (if (= v "1") " time" " times")))])]])
   [:label.push-light__field [:span "Direction"]
    [:select {:value (name (:direction a :normal))
              :on-change #(rf/dispatch [::edit set-field :direction (keyword (.. % -target -value))])}
     (for [[k label] [[:normal "Forward"] [:reverse "Backward"] [:alternate "Back and forth"] [:alternate-reverse "Forth and back"]]]
       ^{:key k} [:option {:value (name k)} label])]]])

(defn- committed-number
  "A number field that applies its value on Enter or leaving it, so typing
  passes through values the model would clamp or refuse. key it by what it
  shows so outside changes replace it."
  [attrs value apply!]
  [:input.push-light__number
   (merge attrs {:type "number" :default-value value
                 :on-blur #(let [n (js/Number (.. % -target -value))]
                             (if (js/Number.isFinite n) (apply! n) (set! (.. % -target -value) value)))
                 :on-key-down #(when (= "Enter" (.-key %)) (.blur (.-target %)))})])

(defn- stop-inspector [button a fs i]
  (let [{:keys [offset timing]} (nth fs i)
        last? (= i (dec (count fs)))
        curve (or timing (:timing a))
        kind (easing-of curve)]
    [:div.push-light__inspector
     [:div.push-light__row
      [:label.push-light__field [:span "Colour"]
       [:input {:type "color" :value (hex (color-at a fs offset))
                :on-change #(when-let [rgb (parse-hex (.. % -target -value))] (rf/dispatch [::edit set-stop-color i rgb]))}]]
      [:label.push-light__field [:span "At"]
       (let [shown (/ (js/Math.round (* 1000 offset)) 10)]
         ^{:key [button i shown]}
         [committed-number {:aria-label "At, percent" :min 0 :max 100 :step 0.1} shown
          #(rf/dispatch [::edit move-stop i (/ % 100)])])
       [:span.push-light__unit "%"]]
      (when-not last?
        [:label.push-light__field [:span "Then"]
         [:select {:aria-label "Then, the timing to the next stop" :value (name kind)
                   :on-change #(let [k (keyword (.. % -target -value))]
                                 (rf/dispatch [::edit set-stop-timing i (some (fn [[id _ c]] (when (= id k) c)) easings)]))}
          (for [[k label] easings] ^{:key k} [:option {:value (name k)} label])]])
      (when (and (not last?) (= :steps kind))
        [:label.push-light__field [:span "Steps"]
         ;; From 2: one step is Hold.
         ^{:key [button i (:count curve)]}
         [committed-number {:aria-label "Steps" :min 2 :max 64 :step 1} (:count curve)
          #(when (and (js/Number.isInteger %) (<= 2 % 64)) (rf/dispatch [::edit set-stop-timing i (assoc curve :count %)]))]])
      [:div.button-group {:role "group" :aria-label "Stops"}
       [:button.button {:type "button" :data-icon "plus" :on-click #(rf/dispatch [::add-stop-after])} "Add stop"]
       [:button.button {:type "button" :data-icon "trash-2" :disabled (= 1 (count fs))
                        :on-click #(rf/dispatch [::delete-stop i])} "Remove stop"]]]
     (when (and (not last?) (= :curve kind))
       [:div.push-light__curve [keyframe-editor/chart curve #(rf/dispatch [::edit set-stop-timing i %])]])]))

(defn editor
  "The editor for the selected button, under the Push panel's keys."
  [label-of]
  (let [{:keys [selected stop view css error pending? dirty? conflict?] m :model} @(rf/subscribe [::state])
        [_ beats-per-bar] @(rf/subscribe [::tempo])
        a (get-in m [:animations selected])
        fs (frames m selected)
        preset (preset-of m selected)
        stop (min (or stop 0) (max 0 (dec (count fs))))
        animated (count (:animations m))]
    [:section.push-light {:aria-label "Button light"}
     (if-not selected
       [:p.small.muted "Pick a button above to edit its light."]
       [:<>
        [:div.push-light__head
         [:h3.push-light__title (label-of selected)]
         [:div.button-group {:role "group" :aria-label "Light preset"}
          (for [[k label] presets]
            ^{:key k} [:button.button {:type "button" :aria-pressed (= k preset) :class (when (= k preset) "is-selected")
                                :on-click #(rf/dispatch [::edit set-preset k])} label])]
         [:span.small.muted.push-light__count (str animated " of " max-buttons " buttons animated")]]
        (when a
          [:<>
           (if (= :css view)
             [:div.push-light__css
              [:textarea {:aria-label "Light as CSS" :spell-check false :rows 8
                          :value (or css (css-text m selected))
                          :on-change #(rf/dispatch [::css (.. % -target -value)])
                          :on-blur #(rf/dispatch [::apply-css])}]]
             [:<>
              [strip selected a fs stop beats-per-bar]
              (when (seq fs) [stop-inspector selected a fs stop])
              [timing-row a]])])
        (when conflict? [:p.push-light__error {:role "status"} "The show's stored lights changed since you started. Revert to load them."])
        (when error [:p.push-light__error {:role "alert"} error])
        [:div.push-light__foot
         [:div.button-group {:role "group" :aria-label "Editor view"}
          (for [[k label icon] [[:strip "Stops" "sliders-horizontal"] [:css "CSS" "square-terminal"]]]
            ^{:key k} [:button.button {:type "button" :data-icon icon :aria-pressed (= k (or view :strip))
                                :class (when (= k (or view :strip)) "is-selected") :disabled (nil? a)
                                :on-click #(rf/dispatch [::view k])} label])]
         [:span.push-light__spacer]
         [:button.text-button {:type "button" :data-icon "undo-2" :disabled (or pending? (not dirty?))
                               :on-click #(rf/dispatch [::revert])} "Revert"]
         ;; The primary action once there is something to save.
         [:button.push-light__save {:type "button" :data-icon "save" :disabled (or pending? (not dirty?))
                                    :class (if dirty? "button primary" "text-button")
                                                :on-click #(rf/dispatch [::save])}
          (if pending? "Saving…" "Save to show")]]])]))

(defn mode-switch
  "Bind (a key opens the palette) or Light (a key opens the light editor)."
  []
  (let [mode (or (:mode @(rf/subscribe [::state])) :bind)]
    [:div.button-group.push-light__mode {:role "group" :aria-label "What clicking a key does"}
     (for [[k label icon] [[:bind "Bind" "link"] [:light "Light" "sun-dim"]]]
       ^{:key k} [:button.button {:type "button" :data-icon icon :aria-pressed (= k mode) :class (when (= k mode) "is-selected")
                           :on-click #(rf/dispatch [::mode k])} label])]))

(defn preview-style
  "A <style> running every animation natively on the panel's keys."
  []
  (let [{m :model} @(rf/subscribe [::state])
        [bpm beats-per-bar] @(rf/subscribe [::tempo])
        text (preview-css m bpm beats-per-bar)]
    ;; As a text child: React 19 leaves a style's dangerouslySetInnerHTML empty.
    (when (seq text) [:style text])))
