(ns tolglow.studio.knob-candidates
  "Suggest a knob: generated knob candidates (#667) as a draft card in the
  Multi-params panel. Reads the shared :knob-candidates projection and sends the same
  :knob-candidate/* owner commands as the REPL and agents: generate, reroll,
  sweep in the Room, edit, keep or discard. Studio asks for nothing but an
  optional character; cues, seed and types are REPL and agent options.
  See docs/generated-knobs.md."
  (:require [afterglow.render.easing :as easing]
            [clojure.string :as str]
            [re-frame.core :as rf]
            [tolglow.studio.events :as events]
            [tolglow.studio.knobs :as knobs]))

(def ^:private ui-path [:ui :knob-candidates])

(defn generate-fields
  "Fields for :knob-candidate/generate. Studio only picks a character (or
  none, so the track feel picks one): cues, seed and destination types stay
  REPL and agent options (docs/generated-knobs.md)."
  [character]
  (cond-> {} (seq character) (assoc :character character)))

(defn- number-text [x]
  (cond (and (number? x) (integer? x)) (str x)
        (number? x) (let [s (.toFixed (js/Number x) 3)] (str/replace s #"\.?0+$" ""))
        :else (str x)))

(defn- ratio-text [x]
  (if (and (number? x) (not (integer? x)))
    ;; Transit carries exact ratios as numbers; show the common musical fractions.
    (or (some (fn [[n d]] (when (< (js/Math.abs (- x (/ n d))) 1e-9) (str n "/" d)))
              (for [d [2 3 4 6 8] n [1 2 3 4 6 8]] [n d]))
        (number-text x))
    (number-text x)))

(defn range-text
  "Readable [from → to] for a link range in the order the knob sweeps it."
  [{:keys [range direction quantize]}]
  (let [[a b] (if (= "down" (events/wire-id (or direction "up"))) (reverse range) range)
        show (if (and quantize (not (:step quantize))) ratio-text number-text)]
    (if (every? number? [a b])
      (str (show a) " → " (show b))
      (str (knobs/value-text a) " → " (knobs/value-text b)))))

(defn- colour? [x] (and (vector? x) (= 3 (count x)) (every? number? x)))

(defn- css-colour [[r g b]]
  (let [channel #(js/Math.round (* 255 (js/Math.pow (max 0 (min 1 %)) (/ 1 2.2))))]
    (str "rgb(" (channel r) "," (channel g) "," (channel b) ")")))

;; Events

(defn- send [db op fields]
  (let [[effect request] (events/command db op fields nil nil)]
    {:db (update-in db ui-path dissoc :error)
     :fx [[effect (assoc request :on-failure [::failed])]]}))

(rf/reg-event-db ::failed (fn [db [_ message]] (assoc-in db (conj ui-path :error) (str message))))

(rf/reg-event-db ::edit (fn [db [_ path value]] (assoc-in db (into ui-path path) value)))

(defn candidate-link-target
  "The typed picker's target for the candidate: :knob-candidate/link adds the
  link, and the sweep then auditions it in the Room with the rest."
  [candidate]
  (let [ids (set (map (comp events/wire-id :id) (:links candidate)))]
    {:form-key "candidate" :op :knob-candidate/link :fields {}
     :link-id (first (remove ids (map #(str "picked-" %) (iterate inc 1))))
     :error-path (conj ui-path :error) :on-failure [::failed]}))

(rf/reg-event-fx ::generate
  (fn [{:keys [db]} [_ character]]
    (send (update-in db ui-path dissoc :name :audition :acked-revision) :knob-candidate/generate (generate-fields character))))

(rf/reg-event-fx ::repeat
  (fn [{:keys [db]} [_ knob-id]]
    (send (update-in db ui-path dissoc :name :audition :acked-revision) :knob-candidate/generate {:from-knob knob-id})))

(rf/reg-event-fx ::reroll
  (fn [{:keys [db]} _] (send (update-in db ui-path dissoc :name) :knob-candidate/reroll {})))

(rf/reg-event-fx ::discard
  (fn [{:keys [db]} _] (send (update-in db ui-path dissoc :name :audition :acked-revision) :knob-candidate/discard {})))

(rf/reg-event-fx ::unlink
  (fn [{:keys [db]} [_ link-id]] (send db :knob-candidate/unlink {:link-id link-id})))

(rf/reg-event-fx ::keep
  (fn [{:keys [db]} [_ candidate value]]
    (let [name (str/trim (str (get-in db (conj ui-path :name) (:name candidate))))]
      (send (update-in db ui-path dissoc :name :audition :acked-revision) :knob-candidate/keep
            (cond-> {:value value} (seq name) (assoc :name name))))))

;; Sweeping: at most one audition is in flight. Moves made meanwhile collapse
;; into the newest value, sent when the receipt arrives, so the Room ends on
;; the last position.

(defn- send-audition [db value]
  (let [[effect request] (events/command db :knob-candidate/audition {:value value} [::audition-acked value] nil)]
    {:db (-> db (update-in ui-path dissoc :error) (assoc-in (conj ui-path :in-flight) value))
     :fx [[effect (assoc request :on-failure [::audition-failed value])]]}))

(defn- after-audition [db sent]
  (let [db (update-in db ui-path dissoc :in-flight)
        latest (get-in db (conj ui-path :audition))]
    (if (and (number? latest) (not= latest sent)) (send-audition db latest) {:db db})))

(rf/reg-event-fx ::audition
  (fn [{:keys [db]} [_ value]]
    (when (and (number? value) (<= 0 value 1))
      (let [db (assoc-in db (conj ui-path :audition) value)]
        (if (contains? (get-in db ui-path) :in-flight) {:db db} (send-audition db value))))))

(rf/reg-event-fx ::audition-acked
  (fn [{:keys [db]} [_ value ack]]
    (after-audition (cond-> db
                      (= value (get-in db (conj ui-path :audition)))
                      (assoc-in (conj ui-path :acked-revision) (:draft-revision ack)))
                    value)))

(defn sweep-value
  "The sweep position to show: the local move until a snapshot carries the Room
  draft revision its receipt reported, then the shared audition value, which
  may come from the REPL or an agent."
  [db projection]
  (let [{:keys [audition acked-revision] :as ui} (get-in db ui-path)
        server (:audition projection)]
    (cond
      (and (number? audition)
           (or (contains? ui :in-flight) (nil? acked-revision) (nil? server)
               (< (:draft-revision server -1) acked-revision)))
      audition
      server (:value server)
      :else (get-in projection [:candidate :value] 0.5))))

(rf/reg-event-fx ::audition-failed
  (fn [{:keys [db]} [_ value message]]
    (update (after-audition db value) :db assoc-in (conj ui-path :error) (str message))))

;; Shape glyph: what turning the knob does to one destination, drawn
;; against the destination's bounds, so a link that uses a sliver of its range
;; looks flat and one that sweeps it all looks steep.

(defn- clamp01 [x] (min 1 (max 0 x)))

(defn- schema-type [link] (some-> (get-in link [:schema :type]) events/wire-id))

(defn- level-count
  "How many distinct steps a stepped link has, or nil when it moves smoothly.
  The projection's :steps is the server's own count; the rest covers a link
  without one."
  [{:keys [quantize range schema steps] :as link}]
  (let [[a b] range
        type (schema-type link)
        values (mapv events/wire-id (or (:values schema) (:options schema)))]
    (cond
      (and (number? steps) (> steps 1)) steps
      (= "boolean" type) 2
      (= "enum" type) (let [[i j] (map #(.indexOf values (events/wire-id %)) [a b])]
                        (when (and (>= i 0) (>= j 0)) (inc (js/Math.abs (- j i)))))
      (and (or (= "integer" type) (= "integer" (some-> quantize events/wire-id))) (every? number? [a b]))
      (inc (js/Math.round (js/Math.abs (- b a))))
      (and (map? quantize) (number? (:step quantize)) (pos? (:step quantize)) (every? number? [a b]))
      (inc (js/Math.round (/ (js/Math.abs (- b a)) (:step quantize))))
      :else nil)))

(defn- curve-spec
  "The link's curve as easing/sample takes it: a keyword, or a map whose
  :type is one."
  [{:keys [curve]}]
  (cond (map? curve) (update curve :type #(keyword (events/wire-id %)))
        curve (keyword (events/wire-id curve))
        :else :linear))

(defn link-position
  "0–1 along the link's range at knob value x: its input window, curve,
  steps and direction, as knobs/shaped and knobs/link-step resolve it."
  [link x]
  (let [[i0 i1] (map js/Number (or (:input link) [0 1]))
        t (cond (<= x i0) 0 (>= x i1) 1 :else (/ (- x i0) (- i1 i0)))
        c (clamp01 (try (easing/sample (curve-spec link) t) (catch :default _ t)))
        n (level-count link)
        c (if (and n (> n 1)) (/ (max 0 (min (dec n) (js/Math.floor (+ (* c n) 1e-9)))) (dec n)) c)]
    (if (= "down" (events/wire-id (or (:direction link) "up"))) (- 1 c) c)))

(defn- musical-time?
  "Periods read better on a log scale: 1/4 to 4 beats is a wide range."
  [schema]
  (or (= "beat-ratio" (some-> (:semantic/type schema) events/wire-id))
      (contains? #{"beats" "bars"} (some-> (:unit schema) events/wire-id))))

(defn- normalise
  "x in the destination's bounds, 0–1, or nil when the bounds are unknown."
  [schema x]
  (let [[lo hi] (:bounds schema)]
    (when (and (every? number? [x lo hi]) (> hi lo))
      (clamp01 (if (and (musical-time? schema) (pos? lo) (pos? x))
                 (/ (js/Math.log (/ x lo)) (js/Math.log (/ hi lo)))
                 (/ (- x lo) (- hi lo)))))))

(defn- bounds-span
  "Where the link's range sits in its destination's bounds, as [from to] in
  0–1, or [0 1] when the bounds are unknown or not numbers."
  [{:keys [range schema]}]
  (let [[a b] range
        span [(normalise schema a) (normalise schema b)]]
    (if (every? some? span) span [0 1])))

(defn glyph-points
  "[x y] pairs in 0–1 (y up) tracing the link from knob 0 to knob 1."
  [link samples]
  (let [[from to] (bounds-span link)]
    (mapv (fn [k] (let [x (/ k (dec samples))]
                    [x (+ from (* (- to from) (link-position link x)))]))
          (range samples))))

(def ^:private glyph-w 64)

(def ^:private glyph-h 20)

(defn- glyph-xy [[x y]] [(* x glyph-w) (- glyph-h 2 (* y (- glyph-h 4)))])

(defn- colour-link? [link]
  (if-let [type (schema-type link)] (= "color" type) (every? colour? (:range link))))

(defn- mix [a b t] (mapv #(+ %1 (* t (- %2 %1))) a b))

(defn- shape-glyph [link sweep]
  (if (and (colour-link? link) (every? colour? (:range link)))
    ;; Stops sampled through window, curve, steps and direction, so the colour
    ;; under the tick is the one the link writes there.
    (let [[a b] (:range link)
          stops (for [k (range 9) :let [x (/ k 8)]]
                  (str (css-colour (mix a b (link-position link x))) " " (* 100 x) "%"))]
      [:span.suggestion-glyph.suggestion-glyph--colour
       {:aria-hidden true :style {:background (str "linear-gradient(90deg," (str/join "," stops) ")")
                                  "--sweep" (str (* 100 sweep) "%")}}
       [:span.suggestion-glyph__tick]])
    (let [points (glyph-points link 65)
          [from to] (bounds-span link)
          ;; The dot sits on the value the server resolved, when it is a number.
          resolved (get-in link [:resolved :value])
          y-at (or (when (number? resolved) (normalise (:schema link) resolved))
                   (+ from (* (- to from) (link-position link sweep))))
          [mx my] (glyph-xy [sweep y-at])]
      [:svg.suggestion-glyph {:aria-hidden true :viewBox (str "0 0 " glyph-w " " glyph-h) :preserveAspectRatio "none"}
       [:line.suggestion-glyph__floor {:x1 0 :y1 (- glyph-h 2) :x2 glyph-w :y2 (- glyph-h 2)}]
       [:polyline {:points (str/join " " (map #(str/join "," (map (fn [v] (.toFixed v 2)) (glyph-xy %))) points))}]
       [:line.suggestion-glyph__sweep {:x1 mx :y1 0 :x2 mx :y2 glyph-h}]
       [:circle {:cx mx :cy my :r 1.6}]])))

;; Views

(defn- input-value [event] (.. event -target -value))

(defn- focus-suggest!
  "Focus + Multi-param after the focused card goes away, so keyboard focus is
  not dropped on the page body."
  []
  (js/requestAnimationFrame #(some-> (js/document.querySelector ".suggest-actions > .button") (.focus))))

(defn- link-row [candidate link explain sweep connected? open?]
  (let [id (events/wire-id (:id link))
        detail-id (str "suggestion-link-" (:id candidate) "-" id)
        why (some #(when (= id (events/wire-id (:link-id %))) %) explain)
        details (remove nil? [(range-text link)
                              (some-> (:curve link) (#(if (map? %) (:type %) %)) events/wire-id)
                              (knobs/envelope-text link)
                              (when (not= [0 1] (mapv js/Number (:input link)))
                                (str "knob " (str/join "–" (map number-text (:input link)))))])
        {:keys [text value]} (:resolved link)]
    ;; A disclosure: hover previews the detail (Joen asked for expand on
    ;; hover), the button opens it for keyboard, touch and screen readers.
    [:li.suggestion-link {:data-link-id id :data-status (events/wire-id (:status link)) :data-open open?}
     [:button.suggestion-link__summary {:type "button" :aria-expanded open? :aria-controls detail-id
                                        :title (:label link)
                                        :on-click #(rf/dispatch [::edit [:open id] (not open?)])}
      [:span.suggestion-link__label (:label link)]
      [shape-glyph link sweep]
      [:output.suggestion-link__value {:aria-label (str "at the sweep position " text)}
       (if (and (colour-link? link) (colour? value))
         ;; The glyph already shows the colour range; three channel numbers
         ;; only crowd the row.
         [:span.suggestion-link__swatch {:style {:background (css-colour value)}}]
         (or (not-empty text) "—"))]]
     [:div.suggestion-link__detail {:id detail-id}
      (for [[i d] (map-indexed vector details)] ^{:key i} [:span d])
      (when why
        [:span.suggestion-link__why (:why why)
         (when-let [partner (:correlation why)] [:span.suggestion-link__pair (str " with " partner)])])
      [:button.text-button {:data-icon "x" :type "button" :disabled (or (not connected?) (<= (count (:links candidate)) 2))
                            :aria-label (str "Drop " (:label link) " from the suggestion")
                            :title "Drop from the suggestion"
                            :on-click #(rf/dispatch [::unlink (:id link)])}]]]))

(defn- insufficient-view [{:keys [message excluded]}]
  [:div.suggestion-empty {:role "status"}
   [:p message]
   (when (seq excluded)
     [:details
      [:summary (str "Why " (count excluded) " parameters were left out")]
      [:ul
       (for [{:keys [label message reason]} (take 24 excluded)]
         ^{:key (str label (events/wire-id reason))}
         [:li [:span label] [:span.small.muted (str " " message)]])]])
   [:button.text-button {:data-icon "x" :type "button" :on-click #(do (rf/dispatch [::discard]) (focus-suggest!))} "Dismiss"]])

(defn- draft-card [db {:keys [candidate audition]} connected?]
  (let [ui (get-in db ui-path)
        value (sweep-value db {:audition audition :candidate candidate})
        name (get ui :name (:name candidate))]
    [:article.suggestion {:data-candidate-id (:id candidate)
                          :aria-label "Suggested multi-param"
                          :data-auditioning (boolean audition)}
     [:header.suggestion__head
      [:input.suggestion__name {:type "text" :aria-label "Suggested multi-param name" :value (or name "")
                                :on-change #(rf/dispatch [::edit [:name] (input-value %)])}]
      [:span.suggestion__meta {:title (str "Seed " (:seed candidate) ", score " (number-text (get-in candidate [:score :total])))}
       (str (:character-name candidate)
            (when (:edited? candidate) ", edited")
            (when (:repeated? candidate) ", no new mapping found"))]
      [:div.button-group
       [:button.button.primary {:data-icon "check" :type "button" :disabled (not connected?)
                                :on-click #(do (rf/dispatch [::keep candidate value]) (focus-suggest!))} "Keep"]
       [:button.button {:data-icon "shuffle" :type "button" :disabled (not connected?)
                        :title "Another suggestion" :aria-label "Reroll"
                        :on-click #(rf/dispatch [::reroll])}]
       [:button.button {:data-icon "x" :type "button" :disabled (not connected?)
                        :title "Discard the suggestion" :aria-label "Discard"
                        :on-click #(do (rf/dispatch [::discard]) (focus-suggest!))}]]]
     [:input.knob-slider.suggestion__sweep
      {:type "range" :min 0 :max 1 :step 0.01 :value value :disabled (not connected?)
       :aria-label "Sweep the suggestion in the Room"
       :title (if audition "The Room shows this suggestion. Live output is unchanged until you keep it."
                  "Sweep to see the suggestion in the Room. Live output is unchanged.")
       :on-change #(rf/dispatch [::audition (js/parseFloat (input-value %))])}]
     [:ul.suggestion__links
      (for [link (:links candidate)]
        ^{:key (events/wire-id (:id link))}
        [link-row candidate link (:explain candidate) value connected? (true? (get-in ui [:open (events/wire-id (:id link))]))])]
     [knobs/add-link-form db (candidate-link-target candidate) connected? "Add a destination"]]))

(def ^:private character-icons {"energy" "zap" "colour" "palette" "motion" "move"})

(defn actions
  "+ Multi-param buttons for the Multi-params panel header: one click
  generates a draft from the running cues, with the track feel's character or
  a chosen one. With nothing running they stay focusable (aria-disabled) and
  say why when pressed, which a title alone can't do on touch."
  [db]
  (let [projection (get-in db [:show :knob-candidates])
        connected? (get-in db [:connection :connected?])
        ;; The server counts every running launch, cue or not.
        running? (some #(= "running" (events/wire-id (:phase % "running"))) (get-in db [:show :instances]))
        why (when-not running? "Start a cue first: suggestions come from running cues.")
        press (fn [character] #(if why
                                  (rf/dispatch [::edit [:error] why])
                                  (rf/dispatch [::generate character])))]
    [:div.button-group.suggest-actions {:role "group" :aria-label "Suggest a multi-param"}
     ;; Primary until a suggestion is open; then Keep is the one primary action.
     [:button {:class ["button" (when-not (:status projection) "primary")]
               :data-icon "plus" :type "button" :disabled (not connected?) :aria-disabled (boolean why)
               :title (or why "Suggest a multi-param from the running cues")
               :on-click (press nil)} "Multi-param"]
     (for [{:keys [id name]} (:characters projection)
           :let [id (events/wire-id id)]]
       ^{:key id}
       [:button.button {:data-icon (character-icons id "sparkles") :type "button"
                        :disabled (not connected?) :aria-disabled (boolean why)
                        :title (or why (str "Suggest a " (str/lower-case name) " multi-param"))
                        :aria-label (str "Suggest " name)
                        :on-click (press id)}])]))

(defn draft
  "The suggested multi-param, at the top of the Multi-params list, or why none could
  be made. Nothing when there is no suggestion."
  [db]
  (let [projection (get-in db [:show :knob-candidates])
        connected? (get-in db [:connection :connected?])
        error (get-in db (conj ui-path :error))]
    [:<>
     (case (some-> (:status projection) events/wire-id)
       "ready" [draft-card db projection connected?]
       "insufficient" [insufficient-view (:candidate projection)]
       nil)
     (when error [:p.knob-error {:role "alert"} error])]))
