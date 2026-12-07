(ns tolglow.studio.translation-review
  "Review a cross-rig translation of the running show (#889): plan it onto a
  reference rig, read every decision by cue with its class, choice, actor and
  flags, and pin, drop, confirm or re-choose one. Sends the operation maps
  `tolglow.rig.translation-review` takes at the REPL."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.db-slice :as db-slice]
            [tolglow.studio.projection :as projection]))

(def ^:private path "/api/translation/review")

(def targets
  "Reference rigs a show can be translated onto, in order of capability."
  [:pars :pars-strip :movers-pars :movers-pars-pixels])

(def ^:private poll-ms 500)

(def ^:private panel-paths
  [[::review] [:connection :connected?] [:server-projection :view :runtime-id]
   [:server-projection :view :show-id] [:server-projection :view :epoch]])

(defn- owner [db] (projection/identity-of (get-in db [:server-projection :view])))

(defn review
  "This show's review state, or nil after the show changed."
  [db]
  (let [state (::review db)]
    (when (= (:owner state) (owner db)) state)))

(defn- request [token body on-success]
  {:path path :typed? true :raw-response? true :timeout-ms 15000 :body body
   :on-success (conj on-success token) :on-failure [::failed token]})

(defn plan [db target token]
  {:db (assoc db ::review {:owner (owner db) :target target :token token :phase :requesting})
   :studio/http (request token {:op :translation/plan :target target} [::planned])})

(defn- current? [db token] (and token (= token (:token (review db)))))

(defn planned [db token {:keys [status review-id message]}]
  (when (current? db token)
    (if (= :accepted status)
      {:db (update db ::review assoc :review-id review-id :phase :planning)
       :dispatch [::poll token]}
      {:db (update db ::review assoc :phase :failed :error (or message "The plan was refused"))})))

(defn poll [db token]
  (when (current? db token)
    {:studio/http (request token {:op :translation/projection :review-id (:review-id (review db))} [::received])}))

(defn received [db token response]
  (when (current? db token)
    (let [db (update db ::review assoc :projection response :phase (:status response) :error (:message response))]
      (cond-> {:db db}
        (= :planning (:status response)) (assoc :dispatch-later [{:ms poll-ms :dispatch [::poll token]}])))))

(defn decide [db decision edit]
  (let [{:keys [review-id token]} (review db)]
    (when review-id
      {:db (update db ::review assoc :pending decision :error nil)
       :studio/http (request token {:op :translation/decide :review-id review-id :decision decision :edit edit}
                             [::decided])})))

(defn decided [db token {:keys [status message]}]
  (when (current? db token)
    (if (= :rejected status)
      {:db (update db ::review assoc :pending nil :error message)}
      {:db (update db ::review assoc :pending nil) :dispatch [::poll token]})))

(defn failed [db token message]
  (when (current? db token)
    {:db (update db ::review assoc :pending nil :phase (if (:projection (review db)) (:phase (review db)) :failed)
                 :error (or message "The request failed"))}))

(rf/reg-event-fx ::plan (fn [{:keys [db]} [_ target]] (plan db target (str (random-uuid)))))

(rf/reg-event-fx ::planned (fn [{:keys [db]} [_ token response]] (planned db token response)))

(rf/reg-event-fx ::poll (fn [{:keys [db]} [_ token]] (poll db token)))

(rf/reg-event-fx ::received (fn [{:keys [db]} [_ token response]] (received db token response)))

(rf/reg-event-fx ::decide (fn [{:keys [db]} [_ decision edit]] (decide db decision edit)))

(rf/reg-event-fx ::decided (fn [{:keys [db]} [_ token response]] (decided db token response)))

(rf/reg-event-fx ::failed (fn [{:keys [db]} [_ token message]] (failed db token message)))

(rf/reg-event-db ::close (fn [db _] (dissoc db ::review)))

(defn- words [x] (when x (str/replace (name x) #"[-_.]" " ")))

(defn actor-text
  "Who made a decision, as a reviewer reads it."
  [{:keys [type adapter]}]
  (case type
    :rules "rules"
    :human (str "operator" (when adapter (str " · " (name adapter))))
    (words type)))

(def ^:private flag-text {:stand-in "stand-in" :stretched "stretched move" :unreachable "unreachable aim"})

(defn counts-text
  "The review's always-visible counts in one line."
  [{:keys [open blocked lost stand-in stretched unreachable edited]}]
  (str/join " · " (keep (fn [[n label]] (when (pos? (or n 0)) (str n " " label)))
                        [[blocked "need you"] [open "judgement"] [lost "lost"] [stand-in "stand-ins"]
                         [stretched "stretched"] [unreachable "unreachable"] [edited "edited"]])))

(defn- edit-text [{:keys [choice value]}]
  (case choice :pin "pinned" :lost "dropped on purpose" :confirm "confirmed" :candidate (str "chose " value) (words choice)))

(defn- item-row [{:keys [key subject rule class reason choice actor alternatives flags edit replaced stale?]} pending]
  (let [busy? (= pending key)]
    [:li.translation-review-item {:class class :data-decision key}
     [:div.translation-review-subject
      [:strong (str/join " " (map str (rest subject)))]
      [:span.muted (str " " rule " · " class)]
      (for [flag (sort flags)] ^{:key flag} [:span.badge (flag-text flag)])
      (when stale? [:span.badge "stale"])]
     [:div.small (str (or choice (words reason)) " · by " (actor-text actor))]
     (when edit
       [:div.small {:role "status"}
        (str (edit-text edit) "; replaced " (or (:choice replaced) (words (:reason replaced))) " by " (:by replaced))])
     [:div.translation-review-actions
      (for [[edit label] [[{:choice :pin} "Pin"] [{:choice :confirm} "Confirm"] [{:choice :lost} "Drop"]]]
        ^{:key label}
        [:button.button {:type "button" :disabled busy? :aria-label (str label " " key)
                         :on-click #(rf/dispatch [::decide key edit])} label])
      (when (seq alternatives)
        [:select {:value "" :disabled busy? :aria-label (str "Choose another answer for " key)
                  :on-change #(rf/dispatch [::decide key {:choice :candidate :value (.. % -target -value)}])}
         [:option {:value ""} "Another candidate…"]
         (for [a alternatives] ^{:key a} [:option {:value a} a])])]]))

(defn- results [{:keys [projection pending]}]
  (let [{:keys [items lost counts groups digest]} projection
        by-group (group-by :group items)]
    [:div.translation-review-results
     [:p.small (str (count items) " decisions · " (counts-text counts) (when digest (str " · result " (subs digest 0 8))))]
     (when (seq lost)
       [:details.translation-review-lost {:open true}
        [:summary (str "Lost (" (count lost) ")")]
        [:ul (for [{:strs [kind id reason]} lost] ^{:key (str kind id)} [:li (str kind " " id ": " (words reason))])]])
     (for [group groups]
       ^{:key (pr-str group)}
       [:section.translation-review-group
        [:h4 (str/join " " group)]
        [:ul (for [item (get by-group group)] ^{:key (:key item)} [item-row item pending])]])]))

(defn- fields [db]
  (let [{:keys [phase error target] :as state} (review db)
        online? (and (:runtime-id (owner db)) (true? (get-in db [:connection :connected?])))]
    [:div.translation-review
     [:p.small.muted "Translate the running show onto a reference rig and review every decision. The live show is not changed."]
     [:div.translation-review-actions
      (for [t targets]
        ^{:key t}
        [:button.button {:type "button" :disabled (or (not online?) (#{:requesting :planning} phase))
                         :class (when (= t target) "selected")
                         :on-click #(rf/dispatch [::plan t])}
         (str "Plan onto " (words t))])]
     (case phase
       (:requesting :planning) [:p.small {:role "status"} "Planning on the review worker…"]
       :failed [:p.small {:role "alert"} (or error "The plan failed")]
       nil)
     (when (and error (not= :failed phase)) [:p.small {:role "alert"} error])
     (when (= :ready phase) [results state])]))

(defn panel []
  (r/with-let [open? (r/atom false)]
    [:details.panel.translation-review
     {:on-toggle #(reset! open? (.. % -currentTarget -open))}
     [:summary "Translation review"]
     (when @open? [db-slice/view panel-paths fields])]))
