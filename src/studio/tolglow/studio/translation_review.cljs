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

(defn planned [db token {:keys [review-id]}]
  (when (current? db token)
    {:db (update db ::review assoc :review-id review-id :phase :planning)
     :dispatch [::poll token]}))

(def ^:private poll-retries 5)

(defn poll [db token]
  (when (current? db token)
    {:studio/http (assoc (request token {:op :translation/projection :review-id (:review-id (review db))} [::received])
                         :on-failure [::poll-failed token])}))

(defn- waiting?
  "Edits the worker queued that the review's log does not show yet."
  [{:keys [queued]} {:keys [log]}]
  (seq (remove (set (map :replaces log)) queued)))

(defn received [db token response]
  (when (current? db token)
    (let [db (update db ::review assoc :projection response :phase (:status response) :error (:message response)
                     :poll-failures 0)
          db (update db ::review update :queued #(vec (remove (set (map :replaces (:log response))) %)))]
      (cond-> {:db db}
        (or (= :planning (:status response)) (waiting? (review db) response))
        (assoc :dispatch-later [{:ms poll-ms :dispatch [::poll token]}])))))

(defn poll-failed
  "A failed read retries with backoff while the plan or a queued edit is
  still pending; the worker keeps going whether or not Studio is reading."
  [db token message]
  (when (current? db token)
    (let [{:keys [phase poll-failures projection] :as state} (review db)
          failures (inc (or poll-failures 0))]
      (if (and (< failures poll-retries) (or (= :planning phase) (waiting? state projection)))
        {:db (update db ::review assoc :poll-failures failures)
         :dispatch-later [{:ms (* poll-ms (bit-shift-left 1 failures)) :dispatch [::poll token]}]}
        {:db (update db ::review assoc :poll-failures failures
                     :phase (if projection phase :failed) :error (or message "The review could not be read"))}))))

(defn decide [db decision edit]
  (let [{:keys [review-id token]} (review db)]
    (when review-id
      {:db (update db ::review #(-> % (update :pending (fnil conj #{}) decision) (assoc :error nil)))
       :studio/http (assoc (request token {:op :translation/decide :review-id review-id :decision decision :edit edit}
                                    [::decided decision])
                           :on-failure [::decide-failed decision token])})))

(defn decided
  "An accepted or queued edit re-reads the review; a queued one keeps
  reading until its edit is in the log."
  [db decision token {:keys [status]}]
  (when (current? db token)
    {:db (update db ::review #(cond-> (update % :pending disj decision)
                                (= :queued status) (update :queued (fnil conj []) decision)))
     :dispatch [::poll token]}))

(defn failed [db token message & [decision]]
  (when (current? db token)
    {:db (update db ::review #(-> % (update :pending (fnil disj #{}) decision)
                                  (assoc :phase (if (:projection %) (:phase %) :failed)
                                         :error (or message "The request failed"))))}))

(defn act
  "Audition, end the audition or apply: the same maps the REPL sends. The
  reply re-reads the review, whose projection carries the audition and the
  applied document."
  [db op]
  (let [{:keys [review-id token busy]} (review db)]
    (when (and review-id (not busy))
      {:db (update db ::review assoc :busy op :error nil)
       :studio/http (assoc (request token (case op
                                            :audition {:op :translation/audition :review-id review-id}
                                            :end-audition {:op :translation/audition :review-id review-id :discard? true}
                                            :apply {:op :translation/apply :review-id review-id})
                                    [::acted])
                           :on-failure [::act-failed token])})))

(defn acted
  "Refusals arrive through act-failed. A reply the worker queued says so;
  the panel's next read shows the outcome once it lands."
  [db token {:keys [status]}]
  (when (current? db token)
    {:db (update db ::review #(cond-> (dissoc % :busy)
                                (= :queued status) (assoc :error "Still working on the review worker; read again shortly")))
     :dispatch [::poll token]}))

(defn act-failed [db token message]
  (when (current? db token)
    {:db (update db ::review assoc :busy nil :error (or message "The request failed"))}))

(defn document-href [review-id]
  (str path "/document?review-id=" (js/encodeURIComponent review-id)))

(rf/reg-event-fx ::act (fn [{:keys [db]} [_ op]] (act db op)))

(rf/reg-event-fx ::acted (fn [{:keys [db]} [_ token response]] (acted db token response)))

(rf/reg-event-fx ::act-failed (fn [{:keys [db]} [_ token message]] (act-failed db token message)))

(rf/reg-event-fx ::plan (fn [{:keys [db]} [_ target]] (plan db target (str (random-uuid)))))

(rf/reg-event-fx ::planned (fn [{:keys [db]} [_ token response]] (planned db token response)))

(rf/reg-event-fx ::poll (fn [{:keys [db]} [_ token]] (poll db token)))

(rf/reg-event-fx ::received (fn [{:keys [db]} [_ token response]] (received db token response)))

(rf/reg-event-fx ::decide (fn [{:keys [db]} [_ decision edit]] (decide db decision edit)))

(rf/reg-event-fx ::decided (fn [{:keys [db]} [_ decision token response]] (decided db decision token response)))

(rf/reg-event-fx ::failed (fn [{:keys [db]} [_ token message]] (failed db token message)))

(rf/reg-event-fx ::decide-failed (fn [{:keys [db]} [_ decision token message]] (failed db token message decision)))

(rf/reg-event-fx ::poll-failed (fn [{:keys [db]} [_ token message]] (poll-failed db token message)))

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
  (let [busy? (contains? pending key)
        label-of (str/join " " (map str (rest subject)))]
    [:li.translation-review-item {:class class :data-decision key}
     [:div.translation-review-subject
      [:strong label-of]
      [:span.muted (str " " rule " · " class)]
      (for [flag (sort flags)] ^{:key flag} [:span.badge (flag-text flag)])
      (when stale? [:span.badge "stale"])]
     [:div.small (str (or choice (words reason)) " · by " (actor-text actor))]
     (when edit
       [:div.small
        (str (edit-text edit) "; replaced " (or (:choice replaced) (words (:reason replaced))) " by " (:by replaced))])
     [:div.translation-review-actions
      (for [[edit label] [[{:choice :pin} "Pin"] [{:choice :confirm} "Confirm"] [{:choice :lost} "Drop"]]]
        ^{:key label}
        [:button.button {:type "button" :disabled busy? :aria-label (str label " " label-of)
                         :on-click #(rf/dispatch [::decide key edit])} label])
      (when (seq alternatives)
        [:select {:value "" :disabled busy? :aria-label (str "Choose another answer for " label-of)
                  :on-change #(rf/dispatch [::decide key {:choice :candidate :value (.. % -target -value)}])}
         [:option {:value ""} "Another candidate…"]
         (for [a alternatives] ^{:key a} [:option {:value a} a])])]]))

(defn- outcome [{:keys [projection busy]}]
  (let [{:keys [review-id audition applied target]} projection]
    [:div.translation-review-outcome
     [:div.translation-review-actions
      (if audition
        [:button.button {:type "button" :disabled (some? busy) :on-click #(rf/dispatch [::act :end-audition])}
         "End audition"]
        [:button.button {:type "button" :disabled (some? busy) :on-click #(rf/dispatch [::act :audition])}
         "Audition"])
      [:button.button {:type "button" :disabled (some? busy) :on-click #(rf/dispatch [::act :apply])}
       "Apply as new show"]
      (when applied
        [:a.button {:href (document-href review-id) :download "tolglow-translated-show.transit"}
         "Download translated show"])]
     (when (and audition (:digest audition) (not= (:digest audition) (:digest projection)))
       [:p.small {:role "alert"} "The audition shows an earlier result. Audition again to hear this one."])
     (when audition
       [:p.small (str "Auditioning " (if (seq (:cue-ids audition)) (str/join ", " (map name (:cue-ids audition))) "no cues")
                      " on " (words target) ". Live output is unchanged.")])
     (when applied
       [:p.small (str "Applied as a new show document (result " (subs (str (:digest applied)) 0 8)
                      "). Open it to replace the running show.")])]))

(defn- results [{:keys [projection pending] :as state}]
  (let [{:keys [items lost counts groups digest]} projection
        by-group (group-by :group items)]
    [:div.translation-review-results
     [:p.small {:role "status"} (str (count items) " decisions · " (counts-text counts) (when digest (str " · result " (subs digest 0 8))))]
     [outcome state]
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
                         :class (when (= t target) "selected") :aria-pressed (= t target)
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
