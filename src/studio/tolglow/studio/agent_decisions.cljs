(ns tolglow.studio.agent-decisions
  "Agent decisions row (#853). Lists the latest decisions agents made with
  the decide tool or `show/agent-decide!`, newest first, from the shared
  :agent-decisions projection: who decided, what the decision did, and what
  became of it. A refused decision names the part and the reason. Read only:
  the operator changes what an agent posted through the schedule, as for any
  other event. See docs/repl-studio-parity.md, \"Apply one agent decision\"."
  (:require [clojure.string :as str]
            [tolglow.studio.events :as events]
            [tolglow.studio.ui.row :as row]))

(def paths
  "App-db paths read by the decisions row."
  [[:show :agent-decisions] [:show :transport :meter]])

(def ^:private part-words
  "How each part reads in a sentence, singular and plural."
  [[:post "event" "events"] [:author "look" "looks"] [:configure "setting" "settings"]
   [:cancel "cancellation" "cancellations"] [:move "move" "moves"]])

(defn parts-text
  "What a decision did, in words: \"2 events, 1 look\"."
  [parts]
  (let [said (for [[k one many] part-words :let [n (get parts k 0)] :when (pos? n)]
               (str n " " (if (= 1 n) one many)))]
    (if (seq said) (str/join ", " said) "inspect only")))

(defn status-of
  "The row status for one decision's outcome."
  [{:keys [status]}]
  (case (some-> status name)
    "accepted" :success
    "rejected" :error
    "pending" :warning
    :faint))

(defn- part-name [path]
  (when (seq path)
    (let [[k i] path
          k (some-> k name)]
      (str ({"events" "event" "author" "look" "configure" "setting" "cancel" "cancel" "move" "move"
             "post" "post group" "inspect" "inspect"} k k)
           (when (integer? i) (str " " (inc i)))))))

(defn- split-part
  "The owner names a refused part at the front of its message, zero-based
  (\"move 0: …\"); the row names it from the path, counted from one."
  [message path]
  (if-let [[_ k i rest] (when (string? message) (re-matches #"(?s)(event|author|configure|cancel|move) (\d+): (.*)" message))]
    [(or (seq path) [(keyword (if (= "event" k) "events" k)) (js/parseInt i 10)]) rest]
    [path message]))

(defn outcome-text
  "One sentence on what became of a decision."
  [{:keys [status code message path]}]
  (let [[path message] (split-part message path)]
  (case (some-> status name)
    "accepted" "Applied."
    "pending" "Queued: the show has not answered yet."
    "rejected" (str "Refused" (when-let [p (part-name path)] (str " at " p)) ": "
                    (or message (some-> code name) "no reason given"))
    (str (some-> status name)))))

(defn- bar-of [beat meter]
  (when (number? beat)
    (str "bar " (inc (js/Math.floor (/ beat (or (:beats-per-bar meter) 4)))))))

(defn- decision-item [meter {:keys [decision-id session note parts event-ids authored at-beat] :as d}]
  (let [status (status-of d)
        who (events/agent-label {:adapter :agent :session-id session})]
    [:li.agent-decision {:data-status (some-> (:status d) name)}
     [:details
      [:summary.agent-decision__line
       [:span.row__square {:class (str "row__square--" (name status)) :aria-hidden true}]
       [:span.agent-decision__what (or (not-empty note) (parts-text parts))]
       [:span.agent-decision__parts (when (not-empty note) (parts-text parts))]
       [:span.agent-decision__who {:title who} who]
       [:span.agent-decision__when (bar-of at-beat meter)]]
      [:div.agent-decision__body
       [:p {:class (str "agent-decision__outcome agent-decision__outcome--" (name status))} (outcome-text d)]
       [:dl.agent-decision__facts
        [:dt "Decision"] [:dd decision-id]
        [:dt "Did"] [:dd (parts-text parts)]
        (when-let [bar (bar-of at-beat meter)] [:<> [:dt "When"] [:dd bar]])
        (when-let [code (:code d)] [:<> [:dt "Reason"] [:dd (name code)]])
        (when (seq event-ids) [:<> [:dt "Posted"] [:dd (str/join ", " event-ids)]])
        (when (seq authored)
          [:<> [:dt "Published"]
           [:dd (str/join ", " (for [{:keys [kind id version]} authored]
                                 (str (name (or kind "")) " " (if (keyword? id) (name id) id)
                                      (when version (str " v" version)))))]])]]]]))

(defn view
  "The latest agent decisions, newest first, from a db holding `paths`."
  [db]
  (let [decisions (reverse (get-in db [:show :agent-decisions]))
        meter (get-in db [:show :transport :meter])
        latest (first decisions)
        refused (count (filter #(= :error (status-of %)) decisions))]
    [row/row {:id "perform/agent-decisions" :title "Agent decisions" :body-class "agent-decisions-panel"
              ;; The latest outcome, but an earlier refusal still asks for a look.
              :status (cond (nil? latest) :faint
                            (= :success (status-of latest)) (if (pos? refused) :warning :success)
                            :else (status-of latest))
              :values [["" (if (seq decisions)
                             (str (count decisions) " recent" (when (pos? refused) (str ", " refused " refused")))
                             "none yet")]
                       ["" (when latest (or (not-empty (:note latest)) (parts-text (:parts latest))))]]}
     (if (seq decisions)
       [:ol.agent-decisions
        (doall (for [d decisions] ^{:key (:command-id d)} [decision-item meter d]))]
       [:p.agent-decisions__empty
        "No decisions yet. When an agent uses its decide tool, each decision and what became of it shows here."])]))
