(ns tolglow.autopilot.controller
  "Pure musical feedback policy. Input and returned state contain only data.
  Fixture gains and cue requests are applied by the show owner."
  (:require [afterglow.time :as time]
            [tolglow.automation.random :as random]
            [tolglow.autopilot.scope :as scope]))

(def defaults
  {:interval {:beats 1} :strategy :gradual :preference :parameters :step 0.10
   :tolerance 0.025 :overshoot 0.0 :standby-level 0.0 :max-gain 2.0
   :rotate? true :seed 1 :duration {:bars 1}})

(def scope-ids scope/fixture-ids)

(defn- unit? [v] (and (time/finite-number? v) (<= 0 v 1)))

(defn- positive-duration? [d]
  (and (empty? (time/validate-duration d)) (pos? (val (first d)))))

(defn settings [opts]
  (let [s (merge defaults opts)]
    (when-not (and (or (nil? opts) (map? opts)) (every? (set (keys defaults)) (keys opts))
                   (every? #(unit? (s %)) [:step :tolerance :standby-level :overshoot])
                   (time/finite-number? (:max-gain s)) (<= 1 (:max-gain s))
                   (integer? (:seed s)) (boolean? (:rotate? s))
                   (#{:gradual :instant} (:strategy s))
                   (#{:parameters :cues :generate :author} (:preference s))
                   (every? positive-duration? ((juxt :interval :duration) s)))
      (throw (ex-info "Invalid resolved autopilot controller options" {:options opts})))
    s))

(defn- restarted? [state clock epoch]
  (or (nil? (:clock state)) (not= epoch (:epoch state))
      (some (fn [k] (let [now (get clock k) before (get-in state [:clock k])]
                      (and (number? now) (number? before) (< now before)))) [:beat :time-ms])))

(defn due?
  "Cheap check before metering individual raw sources. Musical intervals hold
  while paused. Missed intervals collapse into one decision on the same grid."
  [state clock epoch options]
  (let [clock (time/frame-clock clock) interval (:interval options (:interval defaults))
        timer (:timer state)]
    (and (not (false? (:playing? clock)))
         (or (restarted? state clock epoch) (not= interval (get-in timer [:duration :source]))
             (:done? (time/sample timer clock))))))

(defn- next-timer [old interval clock]
  (let [fresh (time/start interval clock)]
    (if (= interval (get-in old [:duration :source]))
      (let [span (double (get-in old [:duration :value]))
            periods (Math/floor (/ (- (:started-at fresh) (:started-at old)) span))]
        (assoc old :started-at (+ (:started-at old) (* periods span))))
      fresh)))

(defn- clamp [lo hi x] (max lo (min hi x)))

(defn- level [source gain] (min 1.0 (* (:level source) gain)))

(defn- weighted [sources gains total]
  (if (zero? total) 0.0
      (/ (reduce (fn [sum {:keys [id capacity] :as s}]
                   (+ sum (* capacity (level s (get gains id 1.0))))) 0.0 sources) total)))

(defn- shuffled [sources prev seed rotate?]
  (cond
    (not rotate?) [seed sources]
    (< (count sources) 2) [seed sources]
    :else (let [[seed order] (random/shuffle-values seed sources)]
            [seed (if (= (map :id order) prev) (conj (subvec order 1) (first order)) order)])))

(defn- allocate
  "Keep the selected lamps at their authored level where possible. Spend above
  authored white only when every source together would otherwise fall short."
  [sources order desired extra total {:keys [standby-level max-gain]}]
  (let [floor (reduce (fn [sum {:keys [level capacity]}]
                        (+ sum (* (min standby-level level) capacity))) 0.0 sources)
        desired (* total (clamp 0.0 1.0 desired))
        slack (* total extra)
        floor-scale (if (pos? floor) (min 1.0 (/ desired floor)) 1.0)
        boost? (> desired (reduce (fn [sum s] (+ sum (* (:level s) (:capacity s)))) 0.0 sources))
        ;; Scale all the way to physical full white where max-gain permits it.
        limit (if boost? max-gain 1.0)]
    (loop [i 0 left (max 0.0 (- desired floor)) gains (transient {})]
      (let [{:keys [id capacity level]} (get order i)]
        (if id
          (let [base (* floor-scale (min standby-level level))
                cost (* capacity (max 0.0 (- (min 1.0 (* level limit)) base)))
                grant (if (and (pos? left) (<= cost (+ left slack))) cost (min left cost))
                gain (if (and (pos? level) (pos? capacity)) (/ (+ base (/ grant capacity)) level)
                         ;; An unselected lamp stays within standby if its LFO rises between decisions.
                         standby-level)]
            (recur (inc i) (max 0.0 (- left grant)) (assoc! gains id (clamp 0.0 max-gain gain))))
          (persistent! gains))))))

(defn- pending-at [pending clock coverage]
  (into [] (keep (fn [{:keys [timer] :as correction}]
                   (let [{:keys [done? progress]} (time/sample timer clock)]
                     (when-not done? (assoc correction :remaining (max 0.0 (- 1.0 (/ progress coverage)))))))) pending))

(defn- predicted [statistics pending axis]
  (clamp 0.0 1.0 (+ (double (get-in statistics [axis :mean] 0.0))
                    (reduce (fn [sum p] (+ sum (* (:remaining p) (get p axis 0.0)))) 0.0 pending))))

(defn- change [actual target {:keys [tolerance strategy step]}]
  (let [error (- target actual)]
    (if (<= (abs error) (+ tolerance 1e-9)) 0.0
        (if (= strategy :instant) error (clamp (- step) step error)))))

(defn- request [axis delta dark? options ids lit-ids cue-ids]
  (let [up? (pos? delta)
        prefer (:preference options)
        op (cond (and up? (= :generate prefer)) :generate
                 (and up? (= :author prefer)) :author
                 (and up? (or (= :cues prefer) dark?)) :launch
                 (and (not up?) (not= :parameters prefer)) :retire
                 :else :adjust)]
    (cond-> {:op op :domain axis :direction (if up? :up :down) :amount (min 1.0 (abs delta))
             :fixture-ids ids :lit-fixture-ids lit-ids :max-gain (:max-gain options) :duration (:duration options)}
      (some? cue-ids) (assoc :cue-ids cue-ids))))

(defn- choose-actions [requests strategy]
  (let [requests (sort-by (juxt #(if (and (empty? (:lit-fixture-ids %)) (= :brightness (:domain %))) 0 1)
                                 (comp - :amount)) requests)
        create? #(#{:launch :generate :author} (:op %))]
    (cond
      (= :gradual strategy) (into [] (take 1) requests)
      (and (= 2 (count requests)) (every? create? requests)) [(first requests)]
      :else (vec requests))))

(defn- gain-summary [sources gains total floor]
  ;; Keep the rig order for both the brightness sum and the list of lit IDs.
  (let [threshold (+ floor 1e-9)
        zero-total? (zero? total)
        n (count sources)]
    (loop [i 0 sum 0.0 lit (transient []) active (transient #{})]
      (if (< i n)
        (let [{:keys [id capacity] :as source} (nth sources i)
              emitted (level source (gains id))]
          (recur (inc i) (if zero-total? sum (double (+ sum (* capacity emitted))))
                 (if (pos? emitted) (conj! lit id) lit)
                 (if (> emitted threshold) (conj! active id) active)))
        {:delivered (if zero-total? 0.0 (/ sum total))
         :lit (persistent! lit) :active (persistent! active)}))))

(defn- allocate-order [sources state order wanted slack total opts]
  (let [gains (allocate sources order wanted slack total opts)
        floor (:standby-level opts)
        summary (gain-summary sources gains total floor)
        active (:active summary)
        previous (:active state)]
    ;; A shuffled prefix can contain exactly the same lamps. Give one waiting,
    ;; emitting source first pick when another selection is physically possible.
    (if-let [next-source (when (and (:rotate? opts) (seq active) (= previous active))
                          (some (fn [{:keys [id level] :as source}]
                                  (when (and (not (active id)) (> level floor)) source))
                                order))]
      (let [order (into [next-source] (remove #(= (:id next-source) (:id %))) order)
            gains (allocate sources order wanted slack total opts)]
        [(mapv :id order) gains (gain-summary sources gains total floor)])
      [(mapv :id order) gains summary])))

(defn- light-plan [state sources brightness target opts]
  (let [sources (vec sources)
        ids (mapv :id sources)
        total (reduce + 0.0 (map :capacity sources))
        seed (if (= (:initial-seed state) (:seed opts)) (:seed state) (:seed opts))
        [seed order] (shuffled sources (:order state) seed (:rotate? opts))
        delta (change brightness target opts)
        now (weighted sources (:gains state) total)
        ;; Preserve an authored pulse's duty cycle when translating average light
        ;; to the instantaneous level at the top of that pulse.
        duty (if (and (pos? now) (pos? brightness)) (min 1.0 (/ brightness now)) 1.0)
        wanted (if (and (zero? target) (= :instant (:strategy opts))) 0.0
                   (clamp 0.0 1.0 (+ now (/ delta duty))))
        [order gains {:keys [active lit delivered]}]
        (cond
          (and (= :gradual (:strategy opts)) (zero? (:step opts)))
          (let [gains (into {} (map (fn [id] [id (get (:gains state) id 1.0)])) ids)]
            [(:order state ids) gains (gain-summary sources gains total (:standby-level opts))])
          (some #(pos? (:level %)) sources)
          (allocate-order sources state order wanted (/ (:overshoot opts) duty) total opts)
          :else
          ;; An unlit sample can be the trough of a dimmer LFO.
          ;; Keep selected gains ready to respond to its next rise.
          (let [gains (into {} (map (fn [id] [id (if (zero? target) 0.0
                                                   (get (:gains state) id 1.0))])) ids)]
            [(mapv :id order) gains (gain-summary sources gains total (:standby-level opts))]))
        achieved (* duty (- delivered now))
        residual (- delta achieved)
        residual (if (= (pos? residual) (pos? delta)) residual 0.0)
        request (cond (empty? ids) 0.0
                      (> (abs residual) (:tolerance opts)) residual
                      (not= :parameters (:preference opts)) delta
                      :else 0.0)]
    {:ids ids :gains gains :active active :order order :seed seed :before now :lit lit
     :achieved achieved :residual residual :request request
     :raw (weighted sources {} total) :wanted wanted :delivered delivered}))

(defn- creates? [{:keys [op direction]}]
  (and (#{:launch :generate :author} op) (= :up direction)))

(defn- actions [light activity-change opts cue-ids held]
  (let [{:keys [ids lit before]} light
        make-request #(request %1 %2 (zero? before) opts ids lit cue-ids)]
    (if (empty? ids) []
        (choose-actions (into [] (remove #(and (creates? %) (contains? held (:domain %))))
                              (cond-> []
                                (not (zero? (:request light))) (conj (make-request :brightness (:request light)))
                                (not (zero? activity-change)) (conj (make-request :activity activity-change))))
                        (:strategy opts)))))

;; Back-off: creations that stop raising an axis (an unreachable target, such as
;; brightness 1.0 from 0.07). An axis whose creations leave its rolling mean
;; flat for `stall-windows` statistics windows holds creations for 2, then 4,
;; up to `max-hold-windows` windows, then probes with one more window. The
;; mean is judged when a window closes, so a noisy reading neither restarts
;; the count nor ends a hold. Reaching the target ends it; the level having
;; fallen below where the launches began (room freed) ends it at the next
;; window. A moving target alone does not: if the rig stalled at a level, a
;; new out-of-reach target stalls there too. Adjusting gains and retiring
;; continue throughout.

(def ^:private stall-windows 2)

(def ^:private max-hold-windows 8)

(defn- elapsed? [timer clock] (:done? (time/sample timer clock)))

(defn- reached? [observed target tolerance] (>= observed (- target tolerance)))

(defn- windows-of [window n]
  (let [[unit length] (first window)] {unit (* n length)}))

(defn- widen [range observed]
  (if range
    (-> range (update :low min observed) (update :high max observed))
    {:low observed :high observed}))

(defn- release-hold
  "One axis's hold before this decision's requests: kept, ended, or turned
  into a probe once its windows have passed."
  [{:keys [hold length range] :as axis} {:keys [observed target clock window tolerance]}]
  (if (nil? hold)
    axis
    (let [{:keys [done? progress]} (time/sample (:timer hold) clock)
          check? (elapsed? (:check hold) clock)]
      (cond
        (or (not (number? observed)) (reached? observed target tolerance)) (dissoc axis :hold :length :probe? :range)
        ;; Room freed, judged as a window closes: try again from the new
        ;; level, but a repeat stall still doubles.
        (and check? (< observed (- (:low range) tolerance))) (dissoc axis :hold :range)
        done? (-> axis (dissoc :hold) (assoc :probe? true))
        :else (assoc axis :hold (cond-> (assoc hold :target target
                                               :windows-left (max 1 (long (Math/ceil (* length (- 1.0 (double progress)))))))
                                  check? (assoc :check (time/start window clock))))))))

(defn- watch-creations
  "Before (created? nil) and after this decision's requests: while an axis
  keeps creating, close each statistics window by comparing its rolling mean
  with the range read before this watch since the launches began (window
  closes and the reading that started it). A window that saw a creation and
  stayed within tolerance of that range counts; at `stall-windows` start a
  hold. The range outlives the hold, so a noisy reading on a probe isn't
  taken for progress. Decisions that create
  nothing (pending light, another axis chosen) keep the watch."
  [{:keys [watch hold length probe? range] :as axis} created? {:keys [observed target clock window tolerance]}]
  (cond
    (some? hold) axis
    (not (number? observed)) (dissoc axis :watch :range)
    (reached? observed target tolerance) (dissoc axis :watch :length :probe? :range)
    (nil? watch)
    (if created?
      ;; The creation that starts a watch counts toward its first window.
      (assoc axis :range (widen range observed)
             :watch {:timer (time/start window clock) :windows (if probe? (dec stall-windows) 0) :created? true})
      axis)
    :else
    (let [watch (cond-> watch created? (assoc :created? true))]
      (cond
        (not (elapsed? (:timer watch) clock)) (assoc axis :watch watch)
        ;; Judged against the range before this watch, so a slow rise over
        ;; its windows still counts as progress: a fresh episode, and the
        ;; doubling starts over.
        (> observed (+ (:high range) tolerance))
        (-> axis (dissoc :watch :length :probe? :range) (watch-creations created? {:observed observed :target target :clock clock
                                                                                   :window window :tolerance tolerance}))
        ;; Room freed while watching: start counting again from here.
        (< observed (- (:low range) tolerance))
        (assoc axis :range (widen nil observed) :watch (assoc watch :windows 0 :seen nil :created? false :timer (time/start window clock)))
        :else
        (let [windows (cond-> (:windows watch) (:created? watch) inc)
              seen (widen (:seen watch) observed)]
          (if (< windows stall-windows)
            (assoc axis :watch (assoc watch :windows windows :seen seen :created? false :timer (time/start window clock)))
            (let [length (min max-hold-windows (if length (* 2 length) 2))]
              (-> axis (dissoc :watch :probe?)
                  (assoc :length length
                         ;; The hold and later probes judge against every reading so far.
                         :range (-> range (widen (:low seen)) (widen (:high seen)))
                         :hold {:level observed :target target :windows-left length
                                :timer (time/start (windows-of window length) clock) :check (time/start window clock)})))))))))

(defn- hold-report [axes]
  (not-empty (into {} (keep (fn [[axis {:keys [hold]}]]
                              (when hold
                                [axis {:windows-left (:windows-left hold) :level (:level hold) :target (:target hold)
                                       :message (str "New cues stopped raising " (name axis) " ("
                                                     (Math/round (* 100.0 (double (:level hold)))) "% of "
                                                     (Math/round (* 100.0 (double (:target hold)))) "%); not launching more for "
                                                     (:windows-left hold) (if (= 1 (:windows-left hold)) " window" " windows"))}])))
                       axes)))

(defn- source-membership [sources targets]
  (when-not (every? #(unit? (get targets %)) [:brightness :activity])
    (throw (ex-info "Expected resolved energy targets and calibrated sources" {:targets targets})))
  (let [membership (persistent!
                    (reduce (fn [result {:keys [id level capacity]}]
                              (when-not (and (some? id) (unit? level)
                                             (time/finite-number? capacity) (not (neg? capacity)))
                                (throw (ex-info "Expected resolved energy targets and calibrated sources" {:targets targets})))
                              (assoc! result id (double capacity)))
                            (transient {}) sources))]
    (when-not (= (count sources) (count membership))
      (throw (ex-info "Duplicate source IDs" {})))
    membership))

(defn- append-correction [pending correction]
  (let [pending (vec pending)]
    (if (< (count pending) 64) (conj pending correction)
        ;; Retain the aggregate pending response even at sub-beat decision rates
        ;; where many more than 64 moves fit inside the averaging window.
        (let [[a b] pending
              scale (if (pos? (:remaining b)) (/ (:remaining a) (:remaining b)) 0.0)
              merged (reduce (fn [m axis] (update m axis + (* scale (axis a)))) b [:brightness :activity])]
          (conj (into [merged] (subvec pending 2)) correction)))))

(defn- retain-correction [pending clock window light activity-change requested]
  ;; Already issued changes enter a trailing window progressively. Account for
  ;; the unobserved part before issuing another adjustment or launching a cue.
  (let [axes (set (map :domain requested))
        correction {:brightness (+ (:achieved light) (if (axes :brightness) (:residual light) 0))
                    :activity (if (axes :activity) activity-change 0.0)
                    :timer (time/start window clock) :remaining 1.0}]
    (if (every? zero? ((juxt :brightness :activity) correction)) pending
        (append-correction pending correction))))

(defn advance
  "Consume resolved scalar targets and the rolling statistics of the delivered
  frame. Each raw source is {:id … :capacity full-white-weight :level 0..1}.
  :actions are requests for this decision only. Keep :state for the next call."
  [previous {:keys [clock epoch sources targets statistics options cue-ids]}]
  (let [clock (time/frame-clock clock)]
    (if-not (due? previous clock epoch options)
      {:state previous :gains (:gains previous {}) :actions [] :due? false :report (:report previous)}
      (let [opts (settings options)
            membership (source-membership sources targets)
            state (when-not (restarted? previous clock epoch) previous)
            window (or (:window statistics) (:interval opts))
            pending (when (and (= window (:window state)) (= membership (:membership state)))
                      (pending-at (:pending state) clock (max 1e-9 (:coverage statistics 1.0))))
            ;; A show can be restored with live outputs before its first statistics
            ;; window exists. Start from that light and await a real activity score.
            brightness (if (some? (get-in statistics [:brightness :mean]))
                         (predicted statistics pending :brightness)
                         (weighted sources (:gains state) (reduce + 0.0 (map :capacity sources))))
            activity (if (some? (get-in statistics [:activity :mean]))
                       (predicted statistics pending :activity) (:activity targets))
            light (light-plan state sources brightness (:brightness targets) opts)
            activity-change (change activity (:activity targets) opts)
            axis-inputs (fn [axis] {:observed (get-in statistics [axis :mean]) :target (get targets axis)
                                    :clock clock :window window :tolerance (:tolerance opts)})
            ;; Holds count windows of the current window length and rig, like :pending.
            creations (when (and (= window (:window state)) (= membership (:membership state))) (:creations state))
            ;; Close a finished window before choosing, so the decision that
            ;; starts a hold already launches nothing; then record this one.
            axes (into {} (map (fn [axis] (let [in (axis-inputs axis)]
                                            [axis (-> (get creations axis) (release-hold in) (watch-creations nil in))])))
                       [:brightness :activity])
            held (into #{} (keep (fn [[axis a]] (when (:hold a) axis))) axes)
            requested (actions light activity-change opts cue-ids held)
            created (into #{} (comp (filter creates?) (map :domain)) requested)
            axes (into {} (map (fn [[axis a]] [axis (watch-creations a (contains? created axis) (axis-inputs axis))])) axes)
            decision (inc (:decision state 0))
            report {:targets targets :forecast {:brightness brightness :activity activity}
                    :raw-brightness (:raw light) :requested-brightness (:wanted light)
                    :estimated-brightness (:delivered light) :active-count (count (:active light))
                    :decision decision :time-ms (:time-ms clock)}
            report (if-let [holds (hold-report axes)] (assoc report :held holds) report)
            next-state (merge (select-keys light [:order :gains :active :seed])
                              {:clock clock :epoch epoch :initial-seed (:seed opts) :membership membership
                               :window window :pending (retain-correction pending clock window light activity-change requested)
                               :timer (next-timer (:timer state) (:interval opts) clock)
                               :report report :decision decision
                               :creations (into {} (remove (comp empty? val)) axes)})]
        {:state next-state :report report :actions requested :gains (:gains light) :due? true}))))
