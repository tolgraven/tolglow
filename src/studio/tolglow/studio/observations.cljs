(ns tolglow.studio.observations
  "Publish completed preview samples only while a show coeffect has readers."
  (:require [re-frame.core :as rf]
            [tolglow.studio.state-socket :as socket]))

(rf/reg-sub ::connection
  (fn [db _] (when-not (:awaiting-full? db) (:stream-id db))))

(defn grant [owner]
  (when-let [stream @(rf/subscribe [::connection])]
    (let [query [:studio/observation-demand owner]
          sources @(rf/subscribe [:studio/remote query])]
      (when (seq sources) {:stream stream :query query :sources sources}))))

(defn- bitmap-rgb [bitmap]
  (try
    (let [pixel (.createElement js/document "canvas")]
      (set! (.-width pixel) 1)
      (set! (.-height pixel) 1)
      (let [context (.getContext pixel "2d" #js {:willReadFrequently true})]
        (.drawImage context bitmap 0 0)
        (let [rgba (.-data (.getImageData context 0 0 1 1))]
          [(aget rgba 0) (aget rgba 1) (aget rgba 2)])))
    (finally (.close bitmap))))

(defn- center-rgb [canvas signal]
  ;; createImageBitmap can finish after disposal. In that case release the
  ;; bitmap without drawing it or reading pixels back into JS.
  (let [x (quot (.-width canvas) 2) y (quot (.-height canvas) 2)]
    (.then (js/createImageBitmap canvas x y 1 1)
           (fn [bitmap] (if (.-aborted signal) (.close bitmap) (bitmap-rgb bitmap))))))

(defonce samplers (atom {}))

(defn register-sampler!
  "Register a reader of the presented canvas. With {:abortable? true}, the
  reader also receives an AbortSignal for its active sample."
  ([id read!] (register-sampler! id {} read!))
  ([id {:keys [abortable?]} read!]
   (assert (and (keyword? id) (fn? read!)))
   (swap! samplers assoc id {:read! read! :abortable? (boolean abortable?)})
   id))

(register-sampler! :center-rgb {:abortable? true} center-rgb)

(defn controller
  ([] (controller #(js/performance.now) #(socket/reply! [%1 %2])))
  ([now send!] {:slots (atom {}) :now now :send! send! :visible? (constantly true)}))

(defn- source-slot [previous binding reader]
  (let [reader (if (fn? reader) {:read! reader} reader)
        same-source? (= binding (:binding previous))]
    (if (and same-source? (= reader (:reader previous)))
      previous
      (merge (when same-source? (select-keys previous [:value]))
             {:reader reader :binding binding :ticket (js-obj)
              :last-at js/Number.NEGATIVE_INFINITY :sequence (if same-source? (:sequence previous) 0)}))))

(defn- reconcile! [slots {:keys [sources stream query]} readers]
  (let [previous @slots
        current (into {} (for [[id spec] sources]
                           [id (source-slot (get previous id) [stream query spec] (get readers (:sampler spec)))]))]
    ;; Revoke before aborting. A subscriber to the signal may run synchronously.
    (reset! slots current)
    (doseq [[id slot] previous
            :when (not (identical? (:ticket slot) (:ticket (get current id))))
            :let [abort (:abort slot)] :when abort]
      (.abort abort))))

(defn configure! [{:keys [slots]} request]
  (alter-meta! slots assoc ::request request)
  (remove-watch samplers slots)
  (when (seq (:sources request))
    (add-watch samplers slots
               (fn [_ _ _ _]
                 ;; Another canvas's abort listener can supersede this registry
                 ;; notification or release this canvas before its watch runs.
                 (reconcile! slots (::request (meta slots)) @samplers))))
  ;; AbortSignal handlers can immediately publish a new sampler or withdraw.
  ;; The most recent configure! owns the watch when that callback returns.
  (reconcile! slots request @samplers))

(defn- finish! [{:keys [slots now send! visible?]} id ticket sampled frame value]
  (let [{:keys [binding sequence pending?] :as current} (get @slots id)
        [stream query {:keys [show token]}] binding]
    (when (and pending? (identical? ticket (:ticket current)))
      (swap! slots update id #(-> % (dissoc :abort) (assoc :pending? false)))
      (when (and (visible?) (some? value) (not= value (:value current)))
        (swap! slots update id assoc :value value)
        (send! stream {:op :observation :query query :source id :show show :token token
                       :sequence sequence :frame-number frame :sampled-ms sampled :completed-ms (now) :value value})))))

(defn- presented-show? [show-id epoch grant]
  (let [expected (get-in grant [:show :show-id])
        wire-id (if (keyword? expected) (subs (str expected) 1) expected)]
    (and (= show-id wire-id) (= epoch (get-in grant [:show :epoch])))))

(defn- sample! [{:keys [slots visible?] :as control} id slot canvas sampled frame capture]
  (let [{:keys [read! abortable?]} (:reader slot)
        ticket (:ticket slot)
        abort (when abortable? (js/AbortController.))
        complete (fn [number value] (finish! control id ticket sampled number value))
        read-value! (fn [image number]
                      (when (identical? ticket (get-in @slots [id :ticket]))
                        (if (visible?)
                          (try
                            (let [result (if abort (read! image (.-signal abort)) (read! image))]
                              (-> (js/Promise.resolve result)
                                  (.then #(complete number %))
                                  (.catch #(complete number nil))))
                            (catch :default _ (complete number nil)))
                          (complete number nil))))]
    (swap! slots update id assoc :sequence (inc (:sequence slot)) :pending? true :last-at sampled :abort abort)
    (if capture
      (try
        (-> @capture
            (.then (fn [sample]
                     (if (and sample (presented-show? (aget sample "showId") (aget sample "epoch") (last (:binding slot))))
                       (read-value! (aget sample "canvas") (aget sample "showFrame"))
                       (complete frame nil))))
            (.catch #(complete frame nil)))
        (catch :default _ (complete frame nil)))
      (read-value! canvas frame))))

(defn present! [{:keys [slots now visible?] :as control} canvas show-id epoch frame & [request-frame]]
  (when (and (seq @slots) (visible?))
    (let [sampled (now)
          eligible? (fn [{:keys [binding reader last-at pending?]}]
                      (let [spec (last binding)]
                        (and reader (not pending?) (presented-show? show-id epoch spec)
                             (>= (- sampled last-at) (:interval-ms spec)))))
          eligible (filterv (comp eligible? second) @slots)
          ;; All eligible sources can read one owned frame. The default RGB
          ;; reader needs only the center pixel. Custom readers may use the image.
          capture (when request-frame
                    (delay (request-frame (every? #(identical? (get-in (second %) [:reader :read!]) center-rgb) eligible))))]
      (doseq [[id original] eligible
              :let [slot (get @slots id)]
              :when (and (identical? (:ticket original) (:ticket slot)) (eligible? slot) (visible?))]
        (sample! control id slot canvas sampled frame capture)))))

(defn bind! [component engine request & [on-frame]]
  (let [current (aget component "observationControl")
        reads? (seq (:sources request))
        control (when (or current reads?)
                  (or current
                      (assoc (controller) :visible?
                             #(let [renderer (or (aget engine "fallback") engine)]
                                (and (not (.-hidden (or (some-> (aget renderer "canvas") .-ownerDocument) js/document)))
                                     (aget renderer "visible")
                                     (not (or (aget renderer "disposed") (aget renderer "lost") (aget renderer "paused"))))))))]
    (when (and current (not= request (::request (meta (:slots current)))) (aget engine "cancelObservation"))
      (.call (aget engine "cancelObservation") engine))
    (aset component "observationControl" (when request control))
    (aset engine "observedFrame"
          (when (or on-frame reads?)
            (fn [canvas show-id epoch frame request-frame]
              (when on-frame (on-frame show-id epoch))
              (when reads? (present! control canvas show-id epoch frame request-frame)))))
    (when control (configure! control request))))
