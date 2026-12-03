(require '[afterglow.control.devices.transports :as transports]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.surface.push-staging-test :as fixture])
(import '[java.awt.image BufferedImage] '[javax.imageio ImageIO])

(defn harness [name] @(ns-resolve 'tolglow.surface.push-staging-test name))
(def output (System/getenv "TOLGLOW_871_CAPTURE_DIR"))
(def lane (System/getenv "TOLGLOW_871_CAPTURE_LANE"))

(defn capture-model []
  (let [model ((harness 'model))]
    (-> model
        (assoc-in [:registry :cues :pearl] (assoc (get-in model [:registry :cues :ember]) :id :pearl :name "Pearl"))
        (assoc-in [:pages :main :cells [1 0]] :pearl))))

(defn capture-device! [kind]
  (let [overrides (cond-> {:capture-clock? true :runtime-options {:model (capture-model)}}
                    (= :push-3 kind)
                    (assoc :layout (assoc-in (:layout ((harness 'options) kind :off)) [:pads [1 0]] {:channel 0 :note 37})))]
    ((harness 'with-capture) kind :off overrides
     (fn [{:keys [views commands runtime] :as capture}]
       (let [records (atom [])
             observe! (fn [action start bytes]
                        (let [view (peek @views)
                              owner (into [] (map (fn [{:keys [command ack]}]
                                                    (assoc (select-keys command [:op :stage-id :cue-id])
                                                           :status (:status ack) :code (:code ack))))
                                          (subvec @commands start))]
                          (when (= :push-2 kind)
                            (let [image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)]
                              (transports/render-view! image view)
                              (ImageIO/write image "png" (io/file output (str lane "-" (name action) ".png")))))
                          (swap! records conj {:action action :packets bytes :title (:title view)
                                               :stages (mapv #(select-keys % [:stage-id :cue-id :params]) (show/staged-cues runtime))
                                               :commands owner
                                               :live (mapv #(select-keys % [:cue-id :params]) ((harness 'instances) runtime))})))
             receive! (fn [action & names]
                        (let [start (count @commands) bytes (mapv harness names)]
                          (apply (harness 'send!) capture bytes)
                          (observe! action start bytes)))]
         (receive! :old-hold 'shift-down 'pad-down 'touch-down 'detent)
         (let [old (first (show/staged-cues runtime))]
           (assert (= :accepted (:status ((harness 'cancel-from-repl!) capture old)))))
         (receive! :new-press 'right-pad-down)
         (receive! :old-lifts 'pad-up 'detent 'touch-up)
         (receive! :new-edit 'shift-up 'touch-down 'detent)
         (receive! :new-launch 'right-pad-up 'touch-up 'right-pad-up)
         {:device kind :frames @records})))))

(let [receipt {:lane lane :devices (mapv capture-device! [:push-2 :push-3])}]
  (spit (io/file output (str lane "-wire.json")) (str (json/write-str receipt) "\n"))
  (println "Captured both devices" lane))
