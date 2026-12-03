(require '[afterglow.control.devices.session :as session]
         '[afterglow.control.devices.transports :as transports]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.surface.push-staging-test :as fixture])
(import '[java.awt.image BufferedImage] '[javax.imageio ImageIO])

(defn harness [symbol] @(ns-resolve 'tolglow.surface.push-staging-test symbol))
(def output (System/getenv "TOLGLOW_PREOPEN_CAPTURE"))

(defn capture-device! [kind]
  ((harness 'with-capture) kind :off {:capture-clock? true}
   (fn [{:keys [views commands runtime device delay-next time] :as capture}]
     (with-redefs-fn {#'show/device-command-wait-ms 1}
       (fn []
         (let [records (atom [])
               index (atom 0)
               observe! (fn [action bytes]
                          (let [view (peek @views)
                                image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)
                                owner (mapv (fn [{:keys [command ack]}]
                                              (assoc (select-keys command [:op :stage-id :stage-sequence :value])
                                                     :status (:status ack)))
                                            (subvec @commands @index))]
                            (reset! index (count @commands))
                            (when view
                              (transports/render-view! image view)
                              (ImageIO/write image "png" (io/file output (str (name kind) "-" (name action) ".png"))))
                            (swap! records conj
                                   {:action action :packets bytes :title (:title view)
                                    :stage-level ((harness 'stage-level) runtime)
                                    :commands owner
                                    :instance-levels (mapv #(get-in % [:params :level]) ((harness 'instances) runtime))})))
               receive! (fn [action & names]
                          (let [bytes (mapv harness names)]
                            (apply (harness 'send!) capture bytes)
                            (observe! action bytes)))]
           (reset! delay-next :cue-stage/open)
           (receive! :open-held 'shift-down 'pad-down 'shift-up)
           (receive! :touch-held 'touch-down)
           (show/tick! runtime (swap! time inc))
           (session/refresh! device)
           (observe! :open-admitted [])
           (receive! :turn-held 'detent)
           (receive! :pad-released 'pad-up 'touch-up)
           {:device kind :frames @records}))))))

(spit (io/file output "wire.json")
      (str (json/write-str {:devices (mapv capture-device! [:push-2 :push-3])}) "\n"))
