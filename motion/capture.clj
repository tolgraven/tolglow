(require '[afterglow.control.devices.session :as session]
         '[afterglow.control.devices.transports :as transports]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.surface.push-staging-test])
(import '[java.awt.image BufferedImage] '[javax.imageio ImageIO])

(defn fixture [name] @(ns-resolve 'tolglow.surface.push-staging-test name))

(defn render-frame! [output file-name view]
  (let [image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)]
    (transports/render-view! image view)
    (ImageIO/write image "png" (io/file output file-name))))

(defn capture-device! [kind output]
  (let [result (atom nil)]
    ((fixture 'with-dimmer-capture) kind {:staged-cue-launch nil}
     (fn [{:keys [runtime device time commands views midi-sent packets] :as capture}]
       (let [observations (atom [])
             observe! (fn [action bytes]
                        (apply (fixture 'send!) capture bytes)
                        (session/refresh! device)
                        (let [history (show/operator-history runtime)
                              frame (when (= :push-2 kind) (format "frame-%02d.png" (count @observations)))]
                          (when frame (render-frame! output frame (peek @views)))
                          (swap! observations conj {:action action :input bytes :frame frame
                                                    :level ((fixture 'live-level) runtime)
                                                    :dimmer (peek @packets) :cursor (:current-id history)
                                                    :position (:position history) :display-title (:title (peek @views))})))
             press [(fixture 'undo-down) (fixture 'undo-up)]
             shifted (into [(fixture 'shift-down)] (conj press (fixture 'shift-up)))
             edit [(fixture 'touch-down) (fixture 'detent) (fixture 'touch-up)]
             alt-edit (vec (concat (pop edit) [(fixture 'detent) (peek edit)]))]
         (observe! "Launch a running cue" [(fixture 'pad-down) (fixture 'pad-up)])
         (observe! "Commit one knob turn" edit)
         (observe! "Undo from Push" press)
         (observe! "Redo the only branch from Push" shifted)
         (observe! "Return to the common step" press)
         (observe! "Commit an alternate edit" alt-edit)
         (observe! "Undo to the branch point" press)
         (let [before (count @commands)]
           (observe! "Attempt redo with two children" shifted)
           (assert (= before (count @commands)))
           (assert (= "Choose a redo branch in Studio" (:title (peek @views)))))
         (assert (= 200 (first ((fixture 'studio-history!) runtime "history/select" 1))))
         (observe! "Apply the original alternate through Studio" [])
         (show/tick! runtime (swap! time + 1600))
         (session/refresh! device)
         (when (= :push-2 kind) (render-frame! output "frame-09.png" (peek @views)))
         (let [lights (filterv #(= [0xb0 119] (vec (take 2 %))) @midi-sent)
               output-levels (mapv :dimmer @observations)
               status (session/snapshot device)]
           (assert (= [[0xb0 119 127] [0xb0 119 0]] lights))
           (assert (= [64 96 64 96 64 128 64 64 96] output-levels))
           (assert (empty? (:errors status)))
           (reset! result {:device kind :observations @observations :undo-light-packets lights
                           :packets-captured (count @packets) :errors (:errors status)
                           :history-node-parents (mapv :parent-id (:nodes (show/operator-history runtime)))
                           :history-owner-acks (into [] (comp (filter #(#{:history/undo :history/redo :history/select} (get-in % [:command :op])))
                                                              (map (fn [{:keys [command ack]}]
                                                                     {:command (select-keys command [:op :source :expected-cursor :expected-history-position :node-id])
                                                                      :status (:status ack)}))) @commands)})))))
    @result))

(let [output (System/getenv "TOLGLOW_PUSH_HISTORY_ARTIFACT")
      sha (System/getenv "TOLGLOW_PUSH_HISTORY_HEAD")
      companion (System/getenv "TOLGLOW_PUSH_HISTORY_COMPANION")
      devices (mapv #(capture-device! % output) [:push-2 :push-3])]
  (spit (io/file output "receipt.json") (str (json/write-str {:tolglow sha :afterglow companion :devices devices}) "\n"))
  (println "Captured both translated controllers, their real owner receipts, MIDI LEDs, and DMX dimmers."))
