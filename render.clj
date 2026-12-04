(require '[clojure.java.io :as io]
         '[tolglow.application :as app]
         '[tolglow.demo :as demo]
         '[tolglow.studio.display :as display]
         '[tolglow.surface.push-2-display :as wayang]
         '[tolglow.transit :as transit])
(import '[java.awt.image BufferedImage] '[javax.imageio ImageIO])

(defn capture! [view native? worker handle out]
  (let [^BufferedImage frame (if native?
                               (wayang/render-view! (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB) view)
                               ((:capture! worker) handle view))]
    (assert (= [960 160] [(.getWidth frame) (.getHeight frame)]))
    (ImageIO/write frame "png" out)))

(let [[snapshots directory] *command-line-args*
      frames (transit/decode (slurp snapshots))
      out (io/file directory)
      host (app/start! {:init {:components [:show] :modules [:web-server]}
                        :show {:model (demo/model) :workspace-options nil :recovery false}
                        :web-server {:host "127.0.0.1" :port 0}})]
  (try
    (.mkdirs out)
    (let [port (get-in host [:application :modules :web-server :port])
          worker (display/process-capture {:url (str "http://127.0.0.1:" port "/push-display")
                                            :browser-executable (or (System/getenv "CHROMIUM_PATH") "/usr/bin/chromium")
                                            :startup-timeout-ms 30000 :capture-timeout-ms 8500})
          handle ((:open! worker))]
      (try
        (doseq [{:keys [device step view committed]} frames]
          (let [native? (= :push-2 device)
                overlay (:pad-overlay view)]
            (capture! view native? worker handle (io/file out (str (name device) "-" (name step) ".png")))
            (prn {:device device :step step :committed committed :layout (:layout overlay)
                  :current (:current-period overlay) :staged (:pending-period overlay)
                  :selected (some (fn [cell] (when (:selected? cell) (:position cell))) (:cells overlay))})))
        (finally ((:close! worker) handle))))
    (finally (app/stop! host) (shutdown-agents))))
