(require '[afterglow.control.devices.transports :as transports]
         '[clojure.java.io :as io]
         '[tolglow.application :as app]
         '[tolglow.demo :as demo]
         '[tolglow.studio.display :as browser]
         '[tolglow.surface.push-2-display :as native]
         '[tolglow.transit :as transit])
(import '[java.awt.image BufferedImage] '[java.security MessageDigest] '[java.util HexFormat] '[javax.imageio ImageIO])

(defn png! [^BufferedImage frame file]
  (assert (= [960 160] [(.getWidth frame) (.getHeight frame)]))
  (ImageIO/write frame "png" file))

(defn sha256 [source]
  (with-open [stream (io/input-stream source)]
    (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") (.readAllBytes stream)))))

(let [[snapshot-file directory] *command-line-args*
      frames (transit/decode (slurp snapshot-file))
      output (io/file directory)
      image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)
      destination (volatile! nil)
      wayang (transports/wayang-display {:renderer! (native/renderer)
                                        :backend {:open! (constantly image)
                                                  :send! #(png! image @destination)
                                                  :close! (fn [])}})
      host (app/start! {:init {:components [:show] :modules [:web-server]}
                        :show {:model (demo/model) :workspace-options nil :recovery false}
                        :web-server {:host "127.0.0.1" :port 0}})]
  (try
    (.mkdirs output)
    (let [port (get-in host [:application :modules :web-server :port])
          origin (str "http://127.0.0.1:" port)
          worker (browser/process-capture {:url (str origin "/push-display")
                                            :browser-executable (or (System/getenv "CHROMIUM_PATH") "/usr/bin/chromium")
                                            :startup-timeout-ms 30000 :capture-timeout-ms 8500})
          _ (doseq [asset ["studio/js/main.js" "studio/push-display.css"]]
              (let [local (sha256 (io/resource asset))
                    served (sha256 (.toURL (java.net.URI/create (str origin "/" asset))))]
                (assert (= local served) (str "Stale asset " asset))
                (prn {:asset asset :sha256 served})))
          native-handle ((:open! wayang))]
      (try
        (let [browser-handle ((:open! worker))]
          (try
            (doseq [{:keys [device step view]} frames]
              (let [file (io/file output (str (name device) "-" (name step) ".png"))]
                (if (= :push-2 device)
                  (do (vreset! destination file) ((:render! wayang) native-handle view))
                  (png! ((:capture! worker) browser-handle view) file))
                (prn {:device device :step step :size [960 160] :file (.getName file)})))
            (finally ((:close! worker) browser-handle))))
        (finally ((:close! wayang) native-handle))))
    (finally (app/stop! host) (shutdown-agents))))
