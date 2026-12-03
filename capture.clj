(require '[afterglow.control.devices.transports :as transports]
         '[tolglow.show :as show]
         '[tolglow.surface.push-2-display :as push-2-display]
         '[tolglow.surface.push-staging-test :as test])
(import '[java.awt.image BufferedImage] '[javax.imageio ImageIO])

(let [support 'tolglow.surface.push-staging-test
      harness (ns-resolve support 'with-capture)
      open-stage! (ns-resolve support 'open-stage!)
      send! (ns-resolve support 'send!)
      bytes #(deref (ns-resolve support %))
      directory (or (first *command-line-args*) ".")]
  (doseq [[kind renderer] [[:push-2 push-2-display/render-view!] [:push-3 transports/render-view!]]]
    (harness kind :off
             (fn [{:keys [views commands runtime] :as capture}]
               (let [stage (open-stage! capture)
                     before (peek @views)
                     _ (apply send! capture (map bytes ['touch-down 'detent 'detent]))
                     during (peek @views)
                     _ (send! capture (bytes 'touch-up))
                     node (peek (:nodes (show/operator-history runtime)))
                     _ (send! capture (bytes 'pad-up))
                     after (peek @views)
                     instance (-> @(:state runtime) :model :instances vals first)]
                 (doseq [[phase view] [["staged" before] ["editing" during] ["launched" after]]]
                   (let [image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)]
                     (renderer image view)
                     (ImageIO/write image "png" (java.io.File. directory (str (name kind) "-" phase ".png")))))
                 (spit (str directory "/" (name kind) ".edn")
                       (pr-str {:device kind
                                :opening (select-keys stage [:stage-id :sequence :cue-id :params])
                                :editing-view (select-keys during [:stage-id :title :stage-status :touched-parameter :parameters])
                                :history (select-keys node [:id :actor :before :after :stage-id])
                                :launched (select-keys instance [:id :phase :params :cue-id])
                                :commands (mapv (fn [{:keys [command ack authority]}]
                                                  {:command (select-keys command [:op :stage-id :stage-sequence :source
                                                                                  :param :sequence :value :gesture-id :last-sequence])
                                                   :ack (select-keys ack [:status :history-cursor :instance-id :stage-id])
                                                   :actor (:operator-id authority)}) @commands)})))))))
(shutdown-agents)
