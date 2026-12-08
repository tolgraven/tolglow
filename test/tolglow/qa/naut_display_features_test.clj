(ns tolglow.qa.naut-display-features-test
  "Runs check 8 of the Naut kit with a replay USB backend and an injected
  capture in place of headless Chromium. The real projection, device
  sessions, overlays, browser catalog and shared sink all run."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [tolglow.qa.naut-display-features :as features]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.display :as display])
  (:import [java.awt.image BufferedImage]
           [java.util.concurrent ArrayBlockingQueue TimeUnit]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [javax.imageio ImageIO]))

(deftest every-state-is-presented-through-one-claim
  (let [opens (atom 0) closes (atom 0) writes (atom 0)
        out-dir (.toFile (Files/createTempDirectory "naut-check-8-" (make-array FileAttribute 0)))
        image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)
        receipt (try
                  (features/display-features!
                    {:bus 1 :address 12 :port 0 :hold-ms 300 :out-dir out-dir
                     :backend {:open! (fn [_] (swap! opens inc) {:descriptor {:replay true}})
                               :write! (fn [_ _] (swap! writes inc))
                               :close! (fn [_] (swap! closes inc))}
                     :capture {:open! (constantly :capture) :close! (fn [_])
                               :capture! (constantly image)}})
                  (finally (doseq [file (reverse (file-seq out-dir))] (io/delete-file file true))))
        by-id (into {} (map (juxt :state identity)) (:states receipt))]
    (is (= [1 1] [@opens @closes]) "one claim for every session")
    (is (pos? @writes))
    (is (= (mapv :id (features/states 300)) (mapv :state (:states receipt))))
    (is (= :presented (:verdict receipt)) (pr-str (:timetable receipt)))
    (is (every? #(pos? (:captured-frames %)) (:states receipt)))
    (is (every? #(pos? (get-in % [:transfers :payload])) (:states receipt)))
    (is (true? (get-in by-id [:variation-full :early-press :params-unchanged?]))
        "a pad pressed before the overlay was presented changes nothing")
    (is (seq (get-in by-id [:variation-full :presented-press :changed])) "the presented pad applies a variation")
    (is (true? (get-in by-id [:recent-states :closed?])) "Up after the recent states closes the overlay")
    (is (not= (get-in by-id [:ratio-chooser :chosen :period-before])
              (get-in by-id [:ratio-chooser :chosen :period-after])))
    (is (= ["Naut rehearsal" "Naut tour"]
           (sort (map #(re-find #"Naut \w+" %) (get-in by-id [:browser-shows :view :catalog :rows])))))
    (is (some #(re-find #"\[selected\]" %) (get-in by-id [:browser-back :view :catalog :rows])))
    (is (= :effect (get-in by-id [:browser-effects :view :catalog :kind])))
    (doseq [[state touches encoders] [[:room-untouched #{} []]
                                      [:room-one-touch #{:level} ["encoder-2"]]
                                      [:room-two-touch #{:level :width} ["encoder-2" "encoder-4"]]]]
      (let [{:keys [view device-touches]} (get by-id state)]
        (is (= :simulator (:display-mode view)) (name state))
        (is (true? (:scene? view)) (name state))
        (is (true? (:room-parameter-overlay? view)) (name state))
        (is (= touches (set (:touched view))) (name state))
        (is (= encoders device-touches) (name state))))
    (is (= :color-pads (get-in by-id [:room-color-palette :view :overlay :layout])))
    (is (= [:level] (get-in by-id [:room-after-palette :view :touched])))
    (is (true? (get-in by-id [:room-after-palette :view :scene?])))
    (is (= [:level :width] (get-in by-id [:parameters-two-touch :view :touched])))))

(deftest qualification-requires-completed-frames-and-observed-behavior
  (let [out-dir (.toFile (Files/createTempDirectory "naut-frame-evidence-" (make-array FileAttribute 0)))
        pending (atom nil)
        submitted (ArrayBlockingQueue. 1)
        presented (atom nil)
        forwarded (atom [])
        shared (features/shared-sink
                 {:open! (constantly :usb)
                  :close! (fn [_])
                  :render-with-receipt! (fn [_ _ receipt]
                                          (reset! pending receipt)
                                          (.offer submitted true))})
        transport ((#'features/observed-transport display/transport presented)
                    {:sink (:sink shared) :presentation-receipts? true
                     :presented! #(swap! forwarded conj (get-in % [:cue :name]))
                     :capture {:open! (constantly :capture) :close! (fn [_])
                               :capture! (fn [_ {:keys [rgb]}]
                                           (when rgb
                                             (doto (BufferedImage. 2 2 BufferedImage/TYPE_INT_RGB)
                                               (.setRGB 0 0 rgb))))}})
        handle ((:open! transport))
        ctx {:shared shared :presented presented :out-dir out-dir
             :stats (atom {:header-transfers 0 :payload-transfers 0 :bytes 0 :errors []})}
        submit! (fn [cue rgb]
                  ((:render! transport) handle {:cue {:name cue} :rgb rgb})
                  (when-not (.poll submitted 5 TimeUnit/SECONDS)
                    (throw (ex-info "No frame submitted to the fake USB sink" {:cue cue}))))
        complete! (fn [] (when-let [receipt (first (reset-vals! pending nil))] (receipt)))
        run! (fn [id cue enter! options]
               (#'features/run-state! ctx (merge {:id id :hold-ms 0 :timeout-ms 10
                                                :expect #(= cue (get-in % [:cue :name]))
                                                :enter! (fn [_] (enter!) {})}
                                               options)
                 0))
        red (unchecked-int 0xffff0000)
        green (unchecked-int 0xff00ff00)
        blue (unchecked-int 0xff0000ff)]
    (try
      (testing "A replacement without transfer completion cannot supply the evidence PNG"
        (let [receipt (run! :shown "matched"
                           (fn []
                             (submit! "dropped" red)
                             (is (nil? @presented))
                             (is (zero? @(:renders shared)))
                             (submit! "matched" green)
                             (complete!)
                             (submit! "pending" blue))
                           {})]
          (is (= :shown (:verdict receipt)))
          (is (= "matched" (get-in receipt [:view :cue])))
          (is (= ["matched"] @forwarded))
          (is (= 1 (:captured-frames receipt)))
          (is (= green (.getRGB (ImageIO/read (io/file (:png receipt))) 0 0)))))
      (testing "A completion from an earlier state cannot satisfy the new state"
        (let [receipt (run! :earlier "pending" complete! {})]
          (is (= :not-reached (:verdict receipt)))
          (is (nil? (:png receipt)))
          (is (= :partial (#'features/check-verdict [receipt] [])))))
      (testing "A missing completion has no screenshot evidence"
        (let [receipt (run! :missing "unsent" #(submit! "unsent" red) {})]
          (is (= :not-reached (:verdict receipt)))
          (is (nil? (:view receipt)))
          (is (nil? (:png receipt)))))
      (testing "A missing image, false behavioral evidence, or follow-up exception fails the check"
        (let [no-image (run! :no-image "no-image" #(do (submit! "no-image" nil) (complete!)) {})
              show-view! #(do (submit! "matched" green) (complete!))
              bad-action (run! :bad-action "matched" show-view!
                               {:after! (fn [_ _] {:closed? false})
                                :verify {:overlay-closed #(true? (:closed? %))}})
              thrown (run! :thrown "matched" show-view!
                            {:after! (fn [_ _] (throw (ex-info "Follow-up failed" {})))})]
          (is (string? (:png-error no-image)))
          (is (= [:overlay-closed] (:behavior-failures bad-action)))
          (is (re-find #"Follow-up failed" (:after-error thrown)))
          (doseq [receipt [no-image bad-action thrown]]
            (is (= :failed (:verdict receipt)))
            (is (= :failed (#'features/check-verdict [receipt] []))))))
      (finally
        ((:close! transport) handle)
        ((:close! shared))
        (doseq [file (reverse (file-seq out-dir))] (io/delete-file file true))))))

(deftest usb-claim-failure-releases-the-listener-and-runtime
  (let [calls (atom [])
        listener (atom nil)
        listen! studio/listen!
        out-dir (.toFile (Files/createTempDirectory "naut-claim-failure-" (make-array FileAttribute 0)))]
    (try
      (let [receipt (with-redefs [studio/listen! (fn [runtime options]
                                                   (let [web (listen! runtime options)]
                                                     (reset! listener [runtime web])
                                                     (update web :stop! (fn [stop!]
                                                                          (fn [] (stop!) (swap! calls conj :studio-stop))))))]
                      (features/display-features!
                        {:bus 1 :address 12 :port 0 :out-dir out-dir
                         :backend {:open! (fn [_]
                                            (swap! calls conj :usb-open)
                                            (throw (ex-info "Push 3 USB interface is busy" {:libusb-code -6})))
                                   :write! (fn [& _] (swap! calls conj :usb-write))
                                   :close! (fn [_] (swap! calls conj :usb-close))}}))
            [runtime] @listener]
        (is (= :failed (:verdict receipt)))
        (is (= {:stage :usb-claim :class "clojure.lang.ExceptionInfo"
                :message "Push 3 USB interface is busy" :data "{:libusb-code -6}"}
               (:failure receipt)))
        (is (= [:usb-open :studio-stop] @calls))
        (is (false? @(:running runtime))))
      (finally
        (when-let [[runtime web] @listener]
          (when-not (some #{:studio-stop} @calls) ((:stop! web)))
          (when @(:running runtime) (show/stop! runtime)))
        (doseq [file (reverse (file-seq out-dir))] (io/delete-file file true))))))
