(ns tolglow.authoring.independent-1053-test
  (:require [afterglow.control.devices.session :as session]
            [afterglow.control.display :as presentation]
            [clojure.test :refer [deftest is]]
            [tolglow.authoring.variation-control-test :as existing]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.access :as access]))

(def select-a [0x91 13 96])
(def select-b [0x92 14 96])
(def release-a [0x81 13 0])
(def release-b [0x82 14 0])
(def encoder-touch [0x98 9 127])
(def encoder-lift [0x88 9 0])

(defn editor [runtime mode param]
  (#'existing/ratio-pad-session
   runtime :mpe {}
   {:zone {:manager-channel 0 :member-channels [1 2 3]}
    :mpe-note-cells {13 [5 3] 14 [1 0] 15 [2 6]}
    :cue-gestures? mode
    :layout {:pads {[5 3] {:channel 5 :note 70}
                    [1 0] {:channel 5 :note 71}
                    [2 6] {:channel 5 :note 72}}
             :encoder-touches {:edited {:channel 8 :note 9}}
             :encoders {:edited {:channel 8 :controller 19}}
             :buttons {:cycle {:channel 4 :controller 28}}}
    :encoder-bindings {:edited {:param param}}
    :pad-leds {:palette {21 [0.14 0.14 0.14] 22 [0.86 1 0.72] 23 [0 0.25 1]}}}))

(defn model [runtime]
  (#'existing/model runtime))

(defn history [runtime]
  (get-in (model runtime) [:control :edit-history]))

(defn undo! [runtime]
  (let [listener (access/listener-handler (studio/handler runtime) {})
        {:keys [identity current-id position]} (#'existing/studio-history listener)
        [status reply] (#'existing/post runtime listener "/api/command"
                         {:op :history/undo :runtime-id (first identity)
                          :expected-epoch (peek identity) :expected-cursor current-id
                          :expected-history-position position})]
    [status (:status reply) (:history-cursor reply)]))

(deftest stale-presentation-swallows-owned-notes
  (doseq [mode [false true]]
    (let [runtime (show/create-runtime {:model (#'existing/color-pad-model) :workspace-options nil})]
      (try
        (let [{id :instance-id} (#'existing/submit! runtime {:op :cue/launch :cue-id :ember})
              {:keys [device packet! view present! overlay midi-packets]} (editor runtime mode :gradient)
              draft #(:draft (overlay))
              value #(get-in (model runtime) [:instances id :params :gradient])
              original (value)]
          (packet! encoder-touch)
          (is (= [[0x90 71 21] [0x90 72 22] [0x90 70 23]] @midi-packets))
          (let [stale (view)]
            (packet! encoder-lift)
            (present!)
            (packet! encoder-touch)
            (presentation/presented! stale)
            (packet! select-a)
            (packet! [0xe1 127 127])
            (is (= original (value) (draft)))
            (present!)
            (packet! select-a)
            (packet! [0xb1 74 40])
            (is (= original (draft)) "An early note still owns its physical release")
            (packet! release-a))
          (packet! select-a)
          (packet! select-b)
          (let [initial (draft)]
            (packet! [0xd1 127])
            (packet! [0xa1 13 127])
            (packet! [0xe1 127 127])
            (packet! [0xb1 74 32])
            (is (not= (first initial) (first (draft))))
            (is (= (second initial) (second (draft))))
            (is (= [0.0 1.0] (mapv :position (draft))))
            (packet! [0xd1 0])
            (packet! [0xa2 14 80])
            (is (= (second initial) (second (draft))))
            (let [first-motion (draft)]
              (packet! select-a)
              (is (= first-motion (draft)))
              (packet! [0xb1 74 96])
              (is (not= (first first-motion) (first (draft))))
              (is (= (second first-motion) (second (draft)))))
            (is (= original (value)))
            (is (nil? (:cursor (history runtime)))))
          (let [commit (draft)]
            (packet! encoder-lift)
            (is (= commit (value)))
            (is (= 2 (count (:nodes (history runtime)))))
            (is (= [[0x80 71 0] [0x80 72 0] [0x80 70 0]] (take-last 3 @midi-packets)))
            (is (= [200 :accepted 0] (undo! runtime)))
            (is (= original (value)))
            (present!)
            (packet! select-b)
            (packet! [0xb2 74 18])
            (packet! release-a)
            (packet! release-b)
            (is (= #{id} (set (keys (:instances (model runtime))))) "Still-held palette pad must not launch after the return receipt")
            (is (= original (value)))
            (is (= 2 (count (:nodes (history runtime)))))
            (packet! select-b)
            (packet! release-b)
            (is (some #(= :merlot (:cue-id %)) (vals (:instances (model runtime)))))
            (is (empty? (:errors (session/snapshot device))))
            (println (pr-str {:routing mode :arm :gradient :commit commit
                              :after-undo (value) :fresh-pad-launched true}))))
        (finally (show/stop! runtime))))))

(deftest single-color-does-not-follow-abandoned-voice
  (doseq [mode [false true]]
    (let [runtime (show/create-runtime {:model (#'existing/color-pad-model) :workspace-options nil})]
      (try
        (let [{id :instance-id} (#'existing/submit! runtime {:op :cue/launch :cue-id :ember})
              {:keys [device packet! present! overlay]} (editor runtime mode :tint)
              draft #(:draft (overlay))
              value #(get-in (model runtime) [:instances id :params :tint])
              original (value)
              select-colored [0x92 15 96]
              release-colored [0x82 15 0]]
          (packet! encoder-touch)
          (present!)
          (packet! select-a)
          (packet! [0xe1 127 127])
          (packet! [0xb1 74 48])
          (packet! select-colored)
          (let [latest (draft)]
            (packet! [0xe1 0 0])
            (packet! [0xb1 74 19])
            (packet! release-a)
            (is (= latest (draft))))
          (let [before (draft)]
            (packet! [0xe2 0 0])
            (is (not= before (draft)) "Glide changes the new colored swatch")
            (let [hue (draft)]
              (packet! [0xb2 74 46])
              (is (not= hue (draft)) "Slide changes lightness independently"))
            (packet! [0xd2 127])
            (is (not= before (draft)))
            (is (= original (value)))
            (let [candidate (draft)
                  replacement [0.2 0.3 0.4]
                  reply (show/submit! runtime {:op :param/set :instance-id id :param :tint :value replacement})]
              (packet! encoder-lift)
              (is (= :accepted (:status @reply)))
              (is (= :stale-color-pad (get-in (session/snapshot device) [:last-ack :code])))
              (is (= replacement (value)))
              (is (nil? (:cursor (history runtime))))
              (present!)
              (packet! release-colored)
              (packet! encoder-touch)
              (present!)
              (packet! select-colored)
              (packet! [0xb2 74 46])
              (packet! [0xe2 0 0])
              (is (= candidate (draft)))
              (packet! encoder-lift)
              (is (= candidate (value)))
              (is (= 2 (count (:nodes (history runtime)))))
              (is (= [200 :accepted 0] (undo! runtime)))
              (is (= replacement (value)))
              (packet! release-colored)
              (is (empty? (:errors (session/snapshot device))))
              (println (pr-str {:routing mode :arm :single-color :capture candidate
                                :after-undo (value) :queued-command :stale-color-pad})))))
        (finally (show/stop! runtime))))))

(defn -main [& [arm]]
  (try
    (let [vars (if (= arm "dependency-red")
                 [#'stale-presentation-swallows-owned-notes]
                 [#'stale-presentation-swallows-owned-notes #'single-color-does-not-follow-abandoned-voice
                  #'existing/push-3-gradient-pads-share-one-presented-palette-and-one-studio-undo
                  #'existing/push-3-color-pads-commit-the-last-choice-and-respect-a-queued-write
                  #'existing/push-3-mpe-gradient-owns-rotating-pad-voices-until-their-release])
          failures (ref nil)]
      (binding [clojure.test/*report-counters* (ref clojure.test/*initial-report-counters*)]
        (clojure.test/test-vars vars)
        (let [counts @clojure.test/*report-counters*]
          (println (pr-str {:counts counts}))
          (dosync (ref-set failures (+ (:fail counts) (:error counts))))))
      (when (pos? @failures)
        (throw (ex-info "Push editor capture failures" {:count @failures}))))
    (finally (shutdown-agents))))
