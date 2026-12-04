(ns tolglow.studio.audio-lfo-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            [re-frame.db :as db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.audio-lfo-drafts :as drafts]
            [tolglow.studio.knobs :as knobs]
            [tolglow.studio.projection :as projection]
            [tolglow.transit :as wire]
            [tolglow.studio.audio-lfo :as audio-lfo]))

(deftest the-form-reads-the-projected-configuration
  (let [config {:band "low-mid" :extract "cycle" :window {:bars 2} :morph {:bars 0.5}
                :smoothing 0.25 :on-silence "release" :name "Guitar"}]
    (is (= {:band "low-mid" :extract "cycle" :window "bars-2" :morph "bars-1/2" :smoothing "0.25" :on-silence "release"}
           (audio-lfo/form-of config)))
    (testing "custom periods display their actual duration"
      (is (= "current" (:window (audio-lfo/form-of {:window {:bars 3}}))))
      (is (= ["current" "1.0001 beats"] (first (audio-lfo/duration-choices audio-lfo/morphs {:beats 1.0001}))))
      (is (= ["current" "2.0001 bars"] (first (audio-lfo/duration-choices audio-lfo/morphs {:bars 2.0001}))))
      (is (= ["current" "3 bars"] (first (audio-lfo/duration-choices audio-lfo/windows {"bars" 3}))))
      (is (= audio-lfo/morphs (audio-lfo/duration-choices audio-lfo/morphs {"bars" 2}))))))

(deftest a-form-becomes-the-same-command-the-repl-sends
  (is (= {:fields {:lfo-id :guitar
                   :config {:band :low-mid :extract :cycle :window {:bars 2} :morph {:bars 0.5}
                            :smoothing 0.25 :on-silence :release}}}
         (audio-lfo/configure-payload "guitar" {:band "low-mid" :extract "cycle" :window "bars-2" :morph "bars-1/2"
                                                :smoothing "0.25" :on-silence "release"})))
  (is (re-find #"Smoothing" (:error (audio-lfo/configure-payload "guitar" {:smoothing "2"})))))

(deftest apply-preserves-unedited-owner-fields
  (is (= {:fields {:lfo-id :guitar :config {:smoothing 0}}}
         (audio-lfo/configure-payload "guitar" {:smoothing "0"})))
  (is (= {:fields {:lfo-id :guitar :config {:on-silence :release}}}
         (audio-lfo/configure-payload "guitar" {:window "current" :morph "current" :on-silence "release"})))
  (is (= {:fields {:lfo-id :guitar :config {:morph {:bars 2}}}}
         (audio-lfo/configure-payload "guitar" {:morph "bars-2"})))
  (is (= {} (get-in (audio-lfo/configure-payload "guitar" {}) [:fields :config]))))

(def show-identity {:runtime-id "test" :show-id :stage :epoch 1})

(defn- transition [initial event]
  (let [previous @db/app-db
        chain (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event)))]
    (try
      (reset! db/app-db initial)
      (:effects (interceptor/execute event chain))
      (finally (reset! db/app-db previous)))))

(defn- projected [db owner revision]
  (let [view (merge owner {:revision revision :frame-number revision
                           :audio-lfos [{:id :guitar :config {:window {:bars 3} :morph {:beats (/ 4 3)}
                                                              :on-silence :release}}]})]
    (:db (transition db [:studio/stream-frame "operator" "stream"
                         {:protocol projection/protocol :kind :full :identity owner :view view
                          :token (str (:runtime-id owner) "/" (:show-id owner) "/" (:epoch owner) "/" revision)}]))))

(defn- initial-view [] (projected {:session "operator" :stream-id "stream"} show-identity 1))

(defn- edit-field [db field value]
  (:db (transition db [::audio-lfo/edit-field show-identity :guitar field value])))

(defn- apply-edits [db] (transition db [::audio-lfo/apply show-identity :guitar]))

(defn- command-of [effects] (get-in effects [:fx 0 1]))

(defn- submitted [db] (get-in db (conj drafts/path :guitar)))

(defn- accepted [command revision]
  {:status "accepted" :command-id (get-in command [:fields :command-id])
   :show-id "stage" :epoch 1 :lfo-id "guitar" :revision revision})

(deftest apply-keeps-the-draft-until-the-acknowledged-revision
  (let [drafted (edit-field (initial-view) :smoothing "0.4")
        sent (apply-edits drafted)
        command (command-of sent)
        editing (edit-field (:db sent) :smoothing "0.6")
        acknowledged (:db (transition editing (conj (:on-success command) (accepted command 3))))]
    (is (= :audio-lfo/configure (:op command)))
    (is (= {:lfo-id :guitar :show-id :stage :config {:smoothing 0.4}}
           (dissoc (:fields command) :command-id)))
    (is (= {:smoothing "0.4"} (:edits (submitted (:db sent)))))
    (is (nil? (command-of (apply-edits editing))))
    (is (drafts/pending? (submitted acknowledged)))
    (is (drafts/pending? (submitted (projected acknowledged show-identity 2))))
    (let [installed (projected acknowledged show-identity 3)]
      (is (nil? (:pending (submitted installed))))
      (is (= {:smoothing "0.6"} (:edits (submitted installed))))
      (is (= {:smoothing 0.6} (get-in (command-of (apply-edits installed)) [:fields :config]))))))

(deftest a-projection-that-arrives-before-its-ack-still-settles-the-draft
  (let [sent (apply-edits (edit-field (initial-view) :band "high"))
        command (command-of sent)
        installed (projected (:db sent) show-identity 3)
        finished (:db (transition installed (conj (:on-success command) (accepted command 3))))]
    (is (= {:band "high"} (:edits (submitted installed))))
    (is (nil? (submitted finished)))
    (is (nil? (command-of (apply-edits finished))))))

(deftest a-refused-or-unconfirmed-apply-keeps-edits-for-retry
  (let [sent (apply-edits (edit-field (initial-view) :band "high"))
        first-command (command-of sent)
        refused (:db (transition (:db sent) (conj (:on-failure first-command) "Band declined")))
        uncertain (:db (transition (:db sent) (:on-uncertain first-command)))
        retry (apply-edits uncertain)
        retry-command (command-of retry)
        revised (apply-edits (edit-field uncertain :extract "cycle"))]
    (is (= {:band "high"} (:edits (submitted refused))))
    (is (= "Band declined" (:error (submitted refused))))
    (is (nil? (:pending (submitted refused))))
    (is (= {:band "high"} (:edits (submitted uncertain))))
    (is (not (drafts/pending? (submitted uncertain))))
    (is (re-find #"not confirmed" (:error (submitted uncertain))))
    (is (= (:fields first-command) (:fields retry-command)))
    (is (not= (:on-success first-command) (:on-success retry-command)))
    (is (= (:db retry) (:db (transition (:db retry) (conj (:on-failure first-command) "Late reply")))))
    (is (= {:band :high :extract :cycle} (get-in (command-of revised) [:fields :config])))
    (is (not= (get-in first-command [:fields :command-id]) (get-in (command-of revised) [:fields :command-id])))))

(deftest every-part-of-show-identity-scopes-drafts-and-in-flight-replies
  (let [edited (edit-field (initial-view) :band "high")
        sent (apply-edits edited)
        command (command-of sent)]
    (doseq [other [(assoc show-identity :runtime-id "replacement")
                   (assoc show-identity :show-id :other)
                   (assoc show-identity :epoch 2)]]
      (let [fresh (projected edited other 3)
            fresh-with-pending (projected (:db sent) other 3)]
        (is (nil? (submitted fresh)))
        (is (nil? (submitted fresh-with-pending)))
        (is (nil? (command-of (apply-edits fresh))))
        (is (= fresh (:db (transition fresh [::audio-lfo/edit-field show-identity :guitar :band "mid"]))))
        (is (= fresh-with-pending
               (:db (transition fresh-with-pending (conj (:on-failure command) "Old show reply")))))))))

(deftest returning-to-the-custom-period-follows-the-next-owner-update
  (is (= {:band "sub"} (audio-lfo/edit-form {:band "sub" :morph "bars-2"} :morph "current")))
  (let [ratio (wire/->BeatFraction "9007199254740993" "9007199254740992")]
    (is (nil? (audio-lfo/duration-key audio-lfo/morphs {:beats ratio})))
    (is (= "9007199254740993/9007199254740992 beats" (audio-lfo/window-label {:beats ratio}))))
  (is (= "bars-1/2" (audio-lfo/duration-key audio-lfo/morphs {:bars (wire/->BeatFraction "1" "2")}))))

(deftest window-labels-read-as-music
  (is (= "1 bar" (audio-lfo/window-label {:bars 1})))
  (is (= "4/3 beats" (audio-lfo/window-label {:beats (wire/->BeatFraction "4" "3")})))
  (is (= "2 beats" (audio-lfo/window-label {"beats" 2})))
  (is (= "—" (audio-lfo/window-label nil))))

(deftest new-ids-come-from-the-name-and-stay-unique
  (is (= "bass-shape" (audio-lfo/new-lfo-id "Bass Shape" [])))
  (is (= "bass-shape-2" (audio-lfo/new-lfo-id "Bass shape" [{:id "bass-shape"}])))
  (is (= "kick-band" (audio-lfo/new-lfo-id "kick/band" []))))

(deftest traces-scale-into-the-chart-box
  (is (nil? (audio-lfo/trace-points [0.5] false)) "one point is no trace")
  (is (= "0.00,38.00 50.00,20.00 100.00,2.00" (audio-lfo/trace-points [0.0 0.5 1.0] false)))
  (testing "signed source samples centre on zero and fill the height at their peak"
    (let [points (audio-lfo/trace-points [0.0 0.25 -0.25] true)]
      (is (= ["0.00,20.00" "50.00,2.00" "100.00,38.00"] (str/split points #" ")))))
  (is (= "0.00,38.00 100.00,2.00" (audio-lfo/trace-points [0.0 js/NaN 1.0] false)) "non-finite samples are dropped"))

(deftest a-knob-set-morph-time-stays-in-the-form
  (let [config {:band "bass" :extract "envelope" :window {:bars 1} :morph {:beats (wire/->BeatFraction "4" "3")} :smoothing 0
                :on-silence "hold"}
        form (audio-lfo/form-of config)
        command (command-of (apply-edits (edit-field (initial-view) :smoothing "0.25")))]
    (is (= "current" (:morph form)))
    (is (= ["current" "4/3 beats"] (first (audio-lfo/duration-choices audio-lfo/morphs (:morph config)))))
    (is (= {:smoothing 0.25} (get-in command [:fields :config])))))

(deftest the-card-links-a-knob-with-the-same-knob-commands
  (let [lfo {:id "bass" :config {:name "Bass"}}
        choices (knobs/options [{:id "knob-1" :name "Sweep"} {:id "lift" :name "Lift"} {:id :lift :name "Lift"}])]
    (doseq [id ["lift" :lift]]
      (is (= [:knob/link {:knob-id id
                          :link {:id "bass-band" :destination {:kind :audio-lfo :lfo-id :bass :field :band}
                                 :range [:sub :high]}}]
             (audio-lfo/knob-link-payload lfo {:knob (knobs/choice-token id)} choices))))
    (is (= [:knob/create {:knob-id "knob-2" :name "Bass morph time"
                          :links [{:id "bass-morph" :destination {:kind :audio-lfo :lfo-id :bass :field :morph}
                                   :range [0.5 8] :quantize {:ratios :preferred}}]}]
           (audio-lfo/knob-link-payload lfo {:field "morph" :from "0.5" :knob "new"} choices)))
    (is (re-find #"Choose a knob" (:error (audio-lfo/knob-link-payload lfo {} choices))))
    (is (re-find #"different" (:error (audio-lfo/knob-link-payload lfo {:knob (knobs/choice-token "lift") :from "mid" :to "mid"} choices))))))

(deftest a-link-draft-and-reply-follow-the-owning-show
  (let [edited (:db (transition (initial-view) [::audio-lfo/edit-link show-identity :guitar :knob "new"]))
        sent (transition edited [::audio-lfo/link-knob show-identity :guitar])
        command (command-of sent)]
    (is (:typed? command))
    (is (= :knob/create (:op command)))
    (doseq [other [(assoc show-identity :runtime-id "replacement")
                   (assoc show-identity :show-id :other)
                   (assoc show-identity :epoch 2)]]
      (let [fresh (projected (:db sent) other 3)]
        (is (nil? (get-in fresh (conj drafts/link-path :guitar))))
        (is (nil? (command-of (transition fresh [::audio-lfo/link-knob show-identity :guitar]))))
        (is (= fresh (:db (transition fresh (conj (:on-failure command) "Retired show")))))))))

(deftest the-analysed-span-reads-as-the-repl-reports-it
  (is (= "beat 7.969 · guard 15.6 ms" (audio-lfo/analysed-label {:analysed-until-beat 7.96875 :tail-guard {:beats 0.03125 :ms 15.625}})))
  (is (= "beat 7.875 · guard 60.0 ms (clamped)"
         (audio-lfo/analysed-label {:analysed-until-beat 7.875 :tail-guard {:beats 0.07 :ms 60.0 :clamped? true}})))
  (is (= "beat 8.000" (audio-lfo/analysed-label {:analysed-until-beat 8.0})) "an envelope reads its whole window")
  (is (= "—" (audio-lfo/analysed-label nil))))
