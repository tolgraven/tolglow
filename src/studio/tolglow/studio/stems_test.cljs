(ns tolglow.studio.stems-test
  (:require [cljs.reader :as reader]
            [cljs.test :refer-macros [deftest is testing]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [reagent.core :as reagent]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [tolglow.audio.stem-routes :as stem-routes]
            [tolglow.studio.connections :as connections]
            [tolglow.studio.patchbay :as patchbay]
            [tolglow.studio.stems :as stems]))

(deftest stem-rows-round-trip-through-the-capture-configuration
  (let [config {:stems [{:id "kick" :channel 1 :preset "kick"} {:id "bass-di" :channel 3}]}]
    (is (= [{:id "kick" :channel "1" :preset "kick"} {:id "bass-di" :channel "3" :preset "full"}]
           (stems/form-rows config)))
    (is (= [{:id :kick :channel 1 :preset :kick} {:id :bass-di :channel 3 :preset :full}]
           (stems/payload (stems/form-rows config) 4)))
    (is (nil? (stems/payload [] 4)))
    (doseq [[rows message] [[[{:id "Kick" :channel "1"}] #"lowercase"]
                            [[{:id "kick" :channel "5"}] #"channel from 1 to 4"]
                            [[{:id "kick" :channel "1"} {:id "kick" :channel "2"}] #"its own name"]]]
      (is (re-find message (try (stems/payload rows 4) "" (catch :default e (.-message e))))))))

(deftest detector-overrides-set-from-the-repl-survive-a-studio-restart
  (let [config {:stems [{:id "guitar" :channel 4 :preset "guitar" :rise-db 4.0 :min-interval {:beats 0.25}}]}
        rows (stems/form-rows config)]
    (is (= [{:id "guitar" :channel "4" :preset "guitar" :overrides {:rise-db 4.0 :min-interval {:beats 0.25}}}] rows))
    (is (= [{:id :guitar :channel 4 :preset :guitar :rise-db 4.0 :min-interval {:beats 0.25}}]
           (stems/payload rows 4)))
    (testing "changing the instrument keeps the explicit settings"
      (is (= :keys (:preset (first (stems/payload (assoc-in rows [0 :preset] "keys") 4)))))
      (is (= 4.0 (:rise-db (first (stems/payload (assoc-in rows [0 :preset] "keys") 4))))))))

(deftest the-audio-payload-carries-stems-for-a-multichannel-input
  (let [db {:connections {:inputs [] :audio-form (assoc connections/audio-defaults :input "system" :channels "4"
                                                        :input-channel "1"
                                                        :stems [{:id "kick" :channel "1" :preset "kick"}
                                                                {:id "guitar" :channel "4" :preset "guitar"}])}}]
    (is (= [{:id :kick :channel 1 :preset :kick} {:id :guitar :channel 4 :preset :guitar}]
           (:stems (connections/audio-payload db))))
    (testing "no stems leaves the ordinary configuration unchanged"
      (is (not (contains? (connections/audio-payload (assoc-in db [:connections :audio-form :stems] [])) :stems))))))

(deftest the-running-patch-is-read-from-its-edn-source
  (is (= {:version 1 :id :stems :sources {"stem/bass/level" {:kind :audio}}}
         (stems/current-spec {:show {:patch {:source "{:version 1 :id :stems :sources {\"stem/bass/level\" {:kind :audio}}}"}}})))
  (is (nil? (stems/current-spec {:show {:patch {}}}))))

(deftest a-stem-can-turn-a-linked-knob
  (let [spec (stem-routes/with-knob-route nil :guitar "swell" {})]
    (is (= {:knob-id "swell" :range [0.0 1.0] :base 0.0 :combine :max} (get-in spec [:destinations :stem-knob/swell])))
    (is (= {:guitar {:ports [{:route-id :stem-knob-route/guitar-level-swell :feature :level :knob-id "swell"}]}}
           (stem-routes/routes [] spec)))))

(deftest routing-to-an-opaque-knob-id-produces-edn
  (let [knob-id "Lead Sweep/2"
        spec (stem-routes/with-knob-route nil :guitar knob-id {})
        restored (reader/read-string (pr-str spec))]
    (is (= spec restored))
    (is (= knob-id (get-in (stem-routes/routes [] restored) [:guitar :ports 0 :knob-id])))))

(deftest a-stem-keeps-its-legacy-cue-route-when-it-also-drives-a-knob
  (let [legacy (stem-routes/with-level-route nil :guitar :knob :swell {:range [0.0 0.4]})
        combined (stem-routes/with-knob-route legacy :guitar :swell {})
        legacy-knob (-> combined
                        (update :destinations dissoc :stem-knob/swell)
                        (assoc-in [:destinations :saved-knob] {:knob-id :swell :range [0.0 1.0] :base 0.0 :combine :max})
                        (assoc-in [:routes 1 :destination] :saved-knob)
                        (update-in [:routes 1] assoc :id :saved-route :invert? true :smoothing {:beats 1})
                        (assoc-in [:sources "stem/guitar/level" :timeout] {:beats 9}))
        edited (stem-routes/with-knob-route legacy-knob :guitar :swell {:envelope {:attack {:beats 1}}})]
    (is (= (first (:routes legacy)) (first (:routes combined))))
    (is (= {:cue-id :knob :param :swell :range [0.0 0.4] :base 0.0 :combine :max}
           (get-in combined [:destinations :knob-swell])))
    (is (= :swell (get-in combined [:destinations :stem-knob/swell :knob-id])))
    (is (= [:stem-guitar-level-knob-swell :saved-route] (mapv :id (:routes edited))))
    (is (= [:knob-swell :saved-knob] (mapv :destination (:routes edited))))
    (is (= {:invert? true :smoothing {:beats 1} :envelope {:attack {:beats 1}}}
           (select-keys (get-in edited [:routes 1]) [:invert? :smoothing :envelope])))
    (is (= {:beats 9} (get-in edited [:sources "stem/guitar/level" :timeout])))))

(deftest same-name-knobs-stay-distinct-in-the-stem-form-after-reopening
  (let [knobs [{:id :swell :name "Swell"} {:id "swell" :name "Swell"}]
        db {:show {:runtime-id "runtime" :epoch 1
                   :knobs {:knobs [{:id "swell" :name "Swell"} {:id "swell" :name "Swell"}]}}
            :server-projection {:view {:knobs {:knobs knobs}}}}
        choices (mapv :value (patchbay/knob-options db))
        run-event (fn [state event]
                    (reset! rf-db/app-db state)
                    (let [handlers (registrar/get-handler :event (first event))]
                      (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) handlers)))))
        select (fn [state value] (get-in (run-event state [:stems/route-knob "guitar" value]) [:studio/http :body :source]))
        saved (reduce (fn [state value] (assoc-in state [:show :patch :source] (select state value))) db choices)
        _ (reset! rf-db/app-db saved)
        audio {:state "running" :config {:stems [{:id "guitar" :channel 1 :preset "guitar"}]}}
        html (renderToStaticMarkup (reagent/as-element [stems/panel {:audio audio}]))]
    (is (= #{:swell "swell"} (set (map :knob-id (vals (:destinations (stems/current-spec saved)))))))
    (is (.includes html "value=\"[:swell]\""))
    (is (.includes html "value=\"[&quot;swell&quot;]\""))
    (is (.includes html "Swell (:swell)"))
    (is (.includes html "Swell (&quot;swell&quot;)"))
    (doseq [value choices]
      (is (= (update (stems/current-spec saved) :revision inc)
             (reader/read-string (select saved value)))))
    (testing "a saved route cannot enable routing for a replacement show"
      (let [sent (run-event db [:stems/route-knob "guitar" (first choices)])
            callback (conj (get-in sent [:studio/http :on-success]) {:status "accepted"})
            reply (run-event (:db sent) callback)]
        (is (= {:runtime-id "runtime" :expected-epoch 1 :enabled? true}
               (get-in reply [:studio/http :body])))
        (is (nil? (:studio/http (run-event (assoc-in (:db sent) [:show :epoch] 2) callback))))))))
