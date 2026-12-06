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
            [tolglow.studio.projection :as projection]
            [tolglow.studio.stems :as stems]
            [tolglow.transit :as wire]))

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

(defn- run-event [state event]
  (reset! rf-db/app-db state)
  (let [handlers (registrar/get-handler :event (first event))]
    (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) handlers)))))

(defn- with-projection [db view]
  (-> db (assoc :show (projection/presentation view)) (assoc-in [:server-projection :view] view)))

(defn- onset-row [cue]
  (stem-routes/onset-subscriber :guitar cue {:id :performer/guitar-onset
                                           :grid {:beats (wire/->BeatFraction "1" "4")}}))

(defn- onset-view [row]
  {:runtime-id "runtime" :show-id :concert :epoch 1
   :cues [{:id :ember :name "Ember"} {:id :ice :name "Ice"}]
   :event-subscribers {:subscribers [row]}})

(deftest onset-removal-keeps-the-complete-displayed-definition
  (let [shown (onset-row :ember)
        current (onset-row :ice)
        view (onset-view shown)
        owner (projection/identity-of view)
        db (with-projection {:connection {:connected? true} :stream-id "socket"} view)
        remove-event [:stems/unroute-onset owner shown]
        {pending :db request :subscribers/http} (run-event db remove-event)
        accept (conj (:ok request) {:status :accepted})
        refuse (conj (:fail request) "The subscriber changed since editing began")
        updated (with-projection pending (onset-view current))]
    (is (= {:op :remove :id :performer/guitar-onset :expected-subscriber shown
            :runtime-id "runtime" :expected-epoch 1}
           (:body request)))
    (is (nil? (:subscribers/http (run-event pending remove-event))))
    (is (nil? (:subscribers/http (run-event (assoc db :awaiting-full? true) remove-event))))
    (testing "the owner can refuse an in-place edit and the current row can be removed afterward"
      (let [{refused :db :as result} (run-event updated refuse)]
        (is (= ["socket" {:op :resync}] (:studio/stream-reply result)))
        (is (= "The subscriber changed since editing began" (get-in refused [:stems :onset-route :error])))
        (is (nil? (get-in refused [:stems :onset-route :request-id])))
        (let [{fresh :db next-request :subscribers/http} (run-event refused [:stems/unroute-onset owner current])
              next-accept (conj (:ok next-request) {:status :accepted})
              accepted (run-event fresh next-accept)]
          (is (= current (get-in next-request [:body :expected-subscriber])))
          (is (nil? (:db (run-event fresh accept))) "the old receipt cannot settle another request")
          (is (= "Removed performer/guitar-onset." (get-in accepted [:db :stems :onset-route :notice])))
          (is (nil? (:studio/stream-reply accepted)))
          (is (nil? (:subscribers/http accepted))))))
    (testing "a stale click or reply cannot cross any part of the show owner"
      (doseq [[field replacement] [[:runtime-id "replacement"] [:show-id "concert"] [:epoch 2]]]
        (let [fresh (with-projection pending (assoc (onset-view current) field replacement))]
          (is (nil? (:subscribers/http (run-event fresh remove-event))))
          (doseq [callback [accept refuse]]
            (is (empty? (run-event fresh callback)))))))
    (testing "the panel shows the current typed projection even if a cached catalog was present"
      (reset! rf-db/app-db (assoc-in updated [:stems :subscribers] [shown]))
      (let [audio {:state "running" :config {:stems [{:id "guitar" :channel 1 :preset "guitar"}]}}
            html (renderToStaticMarkup (reagent/as-element [stems/panel {:audio audio}]))]
        (is (.includes html "Onset → launch Ice"))
        (is (not (.includes html "Onset → launch Ember")))))
    (testing "a new onset still registers through the subscriber owner"
      (let [empty-catalog (with-projection db (assoc view :event-subscribers {}))
            incomplete (with-projection db (dissoc view :event-subscribers))
            event [:stems/route-onset owner "guitar" "ice"]
            {pending :db request :subscribers/http} (run-event empty-catalog event)
            accepted (run-event pending (conj (:ok request) {:status :accepted}))]
        (is (nil? (:subscribers/http (run-event incomplete event))))
        (is (= :save (get-in request [:body :op])))
        (is (= [:ice] (get-in request [:body :subscriber :actions 0 :select :ids])))
        (is (= "Every guitar onset now launches ice." (get-in accepted [:db :stems :onset-route :notice])))))))

(deftest same-name-knobs-stay-distinct-in-the-stem-form-after-reopening
  (let [knobs [{:id :swell :name "Swell"} {:id "swell" :name "Swell"}]
        view {:runtime-id "runtime" :show-id :lighting :epoch 1 :knobs {:knobs knobs}}
        db {:show (projection/presentation view) :server-projection {:view view}}
        choices (mapv :value (patchbay/knob-options db))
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
             (reader/read-string (select saved value)))))))

(deftest a-stem-route-saves-and-enables-in-one-owner-request
  (let [view {:runtime-id "runtime" :show-id :lighting :epoch 1 :knobs {:knobs [{:id :swell :name "Swell"}]}}
        db {:show (projection/presentation view) :server-projection {:view view}}
        requests [[:stems/route-knob "guitar" "[:swell]"]
                  [:stems/route-level "guitar" "wash" "level"]]]
    (doseq [event requests]
      (testing (str (first event))
        (let [{pending :db request :studio/http} (run-event db event)
              accept (conj (:on-success request) {:status "accepted"})
              refuse (conj (:on-failure request) "Patch rejected")
              competitor (assoc-in pending [:show :patch :source] "{:id :competing-patch :revision 2}")
              reply (run-event competitor accept)]
          (is (= "/api/patch/save" (:path request)))
          (is (= {:runtime-id "runtime" :expected-epoch 1 :enable? true}
                 (dissoc (:body request) :source)))
          (is (nil? (:studio/http reply)) "a late receipt cannot enable the competing graph")
          (is (string? (get-in reply [:db :stems :patch-route :notice])))
          (is (nil? (get-in reply [:db :stems :patch-route :request-id])))
          (is (= (get-in competitor [:show :patch]) (get-in reply [:db :show :patch])))
          (is (= "Patch rejected" (get-in (run-event pending refuse) [:db :stems :patch-route :error])))
          (is (nil? (:studio/http (run-event pending refuse))))
          (testing "a queued command is not a confirmed save"
            (let [queued (conj (:on-success request) {:status "pending" :message "Command remains queued"})]
              (is (nil? (get-in (run-event pending queued) [:db :stems :patch-route :notice])))
              (is (= "Command remains queued" (get-in (run-event pending queued) [:db :stems :patch-route :error])))))
          (testing "a repeat receipt leaves a later request alone"
            (let [later (:db (run-event (:db reply) event))]
              (is (= later (:db (run-event later accept))))))
          (testing "onset receipts have their own feedback"
            (doseq [patch-state [pending (:db reply) (:db (run-event pending refuse))]]
              (let [row (onset-row :ember)
                    view (assoc view :event-subscribers {:subscribers [row]})
                    owner (projection/identity-of view)
                    connected (with-projection (assoc patch-state :connection {:connected? true}) view)
                    {awaiting-onset :db removal :subscribers/http} (run-event connected [:stems/unroute-onset owner row])
                    interleaved (:db (run-event awaiting-onset (conj (:ok removal) {:status :accepted})))]
                (is (= (get-in patch-state [:stems :patch-route])
                       (get-in interleaved [:stems :patch-route])))
                (when (get-in patch-state [:stems :patch-route :request-id])
                  (is (nil? (:studio/http (run-event interleaved event))))
                  (is (string? (get-in (run-event interleaved accept) [:db :stems :patch-route :notice])))))))
          (doseq [[field replacement] [[:runtime-id "replacement"] [:show-id "lighting"] [:epoch 2]]
                  callback [accept refuse]]
            (let [replacement-view (assoc view field replacement)
                  changed (-> pending
                              (assoc :show (projection/presentation replacement-view))
                              (assoc-in [:server-projection :view] replacement-view))
                  ignored (run-event changed callback)]
              (is (nil? (:studio/http ignored)))
              (is (nil? (:dispatch ignored)))
              (is (= changed (get ignored :db changed))))))))))
