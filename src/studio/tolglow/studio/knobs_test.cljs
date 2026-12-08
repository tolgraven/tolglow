(ns tolglow.studio.knobs-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.knobs :as knobs]
            [tolglow.studio.projection :as projection]
            [tolglow.transit :as transit]))

(def show
  {:runtime-id "r" :show-id :show :epoch 3 :revision 9
   :parameter-waveforms [{:id :pulse :params {:duty {:type :number :default 0.5 :bounds [0 1]}}}]
   :instances [{:id "3:1" :cue-id :tint :order 0 :phase :running
                :definition {:params {:saturation {:type :number :default 0 :bounds [0 1]}
                                      :hue {:type :color :default [1 0 0]}
                                      :shape {:type :enum :values [:dot :bar :ring] :default :bar}
                                      :strobe {:type :boolean :default false}
                                      :centre {:type :vector :size 3 :default [0 1 2] :bounds [-4 4] :step 0.5}
                                      :span {:type :range :default [0 1] :bounds [0 1]}}}}
               {:id "3:2" :cue-id :pulse :order 1 :phase :running
                :definition {:params {:level {:type :number :default 0 :bounds [0 1]}}}
                :parameter-sources {:level {:sources [{:type :lfo :binding {:waveform :pulse :from 0 :to 0.5}}]}}}]
   :knobs {:knobs [{:id :look :name "Look" :value 0.5
                    :links [{:id "rate" :label "pulse · level LFO period" :status :ok
                             :destination {:kind :lfo :cue-id :pulse :param :level :field :period}
                             :range [2 0.5] :direction :up :curve :linear :input [0 1] :quantize {:ratios :preferred}
                             :resolved {:value 1 :text "1 beats" :ratio [1 1]}}]}]}})

(deftest destination-choices-list-every-linkable-type-and-waveform-fields
  (let [choices (knobs/destination-choices show)]
    (is (= ["tint · centre" "tint · hue" "tint · saturation" "tint · shape" "tint · strobe"
            "pulse · level" "pulse · level LFO low" "pulse · level LFO gain (high)"
            "pulse · level LFO period" "pulse · level LFO duty"]
           (mapv :label choices))
        "a range parameter cannot be linked yet, so it is not offered")
    (is (= {:kind :lfo :cue-id :pulse :param :level :input :duty} (:destination (last choices))))
    (is (= (count choices) (count (distinct (map :key choices)))))))

(deftest link-payload-builds-the-shared-link-or-explains-the-problem
  (let [choice (nth (knobs/destination-choices show) 8)
        form (knobs/default-form choice)]
    (is (= {:from "2" :to "0.5" :quantize "preferred" :attack "1" :release "1"} (select-keys form [:from :to :quantize :attack :release])))
    (is (= {:link {:id "link-2" :destination {:kind :lfo :cue-id :pulse :param :level :field :period}
                   :range [2 0.5] :direction :up :curve :linear :input [0 1] :quantize {:ratios :preferred}
                   :envelope {:attack {:beats 1} :release {:beats 1}}}}
           (knobs/link-payload {:choice choice :form form :link-id "link-2"})))
    (is (= 1.5 (get-in (knobs/link-payload {:choice choice :form (assoc form :from "3/2") :link-id "x"})
                       [:link :range 0]))
        "a typed fraction is accepted")
    (is (= {:error "Enter numbers for From and To, such as 0.25 or 1/2."}
           (knobs/link-payload {:choice choice :form (assoc form :to "fast") :link-id "x"})))
    (is (= {:error "Name the show variable."} (knobs/link-payload {:choice "variable" :form form :link-id "x"})))
    (testing "editing a projected link sends only link fields"
      (is (= {:id "rate" :destination {:kind :lfo :cue-id :pulse :param :level :field :period}
              :range [2 0.5] :direction :down :curve :linear :input [0 1] :quantize {:ratios :preferred}
              :envelope {}}
             (knobs/edited-link (get-in show [:knobs :knobs 0 :links 0]) [:direction] :down))
          "a link without an envelope keeps none when it is edited"))))

(deftest typed-destinations-build-their-own-endpoints
  (let [choice (fn [label] (some #(when (= label (:label %)) %) (knobs/destination-choices show)))
        payload (fn [label & {:as edits}]
                  (let [c (choice label)] (knobs/link-payload {:choice c :form (merge (knobs/default-form c) edits) :link-id "x"})))]
    (testing "a choice steps through declared values, with the stepped envelope"
      (is (= {:from "0" :to "2" :attack "1" :release "1"} (select-keys (knobs/default-form (choice "tint · shape")) [:from :to :attack :release])))
      (is (= [:dot :ring] (get-in (payload "tint · shape") [:link :range])))
      (is (= [:bar :dot] (get-in (payload "tint · shape" :from "1" :to "0") [:link :range])))
      (is (= {:attack {:beats 1} :release {:beats 1}} (get-in (payload "tint · shape") [:link :envelope])))
      (is (= [] (knobs/step-choices (:schema (choice "tint · shape")))) "no step choice for a choice"))
    (testing "a switch runs off to on"
      (is (= [false true] (get-in (payload "tint · strobe") [:link :range]))))
    (testing "a colour and a vector take space-separated components"
      (is (= [[1 0 0] [0 1 1]] (get-in (payload "tint · hue") [:link :range])))
      (is (= [[0 1 2] [4 4 4]] (get-in (payload "tint · centre") [:link :range])))
      (is (= {:step 0.5} (get-in (payload "tint · centre" :quantize "step") [:link :quantize])) "the schema's grid")
      (is (= {:error "Enter 3 numbers for From and To, separated by spaces."} (payload "tint · centre" :to "1 2"))))
    (testing "the envelope is checked before it is sent"
      (is (= {:error "Attack, release and acceleration are beats from 0 to 64, such as 1 or 1/2, or blank for none."}
             (payload "tint · shape" :attack "slow")))
      (is (= {:attack {:beats 0.5}} (get-in (payload "tint · shape" :attack "1/2" :release "") [:link :envelope])))
      (is (= {} (get-in (payload "tint · shape" :attack "" :release "0") [:link :envelope]))
          "blank or zero fields on a stepped destination ask for no smoothing")
      (is (not (contains? (:link (payload "tint · saturation")) :envelope))
          "a continuous link sends no envelope unless the operator sets one")
      (is (= {:quantize "step" :attack "1" :release "1"}
             (select-keys (knobs/default-form (choice "tint · centre")) [:quantize :attack :release]))
          "a grid vector is stepped, as the show decides")
      (is (= "smooths 1 beats up · 0 down" (knobs/envelope-text {:envelope {:attack {:beats 1}}}))))
    (testing "a continuous link may follow with bounded acceleration (#914); a stepped one may not"
      (is (= {:attack {:beats 1} :release {:beats 1} :accelerate {:beats 0.5}}
             (get-in (payload "tint · saturation" :attack "1" :release "1" :accelerate "1/2") [:link :envelope])))
      (is (= {:attack {:beats 1} :release {:beats 1}}
             (get-in (payload "tint · shape" :accelerate "1/2") [:link :envelope])))
      (is (= {:error "Attack, release and acceleration are beats from 0 to 64, such as 1 or 1/2, or blank for none."}
             (payload "tint · saturation" :accelerate "soon")))
      (is (= {:error "Acceleration needs an attack or release: it is the time the level takes to reach their speed."}
             (payload "tint · saturation" :accelerate "1/2")))
      (testing "the field is offered only for continuous links"
        (let [centre (choice "tint · centre")]
          (is (knobs/accelerate-offered? (:schema centre) (assoc (knobs/default-form centre) :quantize "")))
          (is (not (knobs/accelerate-offered? (:schema centre) (knobs/default-form centre))) "a grid vector steps")
          (is (not (knobs/accelerate-offered? (:schema (choice "tint · shape")) {})))))
      (is (= "Only attack is set: falling moves jump at once." (knobs/envelope-warning {:attack "1" :release ""})))
      (is (= "Only release is set: rising moves jump at once." (knobs/envelope-warning {:attack "0" :release "2"})))
      (is (nil? (knobs/envelope-warning {:attack "1" :release "1/2"})))
      (is (= "smooths 1 beats up · 1 beats down · full speed in 0.5 beats"
             (knobs/envelope-text {:envelope {:attack {:beats 1} :release {:beats 1} :accelerate {:beats 0.5}}}))))))

(defn- transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event))))))

(deftest a-kept-knob-renders-a-repl-fraction-as-a-slider-number
  (let [knob {:id :look :name "Look" :value (transit/->BeatFraction "1" "3")}
        card (@#'knobs/knob-card {} knob true)]
    (is (= "0.333" (get-in card [2 2 2])))
    (is (= (/ 1 3) (get-in card [3 1 :value])))))

(deftest editing-a-saved-row-sends-the-typed-link-with-one-field-changed
  (let [fraction (transit/->BeatFraction "1" "3")
        envelope {:attack {:beats 1} :release {:beats 2} :accelerate {:beats fraction}}
        link {:id "saturation" :destination {:kind :param :cue-id :tint :param :saturation}
              :range [0 fraction] :input [0 1] :direction :up :curve :linear :envelope envelope}
        typed (update-in show [:knobs :knobs 0 :links] conj (assoc link :status :ok :label "tint · saturation"))
        db {:show (projection/presentation typed) :server-projection {:view typed} :session "s"}
        edit (fn [id path value] (transition db [::knobs/edit-link :look id path value]))
        sent (fn [effects] (select-keys (get-in effects [:fx 0 1]) [:op :fields]))]
    (doseq [[path value] [[[:range 0] 0.25] [[:direction] :down] [[:curve] :ease-in]]]
      (is (= {:op :knob/link :fields {:knob-id :look :link (assoc-in link path value)}}
             (sent (edit "saturation" path value)))))
    (testing "an LFO edit keeps its typed destination and quantization"
      (let [stepped (get-in (sent (edit "rate" [:direction] :down)) [:fields :link])]
        (is (= {:kind :lfo :cue-id :pulse :param :level :field :period} (:destination stepped)))
        (is (= {:ratios :preferred} (:quantize stepped)))
        (is (= {} (:envelope stepped)))))
    (testing "a removed link cannot be recreated from a stale row"
      (let [effects (edit "removed" [:direction] :down)]
        (is (nil? (:fx effects)))
        (is (= "The knob link is no longer available." (get-in effects [:db :ui :knobs :error])))))))

(defn- envelope-db [link]
  (let [typed (assoc-in show [:knobs :knobs 0 :links] [link])]
    {:show (projection/presentation typed) :server-projection {:view typed}
     :session "s" :connection {:connected? true}}))

(defn- saved-envelope-link []
  {:id "saved" :destination {:kind :param :cue-id :tint :param :saturation}
   :schema {:type :number} :status :ok
   :envelope {:attack {:beats 8}
              :release {:bars (transit/->BeatFraction "7" "8")}
              :accelerate {:beats (transit/->BeatFraction "3" "4")}}})

(defn- envelope-transition [db event & args]
  (transition db (into [event [:look "saved"]] args)))

(deftest saving-a-saved-envelope-sends-only-changed-stages-and-waits-for-the-projection
  (let [link (assoc-in (saved-envelope-link) [:destination :cue-id] "tint")
        db0 (envelope-db link)
        state #(@#'knobs/envelope-editor % [:look "saved"])
        open (:db (envelope-transition db0 ::knobs/toggle-envelope))
        draft (:db (envelope-transition open ::knobs/draft-envelope :attack "9/2"))
        saving (envelope-transition draft ::knobs/save-envelope)
        [[effect request]] (:fx saving)
        revision (inc (:revision show))
        acked (:db (transition (:db saving) (conj (:on-success request) {:status :accepted :revision revision})))
        caught-up (assoc-in acked [:show :revision] revision)]
    (is (= {:attack "8" :release "7/8" :accelerate "3/4"}
           (@#'knobs/envelope-form (:envelope link))))
    (is (= :studio/send-command effect))
    (is (true? (:typed? request)) "the command must preserve the owner's string cue ID")
    (is (= {:op :knob/link
            :fields {:knob-id :look :link (select-keys link [:id :destination])
                     :expected-envelope (:envelope link)
                     :envelope-changes {:attack {:beats (transit/->BeatFraction "9" "2")}}}}
           (select-keys request [:op :fields])))
    (is (= {:attack "9/2"} (:draft (state acked))))
    (is (nil? (:fx (envelope-transition acked ::knobs/save-envelope))))
    (is (true? (:open? (state caught-up))))
    (is (nil? (:draft (state caught-up))))
    (is (nil? (:request (state caught-up))))
    (let [closed (:db (envelope-transition (:db saving) ::knobs/toggle-envelope))
          reopened (:db (envelope-transition closed ::knobs/toggle-envelope))]
      (is (false? (:open? (state closed))))
      (is (true? (:open? (state reopened))))
      (is (= (:request (state (:db saving))) (:request (state reopened)))))))

(deftest disconnected-rejected-and-stale-saved-envelope-drafts
  (let [link (saved-envelope-link)
        view-path [:server-projection :view :knobs :knobs 0 :links 0]
        open (:db (envelope-transition (envelope-db link) ::knobs/toggle-envelope))
        bad (:db (envelope-transition open ::knobs/draft-envelope :attack "no"))
        rejected (envelope-transition bad ::knobs/save-envelope)
        good (:db (envelope-transition (:db rejected) ::knobs/draft-envelope :attack "4"))
        saving (envelope-transition good ::knobs/save-envelope)
        fail (get-in saving [:fx 0 1 :on-failure])
        failed (:db (transition (:db saving) (conj fail "The owner rejected the edit.")))
        remote (assoc-in failed (into view-path [:envelope :release]) {:beats 2})
        refreshed (:db (envelope-transition remote ::knobs/use-current-envelope))
        retyped (:db (envelope-transition refreshed ::knobs/draft-envelope :attack "4"))
        restarted (assoc-in (:db saving) [:show :epoch] 4)
        state #(@#'knobs/envelope-editor % [:look "saved"])]
    (is (nil? (:fx rejected)))
    (is (seq (:error (state (:db rejected)))))
    (is (= "The owner rejected the edit." (:error (state failed))))
    (is (= {:attack "4"} (:draft (state failed))))
    (is (nil? (:fx (envelope-transition remote ::knobs/save-envelope))) "a REPL edit made this draft stale")
    (is (nil? (:fx (envelope-transition (assoc-in good [:connection :connected?] false) ::knobs/save-envelope))))
    (is (nil? (:fx (envelope-transition (assoc-in good view-path nil) ::knobs/save-envelope))))
    (is (= {:beats 2}
           (get-in (envelope-transition retyped ::knobs/save-envelope) [:fx 0 1 :fields :expected-envelope :release])))
    (is (= restarted (:db (transition restarted (conj fail "An old refusal.")))))
    (let [closed (:db (envelope-transition remote ::knobs/toggle-envelope))
          reopened (:db (envelope-transition closed ::knobs/toggle-envelope))]
      (is (nil? (:error (state reopened))))
      (is (nil? (:draft (state reopened)))))))

(deftest determining-envelope-stages-for-saved-destinations
  (let [continuous (saved-envelope-link)]
    (is (= {:changes {:release {:bars (transit/->BeatFraction "1" "2")}}}
           (@#'knobs/envelope-edit continuous {:release "1/2"})))
    (is (seq (:error (@#'knobs/envelope-edit continuous {:attack "65"}))))
    (is (seq (:error (@#'knobs/envelope-edit continuous {:attack "0" :release ""}))))
    (is (= {:changes {:attack nil :release nil :accelerate nil}}
           (@#'knobs/envelope-edit continuous {:attack "0" :release "" :accelerate "0"})))
    (doseq [stepped [{:schema {:type :enum}} {:schema {:type :boolean}}
                    {:schema {:type :integer}} {:schema {:type :number} :quantize :integer}
                    {:schema {:type :number} :quantize {:ratios :preferred}}
                    {:schema {:type :vector} :quantize {:step 0.5}}]]
      (is (not (@#'knobs/saved-accelerate-offered? stepped)))
      (is (seq (:error (@#'knobs/envelope-edit stepped {:accelerate "1"}))))
      (is (= {:changes {:attack nil :release nil}}
             (@#'knobs/envelope-edit stepped {:attack "0" :release ""}))))
    (is (@#'knobs/saved-accelerate-offered? {:schema {:type :vector :step 0.5}}))))

(deftest saved-envelope-keeps-authored-transit-decimal-and-integer-timings
  (let [[decimal integer] (transit/decode "[\"~f1.234567890123456789\",\"~n3\"]")]
    (doseq [[typed text] [[decimal "1.234567890123456789"] [integer "3"]]]
      (let [link (assoc (saved-envelope-link) :envelope {:attack {:beats typed}})
            open (:db (envelope-transition (envelope-db link) ::knobs/toggle-envelope))
            draft (:db (envelope-transition open ::knobs/draft-envelope :accelerate "3/4"))
            request (get-in (envelope-transition draft ::knobs/save-envelope) [:fx 0 1 :fields])]
        (is (= text (:attack (@#'knobs/envelope-form (:envelope link)))))
        (is (= {:accelerate {:beats (transit/->BeatFraction "3" "4")}} (:envelope-changes request)))
        (is (identical? typed (get-in request [:expected-envelope :attack :beats])))))))

(deftest changing-steps-keeps-acceleration-available-for-continuous-links
  (let [choice (some #(when (= "tint · saturation" (:label %)) %) (knobs/destination-choices show))
        target (knobs/knob-link-target (get-in show [:knobs :knobs 0]))
        form-path [:forms (:form-key target) :form]
        form (assoc (knobs/default-form choice) :attack "1" :release "2" :accelerate "1/2")
        db {:show show :session "s" :connection {:connected? true}
            :ui {:knobs {:forms {(:form-key target) {:choice-key (:key choice) :form form}}}}}
        edit (fn [db field value]
               (:db (transition db [::knobs/edit (conj form-path field) value])))
        submitted (fn [db] (transition db [::knobs/add-link target]))
        link (fn [effects] (get-in effects [:fx 0 1 :fields :link]))
        stepped (edit db :quantize "integer")]
    (testing "stepped links send attack and release even with hidden acceleration in the draft"
      (doseq [draft [stepped (-> db (edit :accelerate "soon") (edit :quantize "integer"))]]
        (let [effects (submitted draft)]
          (is (nil? (get-in effects [:db :ui :knobs :error])))
          (is (= {:quantize :integer :envelope {:attack {:beats 1} :release {:beats 2}}}
                 (select-keys (link effects) [:quantize :envelope]))))))
    (testing "returning to Continuous uses the previously entered acceleration"
      (is (= {:envelope {:attack {:beats 1} :release {:beats 2} :accelerate {:beats 0.5}}}
             (select-keys (link (submitted (edit stepped :quantize ""))) [:quantize :envelope]))))))

(deftest turning-the-knob-sends-the-shared-command
  (let [effects (transition {:show show :session "s" :connection {:connected? true}}
                            [::knobs/set-value :look 0.75])
        [[kind request]] (:fx effects)]
    (is (= :studio/send-command kind))
    (is (= {:op :knob/set :fields {:knob-id :look :value 0.75 :show-id :show} :epoch 3 :runtime-id "r"}
           (select-keys request [:op :fields :epoch :runtime-id])))
    (is (:typed? request))
    (is (= 0.75 (get-in effects [:db :ui :knobs :drafts :look :value])))
    (is (nil? (:fx (transition {:show show} [::knobs/set-value :look 1.5]))) "out-of-range values are not sent")))

(deftest slider-turns-stay-in-order-and-the-draft-waits-for-its-revision
  (let [db0 {:show show :session "s" :connection {:connected? true}}
        knob (get-in show [:knobs :knobs 0])
        first-turn (transition db0 [::knobs/set-value :look 0.6])
        receipt (fn [effects kind data] (conj (get-in effects [:fx 0 1 kind]) data))
        sent-value #(get-in % [:fx 0 1 :fields :value])
        while-in-flight (transition (:db first-turn) [::knobs/set-value :look 0.7])
        latest (transition (:db while-in-flight) [::knobs/set-value :look 0.8])]
    (is (= 0.6 (sent-value first-turn)))
    (is (nil? (:fx while-in-flight)) "a turn waits while the previous one is in flight")
    (is (nil? (:fx latest)))
    (is (= 0.8 (knobs/draft-value (:db latest) knob)) "the slider shows the newest turn")
    (testing "the first receipt sends only the newest turn"
      (let [acked (transition (:db latest) (receipt first-turn :on-success {:status :accepted :revision 10}))]
        (is (= 0.8 (sent-value acked)))
        (is (= 0.8 (knobs/draft-value (:db acked) knob)) "an older receipt never snaps the slider back")
        (let [done (transition (:db acked) (receipt acked :on-success {:status :accepted :revision 12}))]
          (is (nil? (:fx done)))
          (is (= 0.8 (knobs/draft-value (:db done) knob)) "kept until the snapshot reaches revision 12")
          (is (= 0.8 (knobs/draft-value (assoc-in (:db done) [:show :revision] 11) knob)))
          (is (nil? (knobs/draft-value (assoc-in (:db done) [:show :revision] 12) knob))
              "then the projection, which may hold a REPL or Push value, wins")
          (is (nil? (knobs/draft-value (assoc-in (:db done) [:show :epoch] 4) knob)) "a new epoch drops the draft"))))
    (testing "a refusal is shown and a newer turn is still sent"
      (let [failed (transition (:db latest) (receipt first-turn :on-failure "Unknown knob"))]
        (is (= 0.8 (sent-value failed)))
        (is (= "Unknown knob" (get-in failed [:db :ui :knobs :error])))))
    (testing "a refusal of the newest turn drops its draft"
      (let [failed (transition (:db first-turn) (receipt first-turn :on-failure "Unknown knob"))]
        (is (nil? (:fx failed)))
        (is (nil? (knobs/draft-value (:db failed) knob)))
        (is (= "Unknown knob" (get-in failed [:db :ui :knobs :error])))))))

(deftest the-picker-links-to-a-kept-knob-or-to-the-candidate
  (let [shape-key (:key (some #(when (= "tint · shape" (:label %)) %) (knobs/destination-choices show)))
        db {:show show :session "s" :connection {:connected? true}
            :ui {:knobs {:forms {"look" {:choice-key shape-key :form (assoc (knobs/default-form {:schema {:type :enum :values [:dot :bar :ring]}}) :to "1")}
                                 "candidate" {:choice-key shape-key :form {:from "2" :to "0" :direction "up" :curve "linear"
                                                                          :input-low "0" :input-high "1" :attack "1" :release "1"}}}}}}
        knob (get-in show [:knobs :knobs 0])
        sent (fn [effects] (select-keys (get-in effects [:fx 0 1]) [:op :fields]))]
    (is (= {:op :knob/link :fields {:knob-id :look
                                    :link {:id "link-2" :destination {:kind :param :cue-id :tint :param :shape}
                                           :range [:dot :bar] :direction :up :curve :linear :input [0 1] :envelope {:attack {:beats 1} :release {:beats 1}}}}}
           (sent (transition db [::knobs/add-link (knobs/knob-link-target knob)]))))
    (is (= {:op :knob-candidate/link :fields {:link {:id "picked-1" :destination {:kind :param :cue-id :tint :param :shape}
                                                     :range [:ring :dot] :direction :up :curve :linear :input [0 1]
                                                     :envelope {:attack {:beats 1} :release {:beats 1}}}}}
           (sent (transition db [::knobs/add-link {:form-key "candidate" :op :knob-candidate/link :fields {} :link-id "picked-1"
                                                   :error-path [:ui :knob-candidates :error] :on-failure [:x]}]))))))

(deftest bounded-number-destinations-get-knob-steps
  (testing "plain numbers: a round step, about 20 of them, both bounds kept"
    (is (= 0.025 (second (knobs/bounded-steps {:type :number :bounds [0 0.45]}))))
    (is (= 0.45 (peek (knobs/bounded-steps {:type :number :bounds [0 0.45]}))))
    (is (= [0.3 0.5 1] (take 3 (knobs/bounded-steps {:type :number :bounds [0.3 10]}))))
    (let [steps (knobs/bounded-steps {:type :number :bounds [0 1]})]
      (is (= 21 (count steps)))
      (is (= [0 0.05 0.1] (take 3 steps)))
      (is (= 1 (peek steps)))))
  (testing "negative bounds"
    (is (= [-1 -0.9] (take 2 (knobs/bounded-steps {:type :number :bounds [-1 1]})))))
  (testing "integers: every whole number, or 17 even steps past 32"
    (is (= [0 1 2 3 4] (knobs/bounded-steps {:type :integer :bounds [0 4]})))
    (let [steps (knobs/bounded-steps {:type :integer :bounds [0 255]})]
      (is (= 0 (first steps)))
      (is (= 255 (peek steps)))
      (is (every? integer? steps))))
  (testing "beat periods: musical steps inside the bounds"
    (is (= [0.125 0.25 0.5 1 2 3 4 6 8]
           (knobs/bounded-steps {:type :number :bounds [0.125 8] :unit :beats :semantic/type :beat-ratio}))))
  (testing "no finite bounds, or not a number: a text box stays"
    (is (nil? (knobs/bounded-steps {:type :number})))
    (is (nil? (knobs/bounded-steps {:type :number :bounds [1 1]})))
    (is (nil? (knobs/bounded-steps {:type :color :bounds [0 1]})))))
