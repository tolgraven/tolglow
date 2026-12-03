(ns tolglow.launch-burst-test
  "A beat that starts many launches at once (#798). Each launch is admitted
  without a pass over the whole rig, and a burst of grid launches renders
  exactly as the same launches made directly on that beat. Assertions count
  work and compare captured output; none reads a clock."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.aim-paths :as aim-paths]
            [tolglow.compiler.capability :as capability]
            [tolglow.demo :as demo]
            [tolglow.registry :as registry]
            [tolglow.show :as show]))

(defn- head [i] (keyword (str "head-" (inc i))))

(def ^:private fan
  {:id :fan :version 1 :name "Fan" :targets (mapv head (range 8))
   :params {:level {:type :number :default 0.5 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level} :color [0.2 0.4 0.6]}})

(defn- show-model []
  (-> (demo/model)
      (assoc-in [:registry :effects :fan] fan)
      (assoc-in [:registry :cues :fan] {:id :fan :version 1 :effect-id :fan :priority 20})))

(defn- runtime [output]
  (show/create-runtime {:model (show-model) :workspace-options nil :effect-log! (fn [_]) :workers 2
                        :sink {:send! (fn [universes _] (swap! output conj (mapv #(bit-and 255 %) (get universes 1))))}}))

(defn- launches
  "One launch per head, in head order, with the command IDs `prefix`-i."
  [prefix extra]
  (mapv (fn [i] (merge {:op :cue/launch :cue-id :fan :command-id (str prefix "-" i)
                        :source {:adapter :repl :session-id "burst"}
                        :launch {:mode :one-shot :duration {:beats 1} :targets [(head i)]}}
                       extra))
        (range 8)))

(defn- fan-instances [rt]
  (->> (vals (get-in @(:state rt) [:model :instances]))
       (filter #(= :fan (:effect-id %)))
       (sort-by :order)
       (mapv (juxt :targets :effect-version #(some? (get-in % [:system :last-frame-number]))))))

(deftest a-burst-of-grid-launches-renders-as-the-same-launches-made-on-the-beat
  ;; 120 BPM: the grid boundary at beat 1 is t = 500. One show schedules the
  ;; eight launches for that beat; its twin makes them directly at t = 500.
  (let [grid-output (atom []) direct-output (atom [])
        grid (runtime grid-output) direct (runtime direct-output)
        frames (fn [rt t-range] (mapv (fn [t] (show/tick! rt t) t) t-range))]
    (try
      (show/tick! grid 0)
      (show/tick! direct 0)
      (doseq [command (launches "grid" {:grid {:beats 1}})] (show/submit! grid command))
      (frames grid (range 25 476 25))
      (frames direct (range 25 476 25))
      (is (= [] (fan-instances grid)) "Nothing launches before the beat")
      (doseq [command (launches "direct" {})] (show/submit! direct command))
      (show/tick! grid 500)
      (show/tick! direct 500)
      (is (= (mapv (fn [i] [[(head i)] 1 true]) (range 8)) (fan-instances grid))
          "All eight start on the beat, in launch order, and render on that frame")
      (is (= (fan-instances direct) (fan-instances grid)))
      (is (= (peek @direct-output) (peek @grid-output)) "The beat frame's output is the same")
      (frames grid (range 525 701 25))
      (frames direct (range 525 701 25))
      (is (= (take-last 8 @direct-output) (take-last 8 @grid-output)) "And so is every frame after it")
      (finally (show/stop! grid) (show/stop! direct)))))

(deftest admitting-launches-indexes-the-rig-only-for-a-synchronized-aim-path
  ;; Before #798 every launch indexed the whole rig by wire ID to check
  ;; synchronized aim paths, which this effect is not.
  (let [output (atom []) rt (runtime output) wire-ids (atom 0) wire-id @#'aim-paths/wire-id]
    (with-redefs-fn {#'aim-paths/wire-id (fn [id] (swap! wire-ids inc) (wire-id id))}
      (fn []
        (try
          (show/tick! rt 0)
          (doseq [command (launches "now" {})] (show/submit! rt command))
          (show/tick! rt 25)
          (is (= 8 (count (fan-instances rt))))
          (is (= 0 @wire-ids))
          (finally (show/stop! rt)))))))

(deftest owner-generates-an-id-only-when-the-command-omits-it
  (let [rt (runtime (atom []))
        allocated (atom 0)
        default-id #uuid "a77b764e-6ee6-455b-8377-6bf7e9224c18"
        submit-at! (fn [command time]
                     (let [reply (show/submit! rt command)]
                       (show/tick! rt time)
                       (deref reply 1000 :timeout)))]
    (try
      (show/tick! rt 0)
      (with-redefs [clojure.core/random-uuid (fn [] (swap! allocated inc) default-id)]
        (let [commands (launches "fixed" {:grid {:beats 1}})
              expected-ids (mapv :command-id commands)
              replies (mapv #(show/submit! rt %) commands)]
          (show/tick! rt 25)
          (is (= expected-ids (mapv #(:command-id (deref % 1000 :timeout)) replies)))
          (show/tick! rt 500)
          (is (= 8 (count (fan-instances rt))))
          (is (= expected-ids
                 (filterv (set expected-ids) (get-in @(:state rt) [:model :control :history-order]))))
          (is (zero? @allocated)))
        (let [command {:op :master/set :value 0.75 :command-id "performer-master"}
              first-ack (submit-at! command 525)]
          (is (= [:accepted "performer-master"] ((juxt :status :command-id) first-ack)))
          (is (= first-ack (submit-at! command 550))))
        (let [ack (submit-at! {:op :master/set :value 0.5 :command-id nil} 575)]
          (is (= [:rejected :invalid-command] ((juxt :status :code) ack)))
          (is (nil? (:command-id ack)))
          (is (zero? @allocated)))
        (let [ack (submit-at! {:op :master/set :value 0.5} 600)]
          (is (= [:accepted (str default-id)] ((juxt :status :command-id) ack)))
          (is (= 1 @allocated))))
      (finally (show/stop! rt)))))

(defn- reference-skipped
  "Heads in rig order that the definition addresses, written attributes they
  cannot implement, as the capability report states it."
  [definition fixtures]
  (let [heads (if (contains? definition :targets)
                (filter #(some #{(:id %)} (:targets definition)) fixtures)
                fixtures)]
    (for [attribute (distinct (map :attribute (registry/output-entries (:outputs definition))))
          :let [skipped (mapv :id (remove #(capability/capable? % attribute) heads))]
          :when (seq skipped)]
      {:attribute attribute :heads skipped :requires (capability/requires attribute)})))

(deftest a-capability-report-looks-heads-up-in-rig-order
  (let [fixtures (conj (vec (demo/fixtures))
                       {:id :hazer :universe 2 :address 1 :channels {:fog 1}}
                       {:id :white-par :universe 2 :address 5 :channels {:dimmer 1 :white 2}})
        color {:id :c :version 1 :outputs {:color [1.0 0.0 0.0]}}]
    (doseq [[label definition] [["no targets" color]
                                ["targets out of rig order" (assoc color :targets [:white-par :head-3 :hazer :head-1])]
                                ["duplicates and unknown IDs" (assoc color :targets [:hazer :nope :hazer :head-2])]
                                ["empty targets" (assoc color :targets [])]
                                ["nil targets" (assoc color :targets nil)]]]
      (testing label
        (is (= (vec (reference-skipped definition fixtures)) (capability/skipped definition fixtures)))))
    (testing "a second rig is indexed afresh"
      (let [other (vec (reverse fixtures))
            definition (assoc color :targets [:white-par :hazer])]
        (capability/skipped definition fixtures)
        (is (= (vec (reference-skipped definition other)) (capability/skipped definition other)))))))

(deftest a-burst-on-one-rig-indexes-it-once-per-runtime
  ;; Each launch looks its heads up in the rig index instead of filtering the
  ;; whole rig. A runtime keeps that index with its compiled patch, so a burst
  ;; indexes the rig once, and two shows on different rigs never rebuild each
  ;; other's index as they alternate.
  (let [indexed (atom [])
        rig-index capability/rig-index
        a-output (atom []) b-output (atom [])
        a (runtime a-output)
        b (show/create-runtime {:model (update-in (show-model) [:rig :fixtures] #(vec (reverse %)))
                                :workspace-options nil :effect-log! (fn [_]) :workers 2
                                :sink {:send! (fn [universes _] (swap! b-output conj (get universes 1)))}})]
    (with-redefs [capability/rig-index (fn [fixtures] (swap! indexed conj (count fixtures)) (rig-index fixtures))]
      (try
        (show/tick! a 0)
        (show/tick! b 0)
        (doseq [command (launches "a" {})] (show/submit! a command))
        (show/tick! a 25)
        (is (= 8 (count (fan-instances a))))
        (is (= 1 (count @indexed)) "Eight launches index the rig once")
        (testing "a rig rebuilt equal, as restoring the same show does, keeps the index"
          (let [before (get-in @(:state a) [:model :rig :fixtures])
                reply (show/submit! a :rig (update (get-in @(:state a) [:model :rig]) :fixtures #(into [] %)))]
            (show/tick! a 30)
            (is (= :accepted (:status (deref reply 2000 {:status :timeout}))))
            (is (not (identical? before (get-in @(:state a) [:model :rig :fixtures]))) "The model holds a new, equal rig vector")
            (doseq [round (range 3)]
              (doseq [command (launches (str "equal" round) {})] (show/submit! a command))
              (show/tick! a (+ 35 round)))
            (is (= 1 (count @indexed)) "No burst on the equal rig builds the index again")))
        (doseq [round (range 3)]
          (doseq [[rt prefix] [[a "a"] [b "b"]]]
            (doseq [command (launches (str prefix round) {})] (show/submit! rt command))
            (show/tick! rt (+ 50 (* 25 round)))))
        (is (= 2 (count @indexed)) "Each runtime indexed its own rig once, however they alternate")
        (finally (show/stop! a) (show/stop! b))))))
