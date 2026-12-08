(ns tolglow.legacy-show
  "Joen's legacy Afterglow show imported as native cues on the 2023 gig rig
  (#1483). The legacy pages were built by `tolglow.page` from
  `tolglow.config/pages`; each legacy 8x8 page becomes a Tolglow page with
  its cues on the same pads. Loading this namespace builds data and opens
  nothing.

      lein run --config tolglow.legacy-show/config

  From a REPL:

      (require '[tolglow.legacy-show :as legacy] '[tolglow.show :as show])
      (def runtime (show/start! {:model (legacy/model)}))
      (show/stop! runtime)

  `cells` lists every legacy pad with the effect it became, or why it was
  skipped. Grid rows here count from the top, legacy rows from the bottom."
  (:require [afterglow.control.model :as control-model]
            [clojure.java.io :as io]
            [tolglow.data :as data]
            [tolglow.legacy-show.effects :as effects]
            [tolglow.legacy-show.chases :as chases]
            [tolglow.legacy-show.dimmer :as dimmer]
            [tolglow.legacy-show.channels :as channels]
            [tolglow.legacy-show.color-page :as color-page]
            [tolglow.legacy-show.movement :as movement]
            [tolglow.registry :as registry]
            [tolglow.venues.gig-2023 :as gig]))

(def bpm 124)

(def meter {:beats-per-bar 4 :bars-per-phrase 4})

(def pages
  "Imported pages in legacy grid order: id, name, legacy page position and
  cells."
  (-> [{:id :main-dimmer :name "Main Dimmer" :page [0 0] :cells dimmer/main-page}
       {:id :main-dimmer-units :name "Main Dimmer (units)" :page [1 0] :cells dimmer/units-page}
       {:id :movement :name "Movement" :page [4 1] :cells movement/movement-page}]
      (into (for [[kind {:keys [page prefix]}] (sort-by (comp :page val) movement/pointing-kinds)]
              {:id (keyword (str "pointing-" (name kind))) :name (str "Pointing " prefix) :page page
               :cells (movement/pointing-page kind)}))
      (conj {:id :color :name "Color" :page [0 1] :cells color-page/main-page}
            {:id :color-units :name "Color (units)" :page [1 1] :cells color-page/units-page}
            {:id :channels-color :name "Channels: color" :page [2 1] :cells (channels/page :color)}
            {:id :channels-global :name "Channels: global" :page [3 1] :cells (channels/page :global)}
            {:id :effects :name "Effects" :page [0 2] :cells effects/effects-page}
            {:id :effects-2 :name "Effects 2" :page [1 2] :cells chases/effects-2-page}
            {:id :modulator :name "Modulator" :page [2 2] :cells color-page/modulator-page}
            {:id :channels-pixtol :name "Channels: pixTol" :page [0 3] :cells (channels/page :pixtol)})))

(defn- cue-id [page {:keys [effect cue-suffix]}]
  (keyword (str (name (:id effect)) cue-suffix)))

(def cells
  "Every legacy pad: page, legacy position, cue ID (or skip reason), source."
  (vec (for [{page-id :id :as page} pages
             {:keys [at skip legacy] :as cell} (:cells page)]
         (cond-> {:page page-id :at at :legacy legacy}
           skip (assoc :skip skip)
           (not skip) (assoc :cue-id (cue-id page cell))))))

(defn- grid-cell
  "Tolglow `[column row]`, row 0 at the top, for a legacy `[x y]`."
  [[x y]]
  [x (- 7 y)])

(defn- cue-definition [id {:keys [effect cue]}]
  (merge {:id id :version 1 :effect-id (:id effect) :params {} :priority 0
          :reload-policy :preserve-state}
         cue))

(defn- publish [model kind definition]
  (update model :registry registry/publish kind definition))

(defn model
  "The show model: the gig rig, every imported effect and cue, and one page
  per legacy page that has at least one cue (the pixTol channel page has
  none on the gig rig)."
  []
  (let [base (control-model/new-show
              {:show-id :legacy-show :rig (gig/rig)
               :transport {:bpm bpm :playing? true :beat 0.0 :meter meter}})
        typed (reduce #(publish %1 :fixtures %2) base (vals gig/fixture-types))
        played (for [{:keys [cells] :as page} pages, c cells :when (:effect c)] [page c])
        effects (vals (into {} (map (fn [[_ c]] [(:id (:effect c)) (:effect c)])) played))
        with-effects (reduce #(publish %1 :effects %2) typed (sort-by :id effects))
        with-cues (reduce (fn [m [page c]] (publish m :cues (cue-definition (cue-id page c) c)))
                          with-effects played)]
    (-> (reduce (fn [m {:keys [id name cells] :as page}]
                  (assoc-in m [:pages id]
                            {:id id :name name
                             :cells (into {} (for [c cells :when (:effect c)]
                                               [(grid-cell (:at c)) (cue-id page c)]))}))
                with-cues (filter #(some :effect (:cells %)) pages))
        (update :variables merge (movement/pointing-variables)))))

(def config
  "Application config: the shipped defaults (preview show, Studio on loopback
  port 8500, no physical output) with this show and the gig's output response."
  (-> (data/read-edn (slurp (io/resource "tolglow.edn")))
      (assoc :description "Legacy Afterglow show on the 2023 gig rig"
             :show {:model (model)}
             :output-response (assoc gig/output-response :enabled true))))
