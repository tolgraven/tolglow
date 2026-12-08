(ns tolglow.legacy-show.rig
  "The legacy show's fixture names and groups resolved on the 2023 gig rig
  (#1483). The gig rig keeps the legacy group names and patch order, so most
  legacy names resolve to the same fixture IDs. Names the gig never patched
  (`:moving-3`, `:moving-4`, the strips, tube and COB par) resolve to nothing,
  and cues built only for them are listed as skipped."
  (:require [tolglow.venues.gig-2023 :as gig]))

(def stage-shift
  "Legacy Z was measured from the main truss; the gig rig centres the room.
  Add this to a legacy Z to get a rig Z."
  gig/stage-shift)

(def venue
  "The legacy `tolglow.config/venue`, in legacy coordinates."
  {:rig 2.0 :ceiling 3.0 :wall {:stage -2.0 :rear 6.0 :left -2.5 :right 2.5}})

(defn legacy-z [z] (+ z stage-shift))

(def fixtures
  "Patched fixtures by ID."
  (into (sorted-map) (map (juxt :id identity)) (gig/fixtures)))

(defn position [id] (:position (get fixtures id)))

(def groups
  "Legacy group -> fixture IDs on the gig rig, in patch order."
  (let [by-group (group-by (comp first :groups) (gig/fixtures))]
    {:moving (mapv :id (:moving by-group))
     :moving-mini (mapv :id (:moving-mini by-group))
     :wash (mapv :id (:wash by-group))
     :cob [] :strip [] :tube []}))

(def second-wash-row
  "The gig's second wash row. No legacy group names it; all-fixture cues reach it."
  (mapv :id (filter #(= :wash-2 (first (:groups %))) (gig/fixtures))))

(def all-fixtures (mapv :id (gig/fixtures)))

(def legacy-moving-names
  "`(fixture-keys :moving)` in the legacy config: one pointing column each."
  [:moving-1 :moving-2 :moving-3 :moving-mini-1 :moving-mini-2 :moving-mini-3 :moving-mini-4])

(defn resolve-name
  "Fixture IDs for a legacy fixture or group name, or nil for all fixtures."
  [name]
  (cond
    (nil? name) all-fixtures
    (contains? groups name) (groups name)
    (contains? fixtures name) [name]
    :else []))

(def moving-heads
  "`moving-heads` in `tolglow.page`: both moving groups."
  (into (groups :moving) (groups :moving-mini)))

(defn calibration
  "Afterglow `[centre half-circle]` DMX calibration of a head's pan or tilt."
  [id axis]
  (get-in fixtures [id :calibration axis]))

(defn x-span
  "Lowest and highest X among `ids`."
  [ids]
  (let [xs (map (comp first position) ids)]
    [(apply min xs) (apply max xs)]))
