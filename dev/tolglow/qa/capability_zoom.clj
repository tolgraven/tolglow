(ns tolglow.qa.capability-zoom
  "Exercise the Studio zoom preference on a disposable preview-only show."
  (:require [afterglow.control.model :as control]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.effects :as fx]
            [tolglow.persistence :as persistence]
            [tolglow.rig.capability-rules :as rules]
            [tolglow.rig.capability-substitution :as substitution]
            [tolglow.show :as show])
  (:import [java.nio.file Files]))

(def source-id :qa/touring-spot)

(def target-id "qa/venue-spot")

(def source (assoc (first (demo/fixtures)) :fixture-type-id source-id :zoom-range-deg [10 50]))

(def target
  (assoc source :id :venue-head :fixture-type-id target-id :zoom-range-deg [52 20]
         :calibration {:pan {:min-deg -15 :max-deg 15} :tilt {:min-deg -25 :max-deg 25}}))

(defn- profile [head label]
  (assoc (select-keys head [:channels :zoom-range-deg]) :id (:fixture-type-id head) :name label :version 1 :footprint 12))

(defn- model []
  (let [types [(profile source "Touring spot") (profile target "Venue spot")]]
    (-> (control/new-show {:show-id :zoom-preferences-qa})
        (assoc-in [:registry :fixtures] (into {} (map (juxt :id identity)) types))
        (assoc :rig {:name "Spotlight translation" :fixtures [target] :room {:width 12 :height 5 :depth 10}}))))

(defn- translated [model]
  (let [effect (fx/effect :zoom-qa {} (fx/color [0.8 0.1 0.0]) (fx/zoom 0.75)
                          (fx/aim (update (:position target) 2 + 5.0)))
        result (substitution/zoom-candidates model {:source-head source :target-id (:id target) :effect effect
                                                     :cue {:id :zoom-qa :effect-id :zoom-qa :effect-version 1 :version 1}
                                                     :normalized-throws [0.6 0.8]})]
    {:candidate (:default result) :angle (get-in result [:candidates 0 :predicted-look :beam-angle-deg])}))

(defn- repl-edit! [runtime ^java.io.File ready order]
  (let [deadline (+ (System/nanoTime) 60000000000)]
    (while (and (not (.exists ready)) (< (System/nanoTime) deadline))
      (Thread/sleep 50))
    (when-not (.exists ready) (throw (ex-info "Studio did not reach the default order" {})))
    (let [ack @(show/submit! runtime :settings
                             {:scope rules/settings-scope
                              :values {:fixture-pair [source-id target-id] :attribute :zoom
                                       :order order}})]
      (when-not (= :accepted (:status ack)) (throw (ex-info "REPL edit failed" ack))))))

(defn -main [& [directory]]
  (let [directory (or directory "target/zoom-preferences")
        model (model)
        initial (translated model)
        _ (when-not (= {:candidate :preserve-degrees :angle 40.0} initial)
            (throw (ex-info "Unexpected default zoom translation" initial)))
        runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                             :show {:model model :workspace-options nil :recovery false}
                             :web-server {:host "127.0.0.1" :port 0}})
        origin (str "http://127.0.0.1:" (get-in runtime [:application :modules :web-server :port]))
        handshake (.toFile (Files/createTempDirectory "zoom-preferences-qa" (make-array java.nio.file.attribute.FileAttribute 0)))
        ready (io/file handshake "browser-ready")
        closed (io/file handshake "browser-closed")
        committed (io/file handshake "repl-committed")
        repl (future
               (repl-edit! runtime ready [:fixed-beam :preserve-degrees :preserve-footprint])
               (repl-edit! runtime closed nil)
               (spit committed "cleared"))]
    (try
      (let [{:keys [exit out err]} (shell/sh "node" "dev/studio/capability-zoom-qa.mjs" origin directory (.getPath handshake))]
        (print out)
        (when-not (zero? exit)
          (binding [*out* *err*] (print err) (flush))
          (throw (ex-info "Studio zoom preference browser check failed" {:exit exit})))
        @repl
        (let [committed (translated (:model (show/export-show runtime)))
              restored (translated (persistence/thaw model (persistence/read-string (show/export-show-source runtime))))]
          (when-not (and (= :preserve-footprint (:candidate committed))
                         (< (abs (- (:angle committed) 30.536943)) 0.00001)
                         (= committed restored))
            (throw (ex-info "Studio preference did not change and preserve the next translation"
                            {:initial initial :committed committed :restored restored})))
          (prn {:before initial :saved-in-studio committed :restored restored})))
      (finally
        (future-cancel repl)
        (app/stop! runtime)
        (doseq [file [ready closed committed handshake]] (io/delete-file file true))
        (shutdown-agents)))))
