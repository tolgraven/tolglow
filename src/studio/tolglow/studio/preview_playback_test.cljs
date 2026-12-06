(ns tolglow.studio.preview-playback-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.state-socket :as socket]))

(deftest hidden-studio-keeps-only-the-actual-picture-in-picture-scene-demand
  (let [scene [:spatial/scene] audio [:audio/analysis]
        demand #{scene audio}]
    (is (= demand (socket/visible-queries demand true #{})))
    (is (= #{scene} (socket/visible-queries demand false #{scene})))
    (is (empty? (socket/visible-queries #{audio} false #{scene})))
    (is (empty? (socket/visible-queries demand false #{})))))

(deftest visible-detached-perform-keeps-only-its-requested-scene-and-signal-queries
  (let [scene [:spatial/scene]
        signals [:run-signals/status]
        timeline [:timeline/view {:follow? true}]
        cues [:visualization/cue-pads :main [0 0] 2]
        demand #{scene signals timeline cues}
        perform #{scene signals}]
    (is (= perform (socket/visible-queries demand false perform)))
    (is (= #{signals} (socket/visible-queries (disj demand scene) false perform)))
    (is (empty? (socket/visible-queries demand false #{})))
    (is (= demand (socket/visible-queries demand true #{})))))
