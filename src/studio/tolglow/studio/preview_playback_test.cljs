(ns tolglow.studio.preview-playback-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.state-socket :as socket]))

(deftest hidden-studio-keeps-the-room-queries-while-picture-in-picture-is-open
  (let [scene [:spatial/scene]
        pixels [:room/pixels]
        demand #{scene pixels [:audio/analysis]}
        visible (atom {})]
    (with-redefs [socket/present-queries! (fn [surface queries] (swap! visible assoc surface queries))]
      (socket/present-preview! true)
      (is (= #{scene pixels} (socket/visible-queries demand false (:pip @visible))))
      (is (= #{scene} (socket/visible-queries #{scene} false (:pip @visible))))
      (socket/present-preview! false)
      (is (nil? (:pip @visible)))
      (is (empty? (socket/visible-queries demand false #{})))
      (is (= demand (socket/visible-queries demand true #{}))))))

(deftest visible-detached-perform-keeps-only-its-requested-scene-and-signal-queries
  (let [scene [:spatial/scene]
        signals [:run-signals/status]
        timeline [:timeline/view {:follow? true}]
        cues [:visualization/cue-pads :main [0 0] 2]
        pixels [:room/pixels]
        demand #{scene signals pixels timeline cues}
        perform (conj socket/room-queries signals)]
    (is (= #{scene signals pixels} (socket/visible-queries demand false perform)))
    (is (= #{signals} (socket/visible-queries (disj demand scene pixels) false perform)))
    (is (empty? (socket/visible-queries demand false #{})))
    (is (= demand (socket/visible-queries demand true #{})))))
