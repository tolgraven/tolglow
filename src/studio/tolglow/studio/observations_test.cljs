(ns tolglow.studio.observations-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [tolglow.studio.observations :as obs]))

(deftest only-visible-live-grants-can-publish-a-completion
  (async done
    (let [pending (atom []) sent (atom []) clock (atom 50) visible (atom true)
          control (assoc (obs/controller #(deref clock) #(swap! sent conj [%1 %2])) :visible? #(deref visible))
          request {:stream "socket" :query [:studio/observation-demand :rig]
                   :sources {:sample {:sampler ::hold :interval-ms 25 :token "grant" :show {:show-id :show/club :epoch 0}}}}
          frame! #(obs/present! control nil "show/club" 0 42)
          turn! #(js/Promise. (fn [resolve _] (js/setTimeout resolve 0)))]
      (obs/register-sampler! ::hold (fn [_] (js/Promise. (fn [resolve _] (swap! pending conj resolve)))))
      (frame!)
      (is (empty? @pending))
      (obs/configure! control request)
      (obs/present! control nil "previous" 0 101)
      (obs/present! control nil "show/club" 1 0)
      (is (empty? @pending) "A stale image never takes a read under a new show grant")
      (frame!)
      (swap! clock + 50)
      (frame!)
      (is (= 1 (count @pending)) "A slow read cannot start a second read")
      (obs/configure! control nil)
      (obs/configure! control request)
      (frame!)
      (is (= 2 (count @pending)))
      ((first @pending) [1 2 3])
      ((second @pending) [4 5 6])
      (-> (turn!)
          (.then (fn []
                   (is (= [[4 5 6]] (mapv (comp :value second) @sent)) "Only the remounted slot can complete")
                   (is (= 42 (:frame-number (second (first @sent)))))
                   (frame!)
                   (is (= 2 (count @pending)) "The source observes its own minimum interval")
                   (swap! clock + 50)
                   (frame!)
                   ((last @pending) [4 5 6])
                   (turn!)))
          (.then (fn []
                   (is (= 1 (count @sent)) "Unchanged samples generate no packet")
                   (swap! clock + 50)
                   (frame!)
                   (reset! visible false)
                   ((last @pending) [7 8 9])
                   (turn!)))
          (.then (fn []
                   (frame!)
                   (is (= 4 (count @pending)))
                   (is (= 1 (count @sent)) "A read finishing after hide cannot publish")
                   (obs/configure! control nil)
                   (reset! visible true)
                   (frame!)
                   (is (= 4 (count @pending)))))
          (.catch (fn [e] (is false (str e))))
          (.finally (fn [] (swap! obs/samplers dissoc ::hold) (done)))))))

(deftest a-deferred-observation-publishes-the-owned-image-and-its-frame-number
  (async done
    (let [pending (atom []) sent (atom []) calls (atom []) clock (atom 50)
          control (obs/controller #(deref clock) #(swap! sent conj [%1 %2]))
          request {:stream "socket" :query [:studio/observation-demand :rig]
                   :sources {:probe {:sampler ::image :interval-ms 25 :token "grant"
                                     :show {:show-id :show/club :epoch 0}}}}
          capture (fn [center?]
                    (swap! calls conj center?)
                    (js/Promise. (fn [resolve _] (swap! pending conj resolve))))
          present! (fn [epoch frame] (obs/present! control nil "show/club" epoch frame capture))
          image (fn [epoch frame rgb]
                  #js {:canvas #js {:rgb rgb} :showId "show/club" :epoch epoch :showFrame frame})
          turn! #(js/Promise. (fn [resolve _] (js/setTimeout resolve 0)))]
      (obs/register-sampler! ::image #(aget % "rgb"))
      (present! 0 41)
      (is (empty? @calls) "A presentation without demand starts no capture")
      (obs/configure! control request)
      (present! 0 41)
      (swap! clock + 50)
      (present! 0 42)
      (is (= [false] @calls) "The custom canvas reader requests one whole image")
      ((first @pending) (image 0 43 [98 9 12]))
      (-> (turn!)
          (.then (fn []
                   (is (= [{:frame-number 43 :value [98 9 12]}]
                          (mapv #(select-keys (second %) [:frame-number :value]) @sent)))
                   (present! 0 44)
                   (obs/configure! control (-> request
                                               (assoc-in [:sources :probe :token] "restored")
                                               (assoc-in [:sources :probe :show :epoch] 1)))
                   (present! 1 1)
                   ((second @pending) (image 0 44 [255 0 0]))
                   ((nth @pending 2) (image 1 2 [0 255 0]))
                   (turn!)))
          (.then (fn []
                   (is (= [["grant" 43 [98 9 12]] ["restored" 2 [0 255 0]]]
                          (mapv #((juxt :token :frame-number :value) (second %)) @sent)))))
          (.catch (fn [e] (is false (str e))))
          (.finally (fn [] (obs/configure! control nil) (swap! obs/samplers dissoc ::image) (done)))))))

(deftest changing-or-withdrawing-the-grant-cancels-a-shared-image-request
  (let [component #js {} engine #js {} cancelled (atom 0)
        request {:stream "before" :query [:studio/observation-demand :rig]
                 :sources {:probe {:sampler :center-rgb :interval-ms 25 :token "grant"
                                   :show {:show-id :show/club :epoch 0}}}}
        remounted (assoc request :stream "after")]
    (aset engine "cancelObservation" #(swap! cancelled inc))
    (obs/bind! component engine request)
    (obs/bind! component engine request)
    (is (zero? @cancelled) "An unchanged grant keeps its pending image request")
    (obs/bind! component engine remounted)
    (is (= 1 @cancelled) "A new stream needs a fresh image even for the same show and epoch")
    (obs/bind! component engine nil)
    (is (= 2 @cancelled) "Withdrawing the last grant releases the request")))

(deftest replacing-and-withdrawing-an-active-reader-aborts-its-work
  (async done
    (let [sent (atom []) held (atom []) control (obs/controller (constantly 50) #(swap! sent conj [%1 %2]))
          query [:studio/observation-demand :rig]
          request {:stream "s" :query query
                   :sources {:coord {:sampler ::position :interval-ms 25 :token "t"
                                     :show {:show-id :show/club :epoch 0}}}}
          frame! #(obs/present! control nil "show/club" 0 51)
          turns #(js/Promise. (fn [resolve _] (js/setTimeout resolve 0)))
          reader (fn [_ signal]
                   (js/Promise. (fn [resolve _] (swap! held conj {:signal signal :finish resolve}))))]
      (obs/register-sampler! ::position {:abortable? true} reader)
      (obs/configure! control request)
      (frame!)
      (is (false? (.-aborted (:signal (first @held)))))
      (obs/register-sampler! ::position {:abortable? true} reader)
      (is (false? (.-aborted (:signal (first @held)))) "Same implementation keeps its in-flight work")
      (obs/register-sampler! ::position (fn [_] [4 5 6]))
      (is (true? (.-aborted (:signal (first @held)))) "A new implementation aborts before the next frame")
      (frame!)
      (-> (turns)
          (.then (fn []
                   (is (= [[4 5 6]] (mapv (comp :value second) @sent)))
                   ((:finish (first @held)) [1 2 3])
                   (is (= 2 (:sequence (second (first @sent)))) "Hot replacement preserves sequence order")
                   (obs/register-sampler! ::position {:abortable? true} reader)
                   (frame!)
                   (is (= 2 (count @held)))
                   (obs/configure! control nil)
                   (is (true? (.-aborted (:signal (second @held)))))
                   ((:finish (second @held)) [7 8 9])
                   (turns)))
          (.then (fn []
                   (is (= 1 (count @sent)))
                   (is (= 2 (count @held)))))
          (.catch (fn [error] (is false (str error))))
          (.finally (fn []
                      (obs/configure! control nil)
                      (swap! obs/samplers dissoc ::position)
                      (done)))))))

(defn- synchronous-grant [samplers token]
  {:stream "s" :query [:studio/observation-demand :rig]
   :sources (into (array-map) (for [[id sampler] samplers]
                                [id {:sampler sampler :interval-ms 25 :token token
                                     :show {:show-id :club :epoch 0}}]))})

(deftest withdrawal-and-replacement-during-another-read-take-effect-within-the-frame
  (let [control (obs/controller (constantly 50) (fn [_ _]))
        calls (atom [])
        frame! #(obs/present! control nil "club" 0 10)
        grant (synchronous-grant [[:first ::first] [:second ::second]] "t")]
    (try
      (obs/register-sampler! ::first (fn [_] (swap! calls conj :first) (obs/configure! control nil)))
      (obs/register-sampler! ::second (fn [_] (swap! calls conj :obsolete)))
      (obs/configure! control grant)
      (frame!)
      (is (= [:first] @calls))
      (is (empty? @(:slots control)) "A revoked second slot is never reinserted")
      (reset! calls [])
      (obs/register-sampler! ::first
        (fn [_] (swap! calls conj :first)
          (obs/register-sampler! ::second (fn [_] (swap! calls conj :replacement)))))
      (obs/configure! control grant)
      (frame!)
      (is (= [:first] @calls))
      (frame!)
      (is (= [:first :replacement] @calls))
      (finally
        (obs/configure! control nil)
        (swap! obs/samplers dissoc ::first ::second)))))

(deftest synchronous-abort-can-withdraw-or-replace-a-new-grant
  (let [control (obs/controller (constantly 50) (fn [_ _]))
        calls (atom [])
        first-grant (synchronous-grant [[:position ::cancel-me]] "first")
        next-grant (synchronous-grant [[:position ::cancel-me]] "next")
        frame! #(obs/present! control nil "club" 0 10)
        reader (fn [on-abort] (fn [_ signal]
                                (.addEventListener signal "abort" on-abort #js {:once true})
                                (js/Promise. (fn [_ _]))))]
    (try
      (obs/register-sampler! ::cancel-me {:abortable? true} (reader #(obs/configure! control nil)))
      (obs/configure! control first-grant)
      (frame!)
      (obs/configure! control next-grant)
      (obs/register-sampler! ::cancel-me (fn [_] (swap! calls conj :withdrawn)))
      (frame!)
      (is (empty? @calls))
      (is (empty? @(:slots control)) "Registry changes cannot resurrect a grant withdrawn during abort")
      (obs/register-sampler! ::cancel-me {:abortable? true}
        (reader #(obs/register-sampler! ::cancel-me (fn [_] (swap! calls conj :current)))))
      (obs/configure! control first-grant)
      (frame!)
      (obs/configure! control next-grant)
      (frame!)
      (is (= [:current] @calls))
      (finally
        (obs/configure! control nil)
        (swap! obs/samplers dissoc ::cancel-me)))))

(deftest nested-registry-notification-keeps-every-canvas-on-its-latest-grant
  (let [a (obs/controller (constantly 0) (fn [_ _]))
        b (obs/controller (constantly 0) (fn [_ _]))
        grant (synchronous-grant [[:position ::shared]] "shared")
        frame! #(obs/present! % :canvas "club" 0 1)
        replaced (atom false) calls (atom [])
        replace! (fn []
                   (when (compare-and-set! replaced false true)
                     (obs/configure! b nil)
                     (obs/register-sampler! ::shared (fn [_] (swap! calls conj :latest)))))
        read! (fn [_ signal]
                (.addEventListener signal "abort" replace! #js {:once true})
                (js/Promise. (fn [_ _])))]
    (try
      (obs/register-sampler! ::shared {:abortable? true} read!)
      (doseq [control [a b]] (obs/configure! control grant) (frame! control))
      (obs/register-sampler! ::shared (fn [_] (swap! calls conj :superseded)))
      (doseq [control [a b]] (frame! control))
      (is (= [:latest] @calls))
      (is (empty? @(:slots b)))
      (finally
        (doseq [control [a b]] (obs/configure! control nil))
        (swap! obs/samplers dissoc ::shared)))))
