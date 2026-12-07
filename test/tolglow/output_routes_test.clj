(ns tolglow.output-routes-test
  "Several physical sinks at once, routed and renumbered by universe (#440)."
  (:require [clojure.test :refer [deftest is testing]]
            [afterglow.output.artnet :as artnet]
            [afterglow.output.ola :as ola]
            [afterglow.output.sacn :as sacn]
            [tolglow.output :as output])
  (:import [java.net DatagramPacket DatagramSocket InetAddress]))

(defn- capture-opener [opened]
  (fn [kind]
    (fn [options]
      (let [sent (atom []) closes (atom 0) id [kind (:host options)]]
        (swap! opened conj id)
        {:send! (fn [universes frame] (swap! sent conj [frame (update-vals universes vec)]))
         :close! #(swap! closes inc)
         :description {:type kind :host (:host options)}
         ::sent sent ::closes closes}))))

(defn- buffer [& values] (byte-array (map unchecked-byte values)))

(deftest invalid-routes-are-refused-before-any-transport-opens
  (let [opened (atom []) opener (capture-opener opened)]
    (with-redefs [ola/open-ola! (opener :ola) artnet/open-artnet! (opener :artnet) sacn/open-sacn! (opener :sacn)]
      (doseq [options [{:outputs []}
                       {:outputs {:ola {}}}
                       {:outputs [{:ola {}}]}
                       {:outputs [{:ola {} :universes []}]}
                       {:outputs [{:ola {} :artnet {:host "h"} :universes [1]}]}
                       {:outputs [{:universes [1]}]}
                       {:outputs [{:ola :local :universes [1]}]}
                       {:outputs [{:artnet {:host "h"} :universes [0]}]}
                       {:outputs [{:artnet {:host "h"} :universes {1 32769}}]}
                       {:outputs [{:ola {} :universes [65536]}]}
                       {:outputs [{:ola {} :universes [-1]}]}
                       {:outputs [{:ola {} :universes [1 1]}]}
                       {:outputs [{:artnet {:host "h"} :universes {1 5 2 5}}]}
                       {:outputs [{:ola {} :universes [1.0]}]}
                       {:outputs [{:ola {} :universes [1]}] :ola {}}
                       {:outputs [{:ola {} :universes [1]}] :artnet {:host "h"}}
                       {:outputs [{:sacn {} :universes [64000]}]}
                       {:outputs [{:sacn {} :artnet {:host "h"} :universes [1]}]}
                       {:sacn {} :artnet {:host "h"}}
                       {:sacn :multicast}]]
        (is (thrown? clojure.lang.ExceptionInfo (output/open-sink! options)) (pr-str options)))
      (is (empty? @opened))
      (is (nil? (output/open-sink! {:ola nil :outputs nil})) "nil choices still mean preview")
      (is (nil? (output/open-sink! {:ola false :outputs false})) "false choices still mean preview")
      (is (empty? @opened))
      (output/open-sink! {:ola false :artnet {:host "h"}})
      (output/open-sink! {:outputs [{:ola nil :artnet {:host "r"} :universes [1]}]})
      (is (= [[:artnet "h"] [:artnet "r"]] @opened) "a nil or false driver key is not a second choice"))))

(deftest frames-fan-out-by-universe-with-renumbering-and-mirroring
  (let [opened (atom []) opener (capture-opener opened) sinks (atom [])]
    (with-redefs [ola/open-ola! (comp #(do (swap! sinks conj %) %) (opener :ola))
                  artnet/open-artnet! (comp #(do (swap! sinks conj %) %) (opener :artnet))]
      (let [sink (output/open-sink! {:outputs [{:ola {:host "usb"} :universes [1 2]}
                                               {:artnet {:host "node-a"} :universes {3 1 4 2}}
                                               {:artnet {:host "node-b"} :universes #{1}}]})
            [usb node-a node-b] @sinks]
        (is (= [[:ola "usb"] [:artnet "node-a"] [:artnet "node-b"]] @opened) "routes open in order")
        (is (= {:type :routes
                :routes [{:driver :ola :universes {1 1 2 2} :sink {:type :ola :host "usb"}}
                         {:driver :artnet :universes {3 1 4 2} :sink {:type :artnet :host "node-a"}}
                         {:driver :artnet :universes {1 1} :sink {:type :artnet :host "node-b"}}]}
               (:description sink)))
        ((:send! sink) {1 (buffer 1 2) 2 (buffer 3 4) 3 (buffer 5 6) 4 (buffer 7 8) 9 (buffer 9 9)} 17)
        (is (= [[17 {1 [1 2] 2 [3 4]}]] @(::sent usb)))
        (is (= [[17 {1 [5 6] 2 [7 8]}]] @(::sent node-a)) "show universes 3 and 4 renumbered to device 1 and 2")
        (is (= [[17 {1 [1 2]}]] @(::sent node-b)) "universe 1 mirrored to a second node")
        (testing "a route with none of its universes in the frame is not called"
          ((:send! sink) {2 (buffer 0 0)} 18)
          (is (= 1 (count @(::sent node-a))))
          (is (= [18 {2 [0 0]}] (last @(::sent usb)))))
        (is (thrown? clojure.lang.ExceptionInfo ((:send! sink) [[1 (buffer 0 0)]] 19)))
        ((:close! sink))
        ((:close! sink))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"closed" ((:send! sink) {1 (buffer 0 0)} 20)))
        (is (= [1 1 1] (map (comp deref ::closes) [usb node-a node-b])) "close is idempotent and reaches every route")))))

(deftest a-failing-route-is-retired-without-starving-the-others
  (let [delivered (atom []) attempts (atom 0)
        failing {:send! (fn [_ _] (swap! attempts inc) (throw (AssertionError. "usb gone"))) :close! (fn [])}
        healthy {:send! (fn [u f] (swap! delivered conj [f (keys u)])) :close! (fn [])}]
    (with-redefs [ola/open-ola! (constantly failing) artnet/open-artnet! (constantly healthy)]
      (let [sink (output/open-sink! {:outputs [{:ola {} :universes [1]} {:artnet {:host "h"} :universes [2]}]})
            error (try ((:send! sink) {1 (buffer 0 0) 2 (buffer 0 0)} 5) nil (catch Throwable e e))]
        (is (= "usb gone" (ex-message error)) "the failure, even an Error, still reaches the scheduler once")
        (is (= [[5 [2]]] @delivered) "the Art-Net route received its universe in the same frame")
        ((:send! sink) {1 (buffer 0 0) 2 (buffer 0 0)} 6)
        (is (= 1 @attempts) "the retired route is skipped on later frames")
        (is (= [[5 [2]] [6 [2]]] @delivered) "and the healthy route's frames publish without error"))))
  (with-redefs [ola/open-ola! (constantly {:send! (fn [_ _] (throw (ex-info "gone" {}))) :close! (fn [])})]
    (let [sink (output/open-sink! {:outputs [{:ola {} :universes [1]}]})]
      (is (thrown? clojure.lang.ExceptionInfo ((:send! sink) {1 (buffer 0 0)} 1)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Every output route has failed" ((:send! sink) {1 (buffer 0 0)} 2))
          "with every route retired, each frame fails as a single dead sink would"))))

(deftest an-opening-failure-closes-routes-already-opened
  (let [closes (atom [])]
    (with-redefs [ola/open-ola! (fn [{:keys [host]}] {:send! (fn [_ _]) :close! #(swap! closes conj host)})]
      (is (thrown? clojure.lang.ExceptionInfo
                   (output/open-sink! {:outputs [{:ola {:host "a"} :universes [1]}
                                                 {:ola {:host "b"} :universes [2]}
                                                 {:artnet {:host ""} :universes [3]}]})))
      (is (= ["b" "a"] @closes) "opened routes close in reverse order"))))

(deftest renumbered-artnet-route-addresses-the-device-port-address-on-the-wire
  (with-open [receiver (doto (DatagramSocket. 0 (InetAddress/getLoopbackAddress)) (.setSoTimeout 2000))]
    (let [sink (output/open-sink! {:outputs [{:artnet {:host "127.0.0.1" :port (.getLocalPort receiver)}
                                              :universes {7 1}}]})]
      (try
        ((:send! sink) {7 (buffer 255 0 128 64) 8 (buffer 1 1)} 1)
        (let [packet (DatagramPacket. (byte-array 600) 600)]
          (.receive receiver packet)
          (let [data (vec (take (.getLength packet) (.getData packet)))]
            (is (= [0 0] (subvec data 14 16)) "show universe 7 goes out as Art-Net universe 1, Port-Address 0")
            (is (= [-1 0 -128 64] (subvec data 18))))
          (is (thrown? java.net.SocketTimeoutException (.receive receiver (DatagramPacket. (byte-array 600) 600)))
              "unrouted show universe 8 is not sent"))
        (finally ((:close! sink)))))))

(deftest sacn-opens-alone-or-as-a-route-beside-ola-and-artnet
  (let [opened (atom []) opener (capture-opener opened) sinks (atom {})]
    (with-redefs [ola/open-ola! (comp #(do (swap! sinks assoc :ola %) %) (opener :ola))
                  artnet/open-artnet! (comp #(do (swap! sinks assoc :artnet %) %) (opener :artnet))
                  sacn/open-sacn! (comp #(do (swap! sinks assoc :sacn %) %) (opener :sacn))]
      (is (= {:type :sacn :host "node"} (:description (output/open-sink! {:sacn {:host "node"}}))))
      (let [sink (output/open-sink! {:outputs [{:ola {:host "usb"} :universes [1]}
                                               {:artnet {:host "a"} :universes [2]}
                                               {:sacn {:host "s"} :universes {3 63999}}]})]
        ((:send! sink) {1 (buffer 1 1) 2 (buffer 2 2) 3 (buffer 3 3)} 4)
        (is (= {:ola [[4 {1 [1 1]}]] :artnet [[4 {2 [2 2]}]] :sacn [[4 {63999 [3 3]}]]}
               (update-vals @sinks (comp deref ::sent))))))))

(deftest sacn-route-reaches-the-wire-renumbered
  (with-open [receiver (doto (DatagramSocket. 0 (InetAddress/getLoopbackAddress)) (.setSoTimeout 2000))]
    (let [sink (output/open-sink! {:outputs [{:sacn {:host "127.0.0.1" :port (.getLocalPort receiver)}
                                              :universes {5 300}}]})]
      (try
        ((:send! sink) {5 (buffer 9 8 7)} 1)
        (let [packet (DatagramPacket. (byte-array 700) 700)]
          (.receive receiver packet)
          (let [data (mapv #(bit-and 255 %) (take (.getLength packet) (.getData packet)))]
            (is (= [1 44] (subvec data 113 115)) "show universe 5 goes out as sACN universe 300")
            (is (= [0 9 8 7] (subvec data 125)) "start code then slots")))
        (finally ((:close! sink)))))))

(deftest plain-sacn-skips-universes-it-cannot-address-and-names-the-source
  (let [sent (atom []) options (atom nil)]
    (with-redefs [sacn/open-sacn! (fn [o] (reset! options o)
                                    {:send! (fn [u f] (swap! sent conj [f (sort (keys u))])) :close! (fn [])})]
      (let [sink (output/open-sink! {:sacn {}})]
        (is (= "Tolglow" (:source-name @options)) "Tolglow names the source unless configured")
        ((:send! sink) {0 (buffer 0 0) 1 (buffer 1 1) 64000 (buffer 2 2)} 3)
        ((:send! sink) {0 (buffer 0 0)} 4)
        (is (= [[3 [1]]] @sent) "universe 0 and 64000 are skipped instead of failing the frame; an empty frame is not sent")))
    (with-redefs [sacn/open-sacn! (fn [o] (reset! options o) {:send! (fn [_ _]) :close! (fn [])})]
      (output/open-sink! {:outputs [{:sacn {:source-name "Club"} :universes [1]}]})
      (is (= "Club" (:source-name @options))))))
