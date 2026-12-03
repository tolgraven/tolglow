# Attended timeline zoom on Naut

This recipe uses Tolglow `fa42684139e747873f27e6a5f863c9eac012dcf9` and its workflow’s Afterglow pin `baf6c3687ebb41400236971a99435c530fb2a937`. The two controller arms differ in MIDI I/O ownership. The browser arm needs no controller. See [the attended handoff](https://github.com/tolgraven/tolglow/issues/646#issuecomment-7381153693).

## Start the preview

After `npm ci` and `npm run studio:build`, a stock `lein repl` can start the existing show and web components. Neither Art-Net nor OLA is configured here, so the show runs in preview mode. The REPL remains attached to the same owner as the Perform page.

```clojure
(require '[tolglow.application :as app]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[afterglow.control.devices.session :as session])

(def rt (app/start! {:init {:components [:show] :modules [:web-server]}
                     :show {:model (demo/model) :workspace-options nil :recovery false}
                     :web-server {:host "127.0.0.1" :port 0}}))
(def port (get-in rt [:application :modules :web-server :port]))
(defn zoom-readback []
  (let [snapshot (show/snapshot rt)]
    {:window (:request (show/timeline rt))
     :bpm (get-in snapshot [:transport :bpm])
     :master (:master snapshot)}))
```

Open Perform at the printed loopback port. The neutral window is eight bars on each side. Compare `zoom-readback` before and after each arm. At the end `(app/stop! rt)` closes the preview.

## Push 3 input-only

The reusable input-only adapter and prompt runner live in the archived #997 draft. The stock Java MIDI transport opens both an input and an output, so its port-index form cannot substitute for this adapter. To make the existing runner available to the stock REPL without changing the checkout, the maintainer can extract the single file to a temporary path.

```sh
qa_dir=$(mktemp -d)
git fetch --no-tags origin refs/pull/997/head
git show a4ae74024fbcf562193e8e5f9792ec27776f3b69:dev/tolglow/qa/naut_hardware.clj > "$qa_dir/naut_hardware.clj"
export TOLGLOW_NAUT_QA_FILE="$qa_dir/naut_hardware.clj"
```

The following REPL arm assumes the Push is in User Mode and Poly Aftertouch. The `:user-mode?` option asserts that mode. The library does not switch it. The two independent captures take the same CC in opposite directions, because the learner deliberately deduplicates addresses within one plan and releases its input when each plan completes.

```clojure
(load-file (System/getenv "TOLGLOW_NAUT_QA_FILE"))
(require '[tolglow.qa.naut-hardware :as naut]
         '[afterglow.control.codecs.push-3 :as codec]
         '[clojure.string :as str])

(def push3-input (naut/input-transport :push-3))

(defn encoder-sample! [prompt]
  (let [receipt (naut/capture-layout!
                  {:transport push3-input
                   :plan [{:kind :encoder :id :tempo :prompt prompt}]
                   :operator {:prompt! (:capture-prompt! (naut/console-operator))}})
        sample (get-in receipt [:samples 0 :bytes])]
    (when-not sample
      (throw (ex-info "No encoder CC captured" {:skipped (:skipped receipt)})))
    (mapv #(Integer/parseInt % 16) (str/split sample #" "))))

(def cw (encoder-sample! "Dedicated top-left encoder, one clockwise detent"))
(def ccw (encoder-sample! "Same encoder, one counterclockwise detent"))
(def layout (codec/capture {} {:kind :encoder :id :tempo :bytes cw}))
(assert (= layout (codec/capture {} {:kind :encoder :id :tempo :bytes ccw})))
(let [compiled (codec/compile-layout layout)]
  (assert (= [1 -1] (mapv #(:delta (codec/decode compiled %)) [cw ccw]))))

(def push3 (show/connect-device! rt :push-3
             {:session-id "timeline-push3" :user-mode? true
              :expression-mode :poly-aftertouch :timeline-zoom-encoder :tempo
              :layout layout :transport (assoc push3-input :send! (fn [_ _]))}))
```

The connection acquires a fresh lease from the same input adapter. The expected one-detent sequence is ±8 → ±4 → ±8 bars, with unchanged bpm and master level. The configured display is absent. `(show/disconnect-device! rt "timeline-push3")` closes the new lease.

[Archived input and capture implementation](https://github.com/tolgraven/tolglow/blob/a4ae74024fbcf562193e8e5f9792ec27776f3b69/dev/tolglow/qa/naut_hardware.clj#L403-L439) · [Capture bytes and relative encoding](https://github.com/tolgraven/afterglow/blob/baf6c3687ebb41400236971a99435c530fb2a937/src/afterglow/control/codecs/push_3.clj#L67-L86) · [Production transport attachment](https://github.com/tolgraven/tolglow/blob/fa42684139e747873f27e6a5f863c9eac012dcf9/src/tolglow/surface/push.clj#L258-L278)

## Push 2 normal duplex MIDI

The normal Push 2 profile requests 128 palette entries and sends User and Poly setup on completion. It can also send MIDI feedback during input and refresh, even without a display and with no scheduled refresh. This is a separate duplex MIDI arm. An input-only run can identify an address but cannot establish production zoom through the stock Push 2 profile.

```clojure
(require '[afterglow.control.devices.transports :as transports])
(transports/midi-ports)
;; in-port and out-port are the verified records from this inventory.
(def push2 (show/connect-device! rt :push-2
             {:session-id "timeline-push2"
              :timeline-zoom-encoder 14
              :input-index (:index in-port) :expected-input-name (:name in-port)
              :output-index (:index out-port) :expected-output-name (:name out-port)}))
(select-keys (session/snapshot push2) [:status :errors])
(select-keys (:local (session/snapshot push2)) [:ready? :fault])
(count (get-in (session/snapshot push2) [:local :palettes]))
```

The normal profile must be active with `:ready? true` and 128 entries. Default tempo-encoder zoom uses CC 14 on channel 0, with one clockwise detent and its inverse expected to move ±8 → ±4 → ±8. `(show/disconnect-device! rt "timeline-push2")` performs normal cleanup. Push 2 availability and physical I/O remain unverified.

[Stock MIDI transport](https://github.com/tolgraven/afterglow/blob/baf6c3687ebb41400236971a99435c530fb2a937/src/afterglow/control/devices/transports.clj#L121-L157) · [Palette readiness and setup](https://github.com/tolgraven/afterglow/blob/baf6c3687ebb41400236971a99435c530fb2a937/src/afterglow/control/devices/push_2.clj#L352-L371) · [CC and channel guard](https://github.com/tolgraven/tolglow/blob/fa42684139e747873f27e6a5f863c9eac012dcf9/src/tolglow/surface/push_2.clj#L152-L174)
