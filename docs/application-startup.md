# Starting a Tolglow show

Run `lein run` from the project root. It reads the ordered
configuration in [resources/tolglow.edn](../resources/tolglow.edn). The supplied
configuration starts a 40 Hz preview show and serves Studio on loopback port
8500. Physical output and device acquisition use explicit settings.

```sh
lein run --headless true
lein run --config ./club.edn
lein run --config my.venue/friday --port 8600
```

The JVM show host uses ZGC by default on the supported HotSpot JDKs. The
packaged macOS app also uses ZGC in Full JVM Clojure mode. For a show that needs
an explicit heap ceiling, `JVM_OPTS=-Xmx4g lein trampoline run` gives the
show JVM up to 4 GiB. [Airie output timing](https://github.com/tolgraven/tolglow/issues/1243)

`--config` accepts one EDN map or a qualified Clojure Var containing a map.
Set `TOLGLOW_CONFIG` to the same path or Var to select the venue whenever
`lein run` or zero-argument `app/start!` launches. An
explicit `--config` takes precedence. The installed project can therefore use its own fixtures, registry, functions
and setup modules from code. CLI overrides apply only to flags supplied. The
same entry point accepts `--output ola`, the OLA and Art-Net address options,
and `--trust-event-callbacks`.

## Config structure

The configuration follows the original `tolglow.config/data` convention.
`:init :components` lists required setup functions in order. `:init :modules`
and `:init :post` run next. Every module reads its top-level settings by ID.
Both `:osc false` and `:osc {:enabled false}` skip setup. Missing `:enabled`
means run. Required components always run. Before opening resources, Tolglow
checks the entire plan for duplicate IDs and missing enabled setup functions.

```clojure
(require '[tolglow.application :as app]
         '[tolglow.modules :as modules]
         '[tolglow.show :as show])

(def venue
  (-> (app/default-config)
      (assoc :hz 40 :web-server false
             :clock-sync {:enabled true :selected-source :midi-clock
                          :midi {:enabled? true :input-index 2}}
             :sensor-osc {:enabled true :address "127.0.0.1" :port-in 16012})
      (update-in [:init :post] conj :opening)))

(defn opening [context options]
  (let [runtime (get-in context [:modules :show])]
    {:value @(show/submit! runtime {:op :master/set :value 0.65})}))

(def running (app/start! venue (modules/register app/registry :opening opening)))
(:loaded-components (:application running))
(show/snapshot running)
(app/stop! running)
```

A module receives the context and its settings without `:enabled`. Its return
map can contain `:value` for later modules and `:stop!`, a zero-argument
cleanup. `app/stop!` runs cleanups once in reverse order. A startup failure
unwinds completed modules before propagating the error. Supply a zero-argument
`:abort!` when rollback differs from normal shutdown. For example, the show-state
module only replaces its save file after startup has finished successfully. For functions in your
own code, add `:init {:search-in-namespaces [my.venue.setup] ...}` to resolve
public functions whose names match module IDs; explicitly registered functions
take precedence.

## Built-in modules

| ID | Startup action |
| --- | --- |
| `:show` | Creates the runtime and starts its render and output schedules. Top-level `:hz` sets the frame rate. `:show` accepts runtime options including `:model`, `:workers`, `:ola`, `:artnet`, `:sacn` and routed `:outputs` ([outputs](outputs.md)). |
| `:push-3-display` | Off by default. Enable it on a host that drives a tethered Push 3 display. It starts the display's libusb scan on a background thread (about 25 s on macOS), so the scan overlaps startup. Startup does not wait for the scan. The module value is a promise of the receipt. A missing libusb gives a `:failed?` receipt, not an error. Optional `:library` selects a libusb path. While it is enabled, every Push 3 `connect-device!` without `:display` also opens the tethered screen by itself (see [push display](push-display-packaging.md#open-the-screen-automatically)); its other settings (`:browser-executable`, `:node-executable`, `:playwright-module`, `:url`, `:usb`) are the defaults for that. [Display start](push-display-packaging.md#display-start-and-refresh-rate) |
| `:fixtures` | Publishes fixture type `:definitions` and expands named `:patches` groups or installs a full fixture vector using the rig validator. See [fixture patch groups](fixture-patch-groups.md). |
| `:cue-pages` | Installs `:definitions` in order. Each page has an ID and a map from grid coordinates to registered cue IDs. |
| `:show-state` | Loads `:load-file` as a full Transit backup, runs `:actions` (command maps or zero-argument Clojure functions) in order and saves to `:save-file` during shutdown if configured. |
| `:sensors` | Installs `:sources` keyed by device ID. Each entry has the source's portable `:config` and `:pairing`. |
| `:osc` | Connects a generic OSC controller on `:port-in`. Its `:mappings` maps paths to commands, including cue launches and parameter changes. Set `:address` and `:port-out` for an outbound peer. Call the module value’s `:send!` with a path and OSC arguments. |
| `:sensor-osc` | Opens the paired sensor OSC receiver on `:address` and `:port-in`. Its actual bound port is in the module value. |
| `:clock-sync` | Configures the show’s synchronization manager and opens the enabled sources. An original `{:type :midi :device "…"}` selects a unique JVM MIDI input by name. |
| `:audio` | Starts PCM capture using the show audio manager and capture config. |
| `:waveforms` | Publishes `:definitions` to the waveform registry before subsequent modules run. |
| `:prefabs` | Registers the named materials in `:definitions`. Put this module before consumers of the material library. |
| `:variable-blocks` | Installs the show-wide `:bindings` using the registered materials and validates their input types. |
| `:expressive` | Applies the same validated device/parameter mappings as Studio. |
| `:agents` | Configures the owned agent manager. An empty options map makes the manager available without initiating a conversation. |
| `:web-server` | Attaches Ring/Jetty to the existing show. Host and actual bound port are available in the module value. |

Modules enable startup actions. The REPL can configure the same runtime and
operate it after launch. The application keeps process handles outside show
backups. Full show files preserve the saved model and its connection settings.

The show accepts independent native expression and calibrated movement backends
and a shared per-frame GPU wait budget. [Configure and inspect native rendering](native-shader-show.md)

## Capture a macOS audio input

Build the [Core Audio bridge](../native/AudioBridge/build) from the project root and
select it when launching the show. The helper uses the macOS SDK and runs separately
from the JVM, including for the Connections input list.

```sh
native/AudioBridge/build
TOLGLOW_AUDIO_BRIDGE="$PWD/target/audio-bridge/TolglowAudioBridge" lein run
```

A venue may set `:show {:audio-options {:core-audio-bridge "/absolute/path/to/TolglowAudioBridge"}}`
to select the same backend. Without a bridge, the host uses Java Sound.

Open **Connections**, choose a **Capture device**, and start capture.
Use the input's current sample rate and at most its available channel count. The
bridge reads the first requested channels when the input has more channels than
requested. The device keeps its current sample rate. Saved native choices use a
stable device ID. When a saved Java Sound index resolves by a unique name and
capture opens, the show saves the resolved ID. Select the input again if only
the index was saved or the matching name is ambiguous. **System default** tracks
the Mac's current default at Start.

From the running REPL, the same capture operations apply to the existing show handle.

```clojure
(require '[tolglow.show :as show])

(def inputs (show/audio-action! runtime :inputs {}))
;; Use an input from that list. See :nominal-sample-rate and :input-channels.
(def input (first (filter #(= "BlackHole 2ch" (:name %)) inputs)))

(when input
  (show/audio-action! runtime :start {:device-id (:device-id input)
                                      :sample-rate (:nominal-sample-rate input)
                                      :channels 2}))

(show/audio-action! runtime :status {})
(show/audio-action! runtime :stop {})
```

**Refresh devices** lists audio metadata without starting capture. **Stop**
can cancel a prepared stream before its first buffer. An unavailable
configured bridge or a lost capture stream appears as a Connections error. The
separate MIDI and audio return routes use their own providers.

## Use native MIDI ports on macOS

Build the [Afterglow CoreMIDI bridge](https://github.com/tolgraven/afterglow/tree/master/native/CoreMIDIBridge)
from the paired repository. Use its path in `TOLGLOW_MIDI_BRIDGE` or `:show :core-midi-bridge`.
Enable both bridges for a device refresh that keeps CoreMIDI and Core Audio outside the JVM.

```sh
"${AFTERGLOW_ROOT:-../afterglow}/native/CoreMIDIBridge/build"
TOLGLOW_MIDI_BRIDGE="${AFTERGLOW_ROOT:-$PWD/../afterglow}/target/coremidi-bridge/AfterglowCoreMIDIBridge" \
TOLGLOW_AUDIO_BRIDGE="$PWD/target/audio-bridge/TolglowAudioBridge" lein run
```

**Connections → Adapters → Refresh device lists** and the REPL use the same inventory.
Selecting a CoreMIDI port saves its port ID. A saved index and unique name can
move to that ID. A missing ID, or a previous index with an ambiguous or missing
name, requires reselection. Explicit controller connections can use the port IDs
shown by the same inventory.

```clojure
(show/sync-action! runtime :ports {})
(show/sync-action! runtime :status {})
;; Use the matching input and output :port-id values from the list.
(show/connect-device! runtime :midi {:session-id "controller"
                                     :input-port-id input-id :output-port-id output-id})
(show/disconnect-device! runtime "controller")
```

If the helper exits, its leases end with it. Disconnect the affected controller
sessions, refresh the device list, and reconnect to open new leases.

## Original startup behavior

The effects branch at `01146ec` runs `tolglow.core/activate-show`, initializes
logging, then passes the three `:init` lists to `tolglow.setup/init-by-ks`. Its
built-in setup functions include fixture patches, cue pages, controllers and
clock sync. Some depend on the original mutable Afterglow show. Calling that
entry point explicitly continues to run those functions. The functional host
accepts a prepared model in `:show {:model ...}`. The configured fixture module accepts group lists, channel records and pixel heads. Original page builders that draw directly on the mutable grid still need functional equivalents.

A smoke run used the original `tolglow.core/-main` with `:set-ns` required
and the OSC and terminal modules disabled. It confirmed the original order
and exposed a boolean flag bug: `:logging false` still ran. Both loaders now
honor boolean false as well as a settings map.
