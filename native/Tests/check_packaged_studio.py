"""Boot the embedded GraalVM, execute a user's Clojure and load release assets."""
import argparse
import json
import os
import plistlib
from pathlib import Path
import subprocess
import tempfile
import time
import urllib.request


# Match the Studio Connections budget for registration retry and listing.
MIDI_INVENTORY_TIMEOUT_SECONDS = 14


def exercise(java, jar, environment):
    with tempfile.TemporaryDirectory(prefix="tolglow show: ") as path:
        folder = Path(path)
        # Require a second user namespace through the actual folder classloader.
        (folder / "fixture_setup.clj").write_text(
            '(ns fixture-setup (:import [java.lang.management ManagementFactory])) '
            '(defn enabled [_ _] '
            '(let [collectors (map #(.getName %) (ManagementFactory/getGarbageCollectorMXBeans))] '
            '(when-not (some #(.startsWith % "ZGC") collectors) '
            '(throw (ex-info "Expected ZGC in the bundled JVM" {:collectors (vec collectors)})))) '
            '(spit "started" "loaded") {})')
        (folder / "show.clj").write_text(
            "(ns show) (def config {:init {:components [:show] :modules [:enabled :web-server] "
            ":search-in-namespaces [(quote fixture-setup)]}})")
        ready = folder / "port"
        args = [str(java), "-XX:+UseZGC", "-Djava.awt.headless=true", "-cp", str(jar), "clojure.main",
                "-m", "tolglow.desktop", str(folder), str(ready)]
        with subprocess.Popen(args, stdin=subprocess.PIPE, cwd=folder, env=environment) as process:
            try:
                deadline = time.monotonic() + 140
                while not ready.exists():
                    if process.poll() is not None or time.monotonic() > deadline:
                        raise RuntimeError("Packaged Studio failed to start")
                    time.sleep(.1)
                assert (folder / "started").read_text() == "loaded"
                origin = "http://127.0.0.1:" + ready.read_text()
                for route, expected in [("/", b"app"), ("/studio/js/main.js", b"function")]:
                    with urllib.request.urlopen(origin + route, timeout=10) as response:
                        assert response.status == 200 and expected in response.read()
                def require_new_namespace(name):
                    filename = name.replace("-", "_") + ".clj"
                    (folder / filename).write_text(
                        f'(ns {name}) (defn mark [] (spit "{name}" "from REPL"))')
                    body = json.dumps({"source": f"(require '{name}) ({name}/mark)",
                                       "request-id": name}).encode()
                    request = urllib.request.Request(origin + "/api/repl/eval", data=body,
                                                     headers={"Content-Type": "application/json"})
                    with urllib.request.urlopen(request, timeout=15) as response:
                        events = [json.loads(line[6:]) for line in response if line.startswith(b"data: ")]
                    assert events[-1]["status"] == "completed", events
                    assert (folder / name).read_text() == "from REPL"

                require_new_namespace("late-fixture")
                with urllib.request.urlopen(origin + "/api/export", timeout=10) as response:
                    backup = response.read()
                    transit = response.headers.get_content_type()
                restore = urllib.request.Request(origin + "/api/import", data=backup,
                                                 headers={"Content-Type": transit})
                with urllib.request.urlopen(restore, timeout=20) as response:
                    result = json.load(response)
                    assert result.get("ack", result)["status"] == "accepted", result
                require_new_namespace("after-restore")
            finally:
                process.stdin.close()
                try:
                    process.wait(timeout=30)
                except subprocess.TimeoutExpired:
                    process.kill()
                    raise
            assert process.returncode == 0, process.returncode


def exercise_window(contents, environment):
    environment = environment.copy()
    helpers = {"TOLGLOW_AUDIO_BRIDGE": "TolglowAudioBridge", "TOLGLOW_MIDI_BRIDGE": "AfterglowCoreMIDIBridge"}
    for key in helpers:
        environment.pop(key, None)
    with tempfile.TemporaryDirectory(prefix="tolglow installed show ") as path:
        folder = Path(path)
        (folder / "show.clj").write_text(
            '(ns show (:require [clojure.data.json :as json]))\n'
            '(defn ready [context _]\n'
            '  (spit "ready.json" (json/write-str\n'
            '    {:port (get-in context [:modules :web-server :port])\n'
            '     :helpers [(System/getenv "TOLGLOW_AUDIO_BRIDGE") (System/getenv "TOLGLOW_MIDI_BRIDGE")]})) {})\n'
            '(def config {:show {:workspace-options nil :recovery false}\n'
            '             :init {:components [:show] :modules [:web-server :ready] :search-in-namespaces [\'show]}})\n')
        ready = folder / "ready.json"
        args = [contents / "MacOS/TolglowStudio", "--open-show", folder, "-show-engine", "Full JVM Clojure"]
        with subprocess.Popen(args, cwd=folder, env=environment) as process:
            try:
                deadline = time.monotonic() + 140
                while True:
                    if process.poll() is not None or time.monotonic() > deadline:
                        raise RuntimeError("The installed Studio window failed to start its show")
                    try:
                        receipt = json.loads(ready.read_text())
                        break
                    except (FileNotFoundError, json.JSONDecodeError):
                        pass
                    time.sleep(.1)
                assert receipt["helpers"] == [str(contents / "Helpers" / name) for name in helpers.values()], receipt
                origin = f"http://127.0.0.1:{receipt['port']}"

                def get(route, timeout=10):
                    request = urllib.request.Request(origin + route, headers={"Accept": "application/json"})
                    with urllib.request.urlopen(request, timeout=timeout) as response:
                        return json.load(response)

                for route, key, prefix, timeout in [("/api/audio/inputs", "device-id", "coreaudio:", 10),
                                           ("/api/sync/ports", "port-id", "coremidi:", MIDI_INVENTORY_TIMEOUT_SECONDS)]:
                    rows = get(route, timeout)
                    assert isinstance(rows, list) and all(row[key].startswith(prefix) for row in rows), route
                assert get("/api/audio")["state"] == "idle"
            finally:
                process.terminate()
                try:
                    process.wait(timeout=15)
                except subprocess.TimeoutExpired:
                    process.kill()
                    raise


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("app", type=Path)
    parser.add_argument("--window", action="store_true", help="also open a local show through the installed app")
    args = parser.parse_args()
    contents = args.app.resolve() / "Contents"
    with (contents / "Info.plist").open("rb") as metadata:
        identifier = plistlib.load(metadata)["CFBundleIdentifier"]
    if identifier != "se.tolgraven.tolglow.studio":
        raise RuntimeError(f"Unexpected Studio bundle identifier: {identifier}")
    subprocess.run(["codesign", "--verify", "--deep", "--strict", args.app.resolve()], check=True)
    for name in ["TolglowAudioBridge", "AfterglowCoreMIDIBridge"]:
        executable = contents / "Helpers" / name
        assert os.access(executable, os.X_OK), executable
        subprocess.run(["codesign", "--verify", "--strict", executable], check=True)
    resources = contents / "Resources"
    env = {**os.environ, "PATH": "/usr/bin:/bin", "JAVA_HOME": "/nonexistent"}
    exercise(resources / "runtime/bin/java", resources / "studio.jar", env)
    if args.window:
        exercise_window(contents, env)
