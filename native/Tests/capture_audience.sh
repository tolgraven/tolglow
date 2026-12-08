#!/usr/bin/env bash
# Capture the actual standalone Clip. Simulator radios cannot establish a stage session.
set -euo pipefail
native_root="$(cd "$(dirname "$0")/.." && pwd)"
output_dir="${1:?Pass an artifact directory}"
mkdir -p "$output_dir"
device="$(xcrun simctl list devices available -j | python3 -c 'import json,sys
devices = json.load(sys.stdin)["devices"]
phones = [d for runtime,group in sorted(devices.items(), reverse=True) if ".iOS-" in runtime for d in group if d["name"].startswith("iPhone")]
# A multi-display iPhone (e.g. iPhone Duo) makes `simctl io screenshot` ask which display.
print(next(d for d in phones if "Duo" not in d["name"])["udid"])')"
xcrun simctl boot "$device" || xcrun simctl bootstatus "$device" -b
xcrun simctl bootstatus "$device" -b
clip="$native_root/DerivedData/Build/Products/Debug-iphonesimulator/TolglowAudienceClip.app"
xcrun simctl install "$device" "$clip"
xcrun simctl io "$device" recordVideo "$output_dir/audience-clip.mp4" >/dev/null 2>&1 &
recorder=$!
trap 'kill -INT "$recorder" 2>/dev/null || true' EXIT
sleep 1
xcrun simctl launch "$device" se.tolgraven.tolglow.ios.Clip
sleep 3
xcrun simctl io "$device" screenshot "$output_dir/audience-clip.png"
kill -INT "$recorder"
wait "$recorder" || test -s "$output_dir/audience-clip.mp4"
trap - EXIT
