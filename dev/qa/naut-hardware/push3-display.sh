#!/bin/sh
# Tethered Push 3 display steps for the Naut kit (docs/qualification/naut-hardware.md).
#
#   push3-display.sh status          IORegistry read only: location, interface-0 owner, libusb
#   push3-display.sh list            Afterglow list (reads cached descriptors, claims nothing)
#   push3-display.sh inspect         Afterglow inspect (opens the device, claims nothing)
#   push3-display.sh show-chart [S]  Claims interface 0 and shows Afterglow's chart for S seconds (default 12)
#                                    through tolglow.qa.naut-hardware/display-chart!, which prints and writes
#                                    a receipt (frames, transfer times, libusb errors). Afterglow's own
#                                    show-chart prints nothing on success.
#   push3-display.sh show-features [S] [PORT]
#                                    Check 8: claims interface 0 once, starts Studio on 127.0.0.1:PORT
#                                    (default 4310) and shows each display-dependent state (#547, #529,
#                                    #552, #530) for S seconds (default 15) through
#                                    tolglow.qa.naut-display-features. Needs node_modules and a Studio
#                                    production build. Input is a virtual Push 3; no MIDI port is opened.
#
# libusb_init on this Mac stalls 5 s for each of five unrelated USB devices
# (hubs and a drive), so claiming the display takes about 25 s before the
# first frame. That is libusb's macOS enumeration, not the Push 3.
#
# inspect and show-chart refuse while another process (Live's Push3 helper) holds
# a user client on the display interface. libusb's macOS open asks other device
# clients to close, so neither runs against a display Live still owns.
set -eu

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
command=${1:-status}
seconds=${2:-12}

# IORegistry reads; nothing here opens the device.
libusb_path() {
  for candidate in /opt/homebrew/lib/libusb-1.0.dylib /usr/local/lib/libusb-1.0.dylib; do
    if [ -f "$candidate" ]; then echo "$candidate"; return 0; fi
  done
  return 1
}

device=$(ioreg -p IOUSB -r -n "Ableton Push 3" -l -w0 -d1)
location=$(printf '%s\n' "$device" | sed -n 's/.*"locationID" = \([0-9]*\).*/\1/p' | head -1)
address=$(printf '%s\n' "$device" | sed -n 's/.*"USB Address" = \([0-9]*\).*/\1/p' | head -1)
if [ -z "${location:-}" ] || [ -z "${address:-}" ]; then
  echo "No tethered Ableton Push 3 in the IORegistry." >&2
  exit 2
fi
bus=$((location >> 24))
owners=''
if [ "$command" != list ]; then
  if ! interface=$(ioreg -r -n "Ableton Push 3 Display@0" -w0) ||
     ! printf '%s\n' "$interface" | grep -Eq '\+-o Ableton Push 3 Display@0[[:space:]]+<class '; then
    echo "Could not verify the tethered Push 3 display interface or its owner." >&2
    exit 4
  fi
  owners=$(printf '%s\n' "$interface" | sed -n 's/^.*+-o \([^<]*\) *<class AppleUSBHostInterfaceUserClient.*$/\1/p' | sed 's/ *$//' | tr '\n' ' ')
  case "$interface" in
    *'<class AppleUSBHostInterfaceUserClient'*) owners=${owners:-'unknown client'} ;;
  esac
fi

case "$command" in
  status)
    echo "push3.usb.location-id=$(printf '0x%08x' "$location")"
    echo "push3.libusb.bus=$bus"
    echo "push3.libusb.address=$address"
    echo "push3.display.interface-0.user-clients=${owners:-none}"
    if path=$(libusb_path); then echo "libusb=$path"; else echo "libusb=missing (install it, e.g. brew install libusb, with operator approval)"; fi
    exit 0 ;;
  list|inspect|show-chart|show-features) ;;
  *) echo "Use status, list, inspect, show-chart [seconds] or show-features [seconds] [port]" >&2; exit 64 ;;
esac

if [ "$command" != list ] && [ -n "$owners" ]; then
  echo "Interface 0 is held by: $owners. Quit Live (its Push3 helper must exit) and run status again." >&2
  exit 4
fi
if ! libusb_path >/dev/null; then
  echo "libusb 1.0 is not installed; Afterglow's Push 3 driver cannot run." >&2
  exit 3
fi

cd "$root"
export JVM_OPTS="${JVM_OPTS:--Xmx3g}"
case "$command" in
  list) set -- afterglow.control.devices.push-3.qualification list ;;
  inspect) set -- afterglow.control.devices.push-3.qualification inspect "$bus" "$address" ;;
  show-chart) set -- tolglow.qa.naut-hardware display-chart "$bus" "$address" "$seconds" ;;
  show-features)
    if [ ! -f resources/studio/js/main.js ] || [ ! -d node_modules/playwright-core ]; then
      echo "Check 8 needs npm ci and tolgraven-cpu run --mode host -- npm run studio:build in this worktree." >&2
      exit 5
    fi
    set -- tolglow.qa.naut-display-features "$bus" "$address" "${2:-15}" "${3:-4310}" ;;
esac
exec tolgraven-cpu run --mode host -- lein run -m "$@"
