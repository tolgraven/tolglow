# Shared by subsystems/<tool>/bin/download: pinned, checksum-verified, idempotent installs
# into subsystems/<tool>/current, with archives cached in subsystems/<tool>/.download_cache.
set -euo pipefail

platform() {
  local os arch
  case "$(uname -s)" in Darwin) os=macos ;; Linux) os=linux ;; *) echo "Unsupported OS $(uname -s)" >&2; return 69 ;; esac
  case "$(uname -m)" in arm64|aarch64) arch=aarch64 ;; x86_64) arch=x64 ;; *) echo "Unsupported CPU $(uname -m)" >&2; return 69 ;; esac
  echo "$os-$arch"
}

sha256_of() { if command -v sha256sum >/dev/null; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -c1-64; }

# fetch <cache-dir> <url> <sha256>: print the path of the verified cached file.
fetch() {
  local cache="$1" url="$2" sha="$3" file
  file="$cache/$(basename "$url")"
  mkdir -p "$cache"
  if [[ ! -f "$file" || "$(sha256_of "$file")" != "$sha" ]]; then
    echo "Downloading $url" >&2
    curl --fail --location --silent --show-error --retry 3 "$url" --output "$file.part"
    [[ "$(sha256_of "$file.part")" == "$sha" ]] || { echo "Checksum mismatch for $url" >&2; rm -f "$file.part"; return 1; }
    mv "$file.part" "$file"
  fi
  echo "$file"
}

# install_archive <subsystem-dir> <url> <sha256> <strip-components>: unpack into current/.
install_archive() {
  local here="$1" url="$2" sha="$3" strip="$4" archive staging
  archive="$(fetch "$here/.download_cache" "$url" "$sha")"
  staging="$(mktemp -d "$here/.unpack.XXXXXX")"
  case "$archive" in
    *.zip) (cd "$staging" && unzip -q "$archive") ;;
    *) tar -xf "$archive" --strip-components="$strip" -C "$staging" ;;
  esac
  rm -rf "$here/current"
  mv "$staging" "$here/current"
  echo "$url" > "$here/current/.tolglow-pin"
}

# installed <subsystem-dir> <url>: true when current/ holds this exact pin.
installed() { [[ "$(cat "$1/current/.tolglow-pin" 2>/dev/null)" == "$2" ]]; }
