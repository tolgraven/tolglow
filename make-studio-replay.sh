#!/usr/bin/env bash
set -euo pipefail
out=${1:-.}
scratch=$(mktemp -d /tmp/tolglow-850-gif.XXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
ln -s "$(realpath "$out/studio-spatial-look.png")" "$scratch/frame-1.png"
ln -s "$(realpath "$out/studio-spatial-look-after-edit.png")" "$scratch/frame-2.png"
palette='[0:v]split[a][b];[a]palettegen=stats_mode=single:reserve_transparent=0[p];[b][p]paletteuse=new=1:dither=sierra2_4a'
output="$out/studio-spatial-look-replay.gif"
inputs=(-v error -filter_complex_threads 1 -framerate 1/2 -start_number 1 -i "$scratch/frame-%d.png")
ffmpeg "${inputs[@]}" -filter_complex "$palette" -frames:v 2 -gifflags 0 -loop 0 -final_delay 220 -y "$output"
ffmpeg "${inputs[@]}" -filter_complex "$palette,format=rgb24" -frames:v 2 -threads 1 -f framemd5 "$scratch/reference.md5"
ffmpeg -v error -i "$output" -frames:v 2 -pix_fmt rgb24 -threads 1 -f framemd5 "$scratch/decoded.md5"
awk -F ', *' '/^[0-9]/ {print $NF}' "$scratch/reference.md5" > "$scratch/reference.hashes"
awk -F ', *' '/^[0-9]/ {print $NF}' "$scratch/decoded.md5" > "$scratch/decoded.hashes"
cmp "$scratch/reference.hashes" "$scratch/decoded.hashes"
test "$(wc -l < "$scratch/decoded.hashes")" -eq 2
test "$(sort -u "$scratch/decoded.hashes" | wc -l)" -eq 2
ffprobe -v error -count_frames -select_streams v:0 -show_entries stream=codec_name,width,height,nb_read_frames,duration -of json "$output" > "$scratch/media.json"
jq -e '.streams[0] | .codec_name == "gif" and .nb_read_frames == "2" and (.duration | tonumber) == 4.2' "$scratch/media.json" > /dev/null
(
  cd "$out"
  printf '%s\n' 'SHA-256 of the two Chromium captures and encoded replay'
  sha256sum studio-spatial-look.png studio-spatial-look-after-edit.png studio-spatial-look-replay.gif
  printf '\n%s\n' 'Decoded RGB24 frame hashes, in order. They match the independently palette-quantized captures.'
  cat "$scratch/decoded.hashes"
  printf '\n%s\n' 'FFprobe'
  cat "$scratch/media.json"
) > "$out/replay-verification.txt"
