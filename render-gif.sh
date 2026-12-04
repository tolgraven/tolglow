#!/usr/bin/env bash
set -euo pipefail
frames=$(cd -- "${1:?Frame directory is required}" && pwd)
output=${2:?GIF path is required}
if [[ $output != /* ]]; then output="$PWD/$output"; fi
list=$(mktemp "$frames/retarget-frames.XXXXXX")
trap 'rm -f -- "$list"' EXIT
cat > "$list" <<'FRAMES'
file 01-current.png
duration 1.30
file 02-configured.png
duration 1.55
file 03-refused.png
duration 1.60
file 04-next-bar.png
duration 2.00
file 04-next-bar.png
FRAMES
ffmpeg -v error -y -threads 1 -filter_complex_threads 1 -f concat -safe 0 -i "$list" \
  -filter_complex 'fps=10,scale=1200:-2:flags=lanczos,split[a][b];[a]palettegen=max_colors=128[p];[b][p]paletteuse=dither=bayer:bayer_scale=4' \
  -loop 0 "$output"
