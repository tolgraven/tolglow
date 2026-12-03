#!/usr/bin/env bash
set -euo pipefail
media_dir=$(cd "$(dirname "$0")" && pwd)
frames_dir=$(mktemp -d)
trap 'rm -rf -- "$frames_dir"' EXIT
bold=/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf
regular=/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf
label_frame() {
  local source=$1 title=$2 summary=$3 output=$4
  magick -limit thread 1 -size 1440x94 canvas:'#213026' \
    -font "$bold" -pointsize 30 -fill '#e7f2e4' -annotate +32+39 "$title" \
    -font "$regular" -pointsize 19 -fill '#c9dac9' -annotate +32+72 "$summary" \
    "$frames_dir/banner.png"
  magick -limit thread 1 "$frames_dir/banner.png" "$media_dir/$source" -append +repage "$output"
}
label_frame look-frame-first.png 'Committed frame 6  ·  Look group rows' \
  'Moving-head aim [0.345, 0, −0.617]    /    140 strip pixels' "$frames_dir/frame-6.png"
label_frame look-frame-next.png 'Committed frame 7  ·  Stage meters' \
  'Moving-head aim [−0.267, 0, −0.655]    /    140 strip pixels' "$frames_dir/frame-7.png"
magick -limit thread 1 -delay 220 "$frames_dir/frame-6.png" "$frames_dir/frame-7.png" \
  -loop 0 +dither -colors 256 -layers optimize "$media_dir/committed-look-replay.gif"
