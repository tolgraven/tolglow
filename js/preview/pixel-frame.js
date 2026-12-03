// Diffuser slots follow first appearance of each layout, then physical
// pixel indices. The JVM sends packed RGB and flags plus exact shutter values.
export const diffusedPixel = fixture => Boolean(fixture['pixel-layout-id'] && fixture['diffuser-radius-m']);

export function pixelOrder(fixtures) {
  const groups = new Map(), strips = [];
  for (const fixture of fixtures) {
    const layout = fixture['pixel-layout-id'];
    const group = groups.get(layout);
    if (group) group.push(fixture);
    else groups.set(layout, [fixture]);
  }
  let start = 0;
  for (const pixels of groups.values()) {
    pixels.sort((a, b) => a['pixel-index'] - b['pixel-index']);
    strips.push({start, pixels});
    start += pixels.length;
  }
  return strips;
}

export function pixelFrame(frame, count) {
  return count > 0 && frame?.rgba?.length === count * 4 &&
    frame?.shutters?.length === count * 2 && ArrayBuffer.isView(frame.rgba) &&
    ArrayBuffer.isView(frame.shutters);
}

const CUT = 1, STROBE = 2, MISSING_COLOR = 4;
const same = (a, b) => a === b || (Number.isNaN(a) && Number.isNaN(b));

export function samplePixelColors(previous, current, amount, output) {
  const {rgba, shutters} = current;
  for (let at = 0, shutter = 0; at < rgba.length; at += 4, shutter += 2) {
    const after = rgba[at + 3], before = previous.rgba[at + 3];
    const continuous = !(after & (CUT | STROBE | MISSING_COLOR)) &&
      !(before & (STROBE | MISSING_COLOR)) &&
      same(previous.shutters[shutter], shutters[shutter]) &&
      same(previous.shutters[shutter + 1], shutters[shutter + 1]);
    for (let i = at; i < at + 3; i++)
      output[i] = continuous ? previous.rgba[i] + (rgba[i] - previous.rgba[i]) * amount : rgba[i];
  }
  return output;
}

export function washedComponent(pixels, start, lower, mix, last, axis) {
  const b = Math.max(0, Math.min(8, pixels[(start + lower) * 4 + axis]));
  const c = Math.max(0, Math.min(8, pixels[(start + Math.min(last, lower + 1)) * 4 + axis]));
  const a = Math.max(0, Math.min(8, pixels[(start + Math.max(0, lower - 1)) * 4 + axis]));
  const d = Math.max(0, Math.min(8, pixels[(start + Math.min(last, lower + 2)) * 4 + axis]));
  return (1 - mix) * (.16 * a + .68 * b + .16 * c) + mix * (.16 * b + .68 * c + .16 * d);
}
