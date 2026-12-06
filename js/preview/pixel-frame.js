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

function diffuserIds(fixtures) {
  return pixelOrder((fixtures || []).filter(diffusedPixel))
    .flatMap(({pixels}) => pixels.map(({id}) => String(id)));
}

function writeKeyedPixel(row, rgba, at, shutters, shutter) {
  const color = row?.['emitted-color'];
  const hasColor = Array.isArray(color) && color.length === 3 && color.every(Number.isFinite);
  if (hasColor) rgba.set(color, at);
  rgba[at + 3] = (row?.['cut?'] ? CUT : 0) |
    (row?.strobe > 0 || row?.channels?.strobe > 0 ? STROBE : 0) |
    (hasColor ? 0 : MISSING_COLOR);
  shutters[shutter] = row?.shutter ?? NaN;
  shutters[shutter + 1] = row?.channels?.shutter ?? NaN;
}

// Studio compiles this once per committed/draft fixture pair. A packed sample
// belongs to the committed slot order, which can differ even at equal counts.
export function draftPixelProjector(committedFixtures, draftFixtures) {
  const source = diffuserIds(committedFixtures), target = diffuserIds(draftFixtures);
  if (source.length === target.length && target.every((id, i) => id === source[i])) return frame => frame;
  const byId = new Map(source.map((id, i) => [id, i]));
  const slots = target.map(id => byId.get(id));

  return (frame, values) => {
    if (!target.length || !pixelFrame(frame, source.length)) return null;
    const rgba = new Float32Array(target.length * 4);
    const shutters = new Float64Array(target.length * 2);
    for (let i = 0; i < slots.length; i++) {
      const slot = slots[i], at = i * 4, shutter = i * 2;
      if (slot === undefined) {
        const id = target[i];
        writeKeyedPixel(values && Object.hasOwn(values, id) ? values[id] : undefined, rgba, at, shutters, shutter);
      } else {
        for (let field = 0; field < 4; field++) rgba[at + field] = frame.rgba[slot * 4 + field];
        shutters[shutter] = frame.shutters[slot * 2];
        shutters[shutter + 1] = frame.shutters[slot * 2 + 1];
      }
    }
    return {rgba, shutters};
  };
}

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
