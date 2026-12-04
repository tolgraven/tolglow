// Observation of the existing Timeline browser fixture (#646).
import assert from 'node:assert/strict';
import transit from 'transit-js';

const protocol = 'tolglow-state/2';
const field = (map, key) => map?.get?.(transit.keyword(key));
const word = value => transit.isKeyword(value) ? String(value).slice(1) : value;
const read = payload => transit.reader('json').read(String(payload));

const timelineQuery = query => Array.isArray(query) && word(query[0]) === 'timeline/view' &&
  (field(query[1], 'follow?') === true || field(query[1], 'bars') === 8);
const viewFields = new Set(['runtime-id', 'show-id', 'epoch', 'frame-number', 'subscriptions']);
const sampleFields = new Set(['beat', 'time-ms', 'playing?', 'sections', 'grid']);

function relevant([root, query, part, value]) {
  return root === undefined || (viewFields.has(word(root)) &&
    (word(root) !== 'subscriptions' || query === undefined ||
      (timelineQuery(query) && (word(part) !== 'value' || value === undefined || sampleFields.has(word(value))))));
}

function changeEntry(parent, key, value, remove) {
  if (Array.isArray(parent)) {
    if (remove) throw new Error('A state patch cannot remove a vector entry');
    const copy = parent.slice();
    copy[key] = value;
    return copy;
  }
  // Keep decoded maps immutable. In transit-js 0.8.874, updating an
  // existing key via the mutable hashed map can leave its old value.
  const entries = [];
  parent.forEach((child, entry) => {
    if (!transit.equals(entry, key)) entries.push(entry, child);
  });
  if (!remove) entries.push(key, value);
  return transit.map(entries);
}

function applyChange(view, [op, path, value]) {
  const remove = word(op) === 'remove';
  if (!remove && word(op) !== 'set') throw new Error('Unsupported Timeline state patch');
  if (path.length === 0) {
    if (remove) throw new Error('A patch cannot remove the view');
    return value;
  }
  if (!relevant(path)) return view;
  const applyAt = (parent, index) => {
    const key = path[index];
    if (index === path.length - 1) return changeEntry(parent, key, value, remove);
    const child = Array.isArray(parent) ? parent[key] : parent.get(key);
    return changeEntry(parent, key, applyAt(child, index + 1), false);
  };
  return applyAt(view, 0);
}

function timelineSample(view, token) {
  let result;
  field(view, 'subscriptions')?.forEach((entry, query) => {
    if (timelineQuery(query) && (!result || field(query[1], 'follow?') === true)) result = entry;
  });
  if (!result) return null;
  const sample = field(result, 'value');
  const stale = field(result, 'stale');
  const sections = field(field(sample, 'sections'), 'items') || [];
  const boundaries = (key, value) => sections
    .filter(row => word(field(row, key)) === value)
    .map(row => ({label: field(row, 'label'), beat: field(row, 'start-beat')}));
  return {
    token,
    runtimeId: field(view, 'runtime-id'),
    showId: word(field(view, 'show-id')),
    epoch: field(view, 'epoch'),
    frame: field(view, 'frame-number'),
    stale: stale ? {reason: word(field(stale, 'reason')), frame: field(stale, 'frame-number')} : null,
    error: word(field(result, 'error')),
    beat: field(sample, 'beat'),
    timeMs: field(sample, 'time-ms'),
    playing: field(sample, 'playing?'),
    causal: boundaries('source', 'causal'),
    predicted: boundaries('state', 'predicted'),
    ticks: (field(field(sample, 'grid'), 'lines') || [])
      .map(row => ({kind: word(field(row, 'kind')), beat: field(row, 'beat')})),
  };
}

export function stateObserver(samples, faults) {
  let view;
  let token;
  const pending = new Map();
  return {
    received(payload) {
      try {
        const envelope = read(payload);
        const received = field(envelope, 'token');
        if (field(envelope, 'protocol') === protocol && typeof received === 'string') {
          // A query subscription can trigger a new baseline before the
          // browser acknowledges an earlier one on the same socket.
          pending.set(received, envelope);
          if (pending.size > 16) pending.delete(pending.keys().next().value);
        }
      } catch (error) {
        faults.push(String(error));
      }
    },
    sent(payload) {
      try {
        const message = read(payload);
        const op = word(field(message, 'op'));
        if (op === 'resync') {
          view = null;
          token = null;
          pending.clear();
        }
        if (op !== 'ack') return;
        const accepted = field(message, 'token');
        if (accepted === token) return;
        const envelope = pending.get(accepted);
        if (!envelope) throw new Error('A state ACK has no matching recorded envelope');
        pending.delete(accepted);
        const kind = word(field(envelope, 'kind'));
        if (kind === 'full') view = field(envelope, 'view');
        else if (kind === 'patch' && view && field(envelope, 'base-token') === token) {
          for (const change of field(envelope, 'changes')) view = applyChange(view, change);
        } else throw new Error('A recorded state patch has no matching base');
        token = accepted;
        const sample = timelineSample(view, token);
        if (sample) {
          if (samples.length === 4096) samples.splice(0, 2048);
          samples.push(sample);
        }
      } catch (error) {
        faults.push(String(error));
        view = null;
        token = null;
      }
    },
  };
}

export async function observeState(page, context) {
  const samples = [];
  const faults = [];
  page.on('websocket', socket => {
    if (new URL(socket.url()).pathname !== '/api/state/stream') return;
    const observer = stateObserver(samples, faults);
    socket.on('framereceived', ({payload}) => observer.received(payload));
    socket.on('framesent', ({payload}) => observer.sent(payload));
  });
  await context.addInitScript(() => {
    const sends = [];
    window.__timelineQaSends = sends;
    const send = WebSocket.prototype.send;
    WebSocket.prototype.send = function (data) {
      const result = send.call(this, data);
      if (typeof data === 'string' && data.length < 1024 && this.url.includes('/api/state/stream')) {
        // Only timestamps and small outbound frames are kept on Chrome's
        // main thread. Transit decoding happens in the Node test process.
        if (sends.length === 8192) sends.splice(0, 4096);
        sends.push([performance.now(), data]);
      }
      return result;
    };
  });
  return {
    async evidence() {
      const sends = await page.evaluate(() => window.__timelineQaSends);
      const ackTimes = new Map();
      for (const [at, payload] of sends) {
        const message = read(payload);
        const token = field(message, 'token');
        if (word(field(message, 'op')) === 'ack' && !ackTimes.has(token)) ackTimes.set(token, at);
      }
      return {
        samples: samples.map(sample => ({...sample, at: ackTimes.get(sample.token)})),
        faults: [...faults],
      };
    },
  };
}

export const captureGeometry = page => page.evaluate(() => {
  const grid = document.querySelector('#timeline-panel .timeline-grid .timeline-layer');
  const viewport = document.querySelector('#timeline-panel .timeline-viewport').getBoundingClientRect();
  const centre = viewport.x + viewport.width / 2;
  const ticks = [...grid.querySelectorAll('.timeline-tick')].map(el => ({
    kind: el.dataset.kind, x: el.getBoundingClientRect().x,
  }));
  const boundaries = selector => [...document.querySelectorAll('#timeline-panel .timeline-section' + selector)].map(el => ({
    label: el.querySelector('strong').textContent, x: el.getBoundingClientRect().x,
  }));
  return {at: performance.now(), viewport: {left: viewport.x, right: viewport.right, centre},
    grid: {x: grid.getBoundingClientRect().x, ppb: Number(grid.dataset.ppb), origin: Number(grid.dataset.origin)},
    ticks, causal: boundaries('[data-source=causal]'), predicted: boundaries('[data-state=predicted]')};
});

export const captureMotion = (page, duration) => page.evaluate(duration => new Promise(resolve => {
  const grid = document.querySelector('#timeline-panel .timeline-grid .timeline-layer');
  const frames = [];
  const read = rafAt => {
    const transform = grid?.isConnected ? getComputedStyle(grid).transform : 'none';
    const x = transform === 'none' ? null : new DOMMatrixReadOnly(transform).m41;
    const ppb = Number(grid?.dataset.ppb);
    const beat = x !== null && Number.isFinite(ppb) && ppb > 0
      ? Number(grid.dataset.origin) + (Number(grid.dataset.centre) - x) / ppb
      : null;
    // The browser gives all callbacks in one animation frame the same RAF
    // timestamp. The local read time shares the socket observer's clock.
    frames.push({at: performance.now(), rafAt, x, beat});
    if (rafAt - frames[0].rafAt < duration) requestAnimationFrame(read);
    else resolve(frames);
  };
  requestAnimationFrame(read);
}), duration);

function motion(frames) {
  const steps = frames.slice(1).map(({rafAt, x}, index) => ({
    dt: rafAt - frames[index].rafAt, dx: x - frames[index].x,
  }));
  const moved = steps.filter(step => step.dx !== 0);
  const sorted = moved.map(step => -step.dx).sort((a, b) => a - b);
  // Speed per step, so a late display frame is not mistaken for a jump.
  const speeds = steps.filter(step => step.dt > 0).map(step => -step.dx / step.dt * 1000).sort((a, b) => a - b);
  const seconds = (frames.at(-1).rafAt - frames[0].rafAt) / 1000;
  const intervals = steps.map(step => step.dt).sort((a, b) => a - b);
  return {frames: frames.length, seconds, movedFraction: moved.length / steps.length,
    forward: steps.every(step => step.dx <= 0.01),
    pixelsPerSecond: -(frames.at(-1).x - frames[0].x) / seconds,
    medianStep: sorted[Math.floor(sorted.length / 2)], maxStep: sorted.at(-1),
    speed: {median: speeds[Math.floor(speeds.length / 2)], p95: speeds[Math.floor(speeds.length * 0.95)], max: speeds.at(-1)},
    frameMs: {median: intervals[Math.floor(intervals.length / 2)], p95: intervals[Math.floor(intervals.length * 0.95)]}};
}

function fitBpm(frames, clock, pixelsPerBeat) {
  const [first] = frames;
  let timeSum = 0, xSum = 0, squaredTimeSum = 0, timeXSum = 0;
  for (const frame of frames) {
    const time = frame[clock] - first[clock];
    const x = frame.x - first.x;
    timeSum += time;
    xSum += x;
    squaredTimeSum += time * time;
    timeXSum += time * x;
  }
  const count = frames.length;
  const denominator = count * squaredTimeSum - timeSum * timeSum;
  return denominator > 0
    ? -(count * timeXSum - timeSum * xSum) / denominator / pixelsPerBeat * 60000
    : null;
}

export function recordDesktopMotion(measurements, bpm, frames, pixelsPerBeat) {
  const [first] = frames;
  const last = frames.at(-1);
  const timing = motion(frames);
  const readSeconds = (last.at - first.at) / 1000;
  const receipt = {bpm, pixelsPerBeat, frames, first, last, readSeconds, motion: timing,
    endpointBpm: {raf: timing.pixelsPerSecond / pixelsPerBeat * 60,
      read: readSeconds > 0 ? -(last.x - first.x) / readSeconds / pixelsPerBeat * 60 : null},
    fittedBpm: {raf: fitBpm(frames, 'rafAt', pixelsPerBeat), read: fitBpm(frames, 'at', pixelsPerBeat)}};
  // The report is saved even when a stock motion assertion below fails.
  (measurements.desktopMotion ??= {})[bpm] = receipt;
  return receipt;
}

export async function checkInitialDesktopMotion(measurements, frames, pixelsPerBeat, readTempo) {
  const {motion: before, endpointBpm: {raf: measuredTempo}} =
    recordDesktopMotion(measurements, 120, frames, pixelsPerBeat);
  assert.ok(before.forward, 'the timeline only moves forward while playing');
  assert.ok(before.movedFraction > 0.9, 'the playhead moves on display frames, not only on committed samples: ' + before.movedFraction);
  assert.ok(before.speed.p95 < before.speed.median * 2.5 && before.speed.max < before.speed.median * 6,
    'no jumps: speed in px/s ' + JSON.stringify(before.speed));
  const tempoBefore = await readTempo();
  assert.equal(tempoBefore, 120, 'the run starts at 120 BPM');
  assert.ok(Math.abs(measuredTempo - tempoBefore) < tempoBefore * 0.03,
    `scroll speed is the transport tempo: measured ${measuredTempo} BPM at ${pixelsPerBeat} px a beat, transport ${tempoBefore}`);
  return {before, tempoBefore, measuredTempo};
}

const usable = sample => Number.isFinite(sample?.at) && Number.isFinite(sample.beat) && !sample.error;
const sameOwner = (a, b) => a.epoch === b.epoch && a.showId === b.showId && a.runtimeId === b.runtimeId;
const geometryKey = sample => JSON.stringify([sample.causal, sample.ticks]);
const sameRows = (actual, expected, match) => actual.length === expected.length &&
  actual.every((row, index) => match(row, expected[index]));

export function compareGeometry(probe, samples) {
  // An ACK precedes the UI's render. Use a stable source bracket rather than
  // attribute a DOM read to whichever network packet happened to arrive last.
  const bracket = samples.filter(sample => usable(sample) && sample.at >= probe.at - 120 && sample.at <= probe.at + 35);
  const first = bracket[0];
  const {ppb, x, origin} = probe.grid;
  const {left, right, centre} = probe.viewport;
  // Both clipping halves share the ruler's coordinates.
  const xForBeat = beat => x + (beat - origin) * ppb;
  const future = x => x >= centre + 1 && x <= right - 1;
  // The query prefetched beyond the viewport may gain or lose offscreen blocks.
  const forecast = sample => sample.predicted.filter(row => future(xForBeat(row.beat)));
  const predicted = first ? forecast(first) : [];
  // Matched reference positions can move fractionally as the owner refits the lock.
  const stableForecast = sample => sameRows(forecast(sample), predicted,
    (row, anchor) => row.label === anchor.label && Math.abs(row.beat - anchor.beat) * ppb <= 0.5);
  if (!first || !bracket.some(sample => sample.at <= probe.at && !sample.stale) ||
      !bracket.some(sample => sample.at > probe.at && !sample.stale) ||
      !bracket.every(sample => sameOwner(first, sample) && geometryKey(first) === geometryKey(sample) && stableForecast(sample))) {
    return {status: 'unqualified', reason: 'No stable acknowledged geometry across the DOM read'};
  }
  const matches = (drawn, expected, identity) => sameRows(drawn, expected, (row, source) =>
    row[identity] === source[identity] && Math.abs(row.x - xForBeat(source.beat)) <= 2);
  const ownerTokens = bracket.map(sample => sample.token);
  const drawnForecast = probe.predicted.filter(row => future(row.x));
  const checks = {ticks: matches(probe.ticks, first.ticks, 'kind'), causal: matches(probe.causal, first.causal, 'label'),
    predicted: matches(drawnForecast, predicted, 'label')};
  const mismatches = Object.keys(checks).filter(group => !checks[group]);
  if (mismatches.length) return {status: 'mismatch', ownerTokens, mismatches};

  const positions = (drawn, expected) => drawn.map((row, index) => {
    const {beat, label} = expected[index];
    const expectedX = xForBeat(beat);
    return {label, beat, x: row.x, expectedX, errorPx: Math.abs(row.x - expectedX)};
  });
  const phrase = probe.ticks.filter(tick => tick.kind === 'phrase').map(tick => tick.x);
  const visible = positions(probe.causal, first.causal)
    .filter(row => row.expectedX >= left + 1 && row.expectedX <= centre)
    .map(row => ({...row, phraseErrorPx: Math.min(...phrase.map(tick => Math.abs(tick - row.x)))}));
  if (visible.length === 0 || phrase.length === 0) return {status: 'unqualified', reason: 'No visible causal boundary or phrase tick'};
  return {
    status: visible.some(row => row.phraseErrorPx > 2) ? 'aligned-with-owner-off-phrase' : 'aligned-with-owner-on-phrase',
    ownerTokens, visible, predictedVisible: positions(drawnForecast, predicted),
  };
}

export function compareMotion(frames, samples) {
  // The playhead blends over one advancing owner period and snaps at gaps of
  // 250 ms or jumps over 4.5 beats (timeline_model.cljs).
  const maxBlendMs = 250;
  const maxBlendBeats = 4.5;
  const beatTolerance = 0.003;
  const known = sample => usable(sample) && Number.isFinite(sample.timeMs);
  const sameCommit = (a, b) => known(a) && known(b) && sameOwner(a, b) &&
    a.timeMs === b.timeMs && a.beat === b.beat;
  const valid = frames.map((frame, i) => [frame.at, frame.rafAt, frame.x, frame.beat].every(Number.isFinite) &&
    (i === 0 || (frame.at > frames[i - 1].at && frame.rafAt > frames[i - 1].rafAt)));
  const invalidFrames = valid.filter(frame => !frame).length;
  const ordered = samples.filter(sample => Number.isFinite(sample?.at)).sort((a, b) => a.at - b.at);
  let next = 0;
  let latest;
  let prior;
  let commitAt;
  let blendUntil = null;
  let moved = 0;
  let heldAtCommit = 0;
  let intermediate = 0;
  let beyondCommit = 0;
  let backwards = 0;
  let unsettled = 0;
  let unpaired = 0;
  for (const [index, frame] of frames.entries()) {
    if (!valid[index]) continue;
    while (next < ordered.length && ordered[next].at <= frame.at) {
      const sample = ordered[next++];
      if (!sameCommit(sample, latest) || sample.playing !== latest.playing) {
        commitAt = sample.at;
        blendUntil = null;
        if (known(sample) && known(latest) && sample.playing && latest.playing && !sample.stale && sameOwner(sample, latest)) {
          const period = sample.timeMs - latest.timeMs;
          const advance = sample.beat - latest.beat;
          if (period > 0 && period < maxBlendMs && advance > 0 && advance <= maxBlendBeats) {
            blendUntil = sample.at + period;
          }
        }
      }
      latest = sample;
    }
    if (index === 0 || !valid[index - 1]) {
      prior = latest;
      continue;
    }
    const before = frames[index - 1];
    const dx = frame.x - before.x;
    if (dx !== 0) moved++;
    if (!(known(latest) && known(prior) && latest.playing && prior.playing && sameOwner(latest, prior))) unpaired++;
    else {
      const distance = latest.beat - frame.beat;
      if (frame.beat < before.beat - beatTolerance) backwards++;
      if (distance < -beatTolerance) beyondCommit++;
      if (dx === 0 && Math.abs(distance) <= beatTolerance) heldAtCommit++;
      if (sameCommit(latest, prior)) {
        // Qualify steps within the owner period measured from ACK. A repeat
        // of the same sample leaves the original window in place.
        if (blendUntil !== null && frame.at <= blendUntil && dx < 0 &&
            frame.beat > before.beat && distance > beatTolerance) intermediate++;
        if (before.at >= commitAt + maxBlendMs && Math.abs(distance) > beatTolerance) unsettled++;
      }
    }
    prior = latest;
  }
  const during = ordered.filter(sample => sample.at >= frames[0]?.at && sample.at <= frames.at(-1)?.at);
  const fresh = ordered.filter((sample, i) => sample.at >= frames[0]?.at && sample.at <= frames.at(-1)?.at &&
    known(sample) && !sample.stale && !sameCommit(sample, ordered[i - 1]));
  const gaps = fresh.slice(1).map((sample, i) => sample.at - fresh[i].at);
  const intervals = Math.max(0, frames.length - 1);
  return {
    intervals, invalidFrames, moved, movedFraction: intervals > 0 && invalidFrames === 0 ? moved / intervals : null, heldAtCommit,
    intermediate, beyondCommit, backwards, unsettled, unpaired, acceptedSamples: during.length,
    staleSamples: during.filter(sample => sample.stale).length, freshSamples: fresh.length,
    maxFreshGapMs: gaps.length > 0 ? Math.max(...gaps) : null,
    firstFreshMs: fresh.length > 0 ? fresh[0].at - frames[0].at : null,
    lastFreshAgoMs: fresh.length > 0 ? frames.at(-1).at - fresh.at(-1).at : null,
  };
}
