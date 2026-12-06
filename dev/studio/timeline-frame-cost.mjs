// Installed before Studio starts. The Room sampler opens and closes each
// window in the document, at the same boundaries as its presentation count.
export function installCallbackMeter(target = window) {
  const raf = target.requestAnimationFrame.bind(target);
  let sample, roomActive = false;
  target.document.addEventListener('tolglow-preview-activity', event => {
    roomActive = event.detail;
    if (sample && !roomActive) sample.interrupted = true;
  }, true);
  const observeFocus = () => {
    if (sample?.controls && (target.document.hidden || !target.document.hasFocus()))
      sample.controls.focusInterrupted = true;
  };
  target.document.addEventListener('visibilitychange', observeFocus);
  target.addEventListener?.('blur', observeFocus);

  const controlSignature = value => value && typeof value === 'object' ? JSON.stringify(value) : value;
  const inspect = current => {
    if (!current.controls) return;
    const start = target.performance.now();
    observeFocus();
    const snapshot = target.readTimelineBudgetControls(), controls = current.controls;
    controls.observations++;
    if (controls.observations === 1) {
      controls.first = snapshot;
      current.controlSignatures = Object.entries(snapshot).map(([key, value]) => [key, controlSignature(value)]);
    }
    for (const [key, signature] of current.controlSignatures) {
      if (!controls.changed.includes(key) && controlSignature(snapshot[key]) !== signature)
        controls.changed.push(key);
    }
    controls.costs.push(target.performance.now() - start);
  };
  target.startRoomPassSample = () => {
    sample = {rows: [], interrupted: !roomActive};
    if (target.readTimelineBudgetControls) {
      sample.controls = {first: {}, changed: [], observations: 0, focusInterrupted: false, costs: []};
      inspect(sample);
    }
  };
  target.finishRoomPassSample = () => {
    if (!sample) return;
    inspect(sample);
    const {rows, interrupted, controls} = sample;
    sample = null;
    // A sample can start or finish partway through a refresh. Only compare
    // buckets bounded by a different frame timestamp on both sides.
    return {rows: rows.slice(1, -1), interrupted, ...(controls && {controls})};
  };
  target.requestAnimationFrame = callback => {
    if (typeof callback !== 'function') return raf(callback);
    return raf(function(time) {
      const current = sample;
      if (!current) return callback.call(this, time);
      let frame = current.rows.at(-1);
      if (!frame || frame.time !== time) {
        frame = {time, costMs: 0, callbacks: 0};
        current.rows.push(frame);
        inspect(current);
      }
      const start = target.performance.now();
      try { return callback.call(this, time); }
      finally {
        frame.costMs += target.performance.now() - start;
        frame.callbacks++;
      }
    });
  };
}

export function frameCostSummary(rows) {
  if (!rows.length) throw new Error('No complete animation frames in the sample');
  const costs = rows.map(row => row.costMs).sort((a, b) => a - b);
  const at = q => costs[Math.ceil(costs.length * q) - 1];
  return {median: at(.5), p95: at(.95), max: costs.at(-1)};
}

// Read the matched experiment's renderer inputs once per document frame,
// outside the timed callbacks.
export function installTimelineBudgetControls() {
  const cachedValues = new WeakMap();
  // The Room feed reuses immutable rig and converted fixture values.
  const signature = value => {
    if (value == null || typeof value !== 'object') return value ?? null;
    if (!cachedValues.has(value)) cachedValues.set(value, JSON.stringify(value));
    return cachedValues.get(value);
  };
  window.readTimelineBudgetControls = () => {
    const canvas = document.getElementById('preview');
    const preview = canvas?.tolglowPreview;
    const renderer = preview?.fallback || preview;
    const telemetry = preview?.getTelemetry() || {};
    const snapshot = renderer?.snapshot;
    const panel = document.getElementById('timeline-panel');
    const output = snapshot?.output?.values;
    return {
      timelineOpen: panel?.dataset.open === 'true',
      focusedElement: document.activeElement?.tagName ?? null,
      rig: signature(snapshot?.rig),
      scene: {
        runtime: snapshot?.['runtime-id'] ?? null, show: snapshot?.['show-id'] ?? null, epoch: snapshot?.epoch ?? null,
        editor: snapshot?.editor ?? null, surfaces: snapshot?.['video-surfaces'] ?? null,
        volumes: snapshot?.['spatial-volumes'] ?? null, glassMeshes: snapshot?.['glass-meshes'] ?? null,
        glassVolumes: snapshot?.['glass-volumes'] ?? null,
      },
      renderer: {thread: telemetry.thread ?? (renderer ? 'main' : null), device: telemetry.deviceRenderer ?? null,
        software: telemetry.softwareRenderer ?? null, reducedMotion: matchMedia('(prefers-reduced-motion: reduce)').matches},
      targetHz: telemetry.targetRefreshHz ?? null,
      tier: {requested: renderer?.qualityChoice ?? null, actual: telemetry.quality ?? null},
      raster: {scene: telemetry.pixels ?? null, backing: canvas && [canvas.width, canvas.height],
        display: telemetry.displayPixels ?? null, scale: telemetry.renderScale ?? null,
        samples: telemetry.sceneSamples ?? null, viewport: [innerWidth, innerHeight, devicePixelRatio]},
      camera: {name: renderer?.cameraName ?? null, position: telemetry.camera ?? null, target: telemetry.target ?? null,
        up: renderer?.camera?.up.toArray() ?? null, fov: renderer?.camera?.fov ?? null},
      lighting: {output: output ? Object.entries(output).map(([id, value]) => [id, signature(value)]) : null,
        atmosphere: snapshot?.output?.atmosphere ?? null,
        master: snapshot?.master ?? null, blackout: snapshot?.['blackout?'] ?? null,
        mode: telemetry.lightingMode ?? null, work: telemetry.workLight ?? null, fog: telemetry.fogAmount ?? null,
        fogTime: telemetry.fog?.time ?? null,
        film: telemetry.film ?? null, active: telemetry.activeLights ?? null, slots: telemetry.slotIds ?? null,
        shadows: telemetry.shadowCount ?? null, budget: telemetry.lightBudget ?? null},
    };
  };
}

export const timelineBudgetOrder = ['hidden-before', 'open', 'hidden-after'];

function calibrateDisplay(arms, {profileDir, samples} = {}) {
  if (!profileDir || !Array.isArray(samples) || !samples.length)
    return {reason: 'Missing independent foreground display samples'};
  const windows = arms.map(arm => arm.room.sampleBoundaryEpochMs);
  if (windows.some(window => !Number.isFinite(window?.start) || !(window.end > window.start)))
    return {reason: 'Missing sample boundaries for foreground display calibration'};
  const from = windows[0].start, to = windows.at(-1).end;
  const observed = samples.filter(sample => Number.isFinite(sample.atEpochMs) && sample.atEpochMs >= from && sample.atEpochMs <= to)
    .sort((a, b) => a.atEpochMs - b.atEpochMs);
  const first = observed[0];
  if (!first?.displayId || !Number.isFinite(first.refreshHz) || !(first.refreshHz > 0) ||
      !Number.isInteger(first.pid) || !(first.pid > 0) || !Number.isInteger(first.windowId) || !(first.windowId > 0) ||
      observed.some(sample => sample.profileDir !== profileDir || sample.frontmost !== true || sample.fitsDisplay !== true ||
        sample.displayId !== first.displayId || sample.refreshHz !== first.refreshHz ||
        sample.pid !== first.pid || sample.windowId !== first.windowId))
    return {reason: 'Independent samples did not confirm the same owned foreground window and display'};
  for (const {start, end} of windows) {
    const times = observed.map(sample => sample.atEpochMs).filter(time => time >= start && time <= end);
    const boundaries = [start, ...times, end];
    if (times.length < 3 || boundaries.slice(1).some((time, index) => time - boundaries[index] > 2500))
      return {reason: 'Independent display samples left a gap in a measured arm'};
  }
  return {refreshHz: first.refreshHz, displayId: first.displayId, windowId: first.windowId, pid: first.pid};
}

function timelineProgress(transport, timeline) {
  const {before, after} = transport ?? {};
  const ownerBeats = after?.beat - before?.beat;
  const renderedBeats = timeline?.after?.beat - timeline?.before?.beat;
  const timing = [before?.readMs, after?.readMs];
  if (!timing.every(read => Number.isFinite(read?.start) && Number.isFinite(read.end) && read.end >= read.start) ||
      !Number.isFinite(timeline?.before?.readMs) || !Number.isFinite(timeline?.after?.readMs))
    return {ownerBeats, renderedBeats, matches: false};
  const [ownerReadBefore, ownerReadAfter] = timing.map(({start, end}) => (start + end) / 2);
  const readSkewMs = timeline.after.readMs - timeline.before.readMs - (ownerReadAfter - ownerReadBefore);
  const requestUncertaintyMs = timing.reduce((sum, {start, end}) => sum + (end - start) / 2, 0);
  const beatsPerMs = before.bpm / 60000;
  const expectedBeats = ownerBeats + beatsPerMs * readSkewMs;
  // Allow one committed 250 ms projection interval at each endpoint.
  const toleranceBeats = beatsPerMs * (500 + requestUncertaintyMs);
  const matches = ownerBeats > 0 && renderedBeats >= ownerBeats * .8 && Number.isFinite(toleranceBeats) &&
    Math.abs(renderedBeats - expectedBeats) <= toleranceBeats;
  return {ownerBeats, renderedBeats, readSkewMs, requestUncertaintyMs, expectedBeats, toleranceBeats, matches};
}

export function compareTimelineBudget(arms, quality, runtime, {physical = false, headed = false, calibration} = {}) {
  const reasons = [];
  let openEventAdvanced = false, openProgress;
  const finitePoint = point => point?.length === 3 && point.every(Number.isFinite);
  if (arms.map(arm => arm.name).join() !== timelineBudgetOrder.join())
    reasons.push('Expected a hidden / open / hidden bracket');
  const reference = arms[0]?.controls?.first;
  for (const arm of arms) {
    const {name, room, controls, transport, timeline} = arm;
    const first = controls?.first;
    const reject = why => reasons.push(name + ': ' + why);
    if (arm.probeError) reject(arm.probeError);
    if (!first || controls.observations < 3) reject('missing Room control observations');
    else {
      if (first.timelineOpen !== (name === 'open')) reject('Timeline state is wrong');
      const changed = controls.changed.filter(key => key !== 'targetHz');
      if (changed.length) reject('controls changed during the sample: ' + changed.join(', '));
      if (controls.focusInterrupted) reject('document focus or visibility changed');
      if (first.focusedElement !== 'BODY') reject('DOM focus is on a control');
      if (quality === 'auto' || first.tier?.requested !== quality || first.tier?.actual !== quality)
        reject('fixed render tier was not applied');
      if (first.scene?.runtime !== runtime || !first.rig || !first.renderer?.device ||
          !first.renderer.reducedMotion ||
          !(first.raster?.scene?.length === 2 && first.raster.scene.every(v => v > 0)) ||
          !(first.raster?.backing?.length === 2 && first.raster.backing.every(v => v > 0)) ||
          first.camera?.name !== 'audience' || !finitePoint(first.camera.position) || !finitePoint(first.camera.target) ||
          first.lighting?.mode !== 'hold' || first.lighting.fog !== 0 || !Number.isFinite(first.lighting.fogTime) ||
          first.lighting.budget !== 4 || first.lighting.film?.bloom !== 0 || first.lighting.film?.grain !== 0 ||
          !first.lighting.output?.length ||
          !(first.lighting.active > 0))
        reject('fixture scene, renderer, raster, camera or active lighting is missing');
      if (reference) {
        const differences = Object.keys(reference).filter(key => !['timelineOpen', 'targetHz'].includes(key) &&
          JSON.stringify(reference[key]) !== JSON.stringify(first[key]));
        if (differences.length) reject('controls differ from the first arm: ' + differences.join(', '));
      }
    }
    if (!room || arm.interrupted) reject('Room activity was interrupted');
    for (const problem of room?.invalid || []) {
      if (!['headless browser has no foreground display', 'fewer than two completed renderer frames'].includes(problem))
        reject(problem);
    }
    if (room && JSON.stringify(room.css) !== JSON.stringify(arms[0]?.room?.css)) reject('Room CSS size changed');
    if (!transport?.before?.playing || !transport?.after?.playing ||
        !(transport.after.beat > transport.before.beat) || transport.after.bpm !== transport.before.bpm ||
        transport.before.bpm !== arms[0]?.transport?.before?.bpm ||
        transport.before.runtime !== runtime || transport.after.runtime !== runtime ||
        !(transport.before.pending > 0) || !(transport.after.pending > 0))
      reject('fixture transport or scheduled workload was interrupted');
    const previous = new Set(transport?.before?.fired.map(event => event.id));
    const newlyFired = (transport?.after?.fired ?? []).filter(event => !previous.has(event.id) &&
      Number.isFinite(event.beat) && event.beat >= transport.before.beat && event.beat <= transport.after.beat);
    if (!newlyFired.length) reject('scheduler recorded no newly fired events');
    if (name === 'open') {
      if (!Number.isFinite(timeline?.before?.beat) || !timeline.before.events.length)
        reject('rendered Timeline had no events at the start');
      const newIds = new Set(newlyFired.map(event => event.id));
      openEventAdvanced = timeline?.after?.events.some(event =>
        newIds.has(event.id) && ['fired', 'running', 'completed'].includes(event.state));
      openProgress = timelineProgress(transport, timeline);
    }
  }
  const openTimelineAdvanced = openEventAdvanced && openProgress?.matches;
  if (reasons.length) return {status: 'unqualified', reasons};
  if (!physical) {
    if (!openTimelineAdvanced)
      return {status: 'unqualified', openProgress, reasons: ['Rendered Timeline did not keep pace with owner events and transport']};
    if (arms.some(arm => !(arm.room.presented.frames > 0)))
      return {status: 'unqualified', reasons: ['Software smoke requires a Room presentation in each arm']};
    return {status: 'software-smoke', controls: 'matched', openProgress};
  }

  for (const {name, room, controls} of arms) {
    if (!headed || controls.first.renderer.software !== false || room.invalid.includes('headless browser has no foreground display'))
      reasons.push(name + ': physical attribution requires a headed hardware renderer');
    if (!(controls.first.targetHz > 0) || controls.changed.includes('targetHz') || controls.first.targetHz !== reference.targetHz)
      reasons.push(name + ': Room cadence target changed');
  }
  const display = calibrateDisplay(arms, calibration);
  if (display.reason) reasons.push(display.reason);
  if (reasons.length) return {status: 'unqualified', controls: 'matched', reasons};

  const [before, open, after] = arms;
  const enoughCallbacks = arm => arm.frames >= 200 && Number.isFinite(arm.callbackMs?.median) && Number.isFinite(arm.callbackMs?.p95);
  const withinFivePercent = (actual, expected) => expected > 0 && actual >= expected * .95 && actual <= expected * 1.05;
  const displayHz = display.refreshHz;
  const roomTargetHz = Math.min(displayHz, reference.targetHz);
  for (const arm of [before, after]) {
    if (!enoughCallbacks(arm)) reasons.push(arm.name + ': need 200 complete callback timestamps');
    if (!withinFivePercent(arm.room.presented.hz, roomTargetHz))
      reasons.push(arm.name + ': Room missed its configured cadence');
    const browserRates = arm.room.policySamples.map(sample => sample.measuredDisplayHz);
    if (!browserRates.length || browserRates.some(rate => !withinFivePercent(rate, displayHz)) ||
        !withinFivePercent(arm.room.windowRaf.hz, displayHz))
      reasons.push(arm.name + ': callback cadence missed the stable observed display rate');
  }
  if (!withinFivePercent(after.room.presented.hz, before.room.presented.hz) ||
      !withinFivePercent(after.room.windowRaf.hz, before.room.windowRaf.hz))
    reasons.push('Hidden-arm cadences disagree');
  if (reasons.length) return {status: 'unqualified', controls: 'matched', display, reasons};

  const hiddenBracketSpreadMs = {median: after.callbackMs.median - before.callbackMs.median,
    p95: after.callbackMs.p95 - before.callbackMs.p95};
  // Limit hidden-arm drift to 1.5% and 3% of one display interval, respectively.
  const hiddenBracketLimitMs = {median: 15 / displayHz, p95: 30 / displayHz};
  if (Object.entries(hiddenBracketSpreadMs).some(([key, spread]) => Math.abs(spread) > hiddenBracketLimitMs[key]))
    return {status: 'unqualified', controls: 'matched', display, hiddenBracketSpreadMs, hiddenBracketLimitMs,
      reasons: ['Hidden-arm callback timing drifted beyond the baseline limit']};
  const openCadence = {roomHz: open.room.presented.hz, windowHz: open.room.windowRaf.hz,
    roomFrames: open.room.presented.frames, completeCallbackTimestamps: open.frames};
  if (!(open.room.presented.frames >= 2) || !enoughCallbacks(open))
    return {status: 'stalled', controls: 'matched', display, openCadence, openProgress, hiddenBracketSpreadMs, hiddenBracketLimitMs,
      reasons: ['Open arm had too few Room presentations or callback timestamps for an estimate']};
  if (!openTimelineAdvanced)
    return {status: 'unqualified', controls: 'matched', display, openCadence, openProgress, hiddenBracketSpreadMs, hiddenBracketLimitMs,
      reasons: ['Rendered Timeline did not keep pace with owner events and transport']};

  // Compare the open arm with the mean of the two hidden arm statistics.
  // Apply the calculation separately to the median and p95.
  return {status: 'attributed', controls: 'matched', baseline: 'mean of bracketing hidden arm statistics',
    addedMedianMs: open.callbackMs.median - (before.callbackMs.median + after.callbackMs.median) / 2,
    addedP95Ms: open.callbackMs.p95 - (before.callbackMs.p95 + after.callbackMs.p95) / 2,
    display, openCadence, openProgress, hiddenBracketSpreadMs, hiddenBracketLimitMs};
}
