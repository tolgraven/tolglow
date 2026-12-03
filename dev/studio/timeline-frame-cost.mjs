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
        software: telemetry.softwareRenderer ?? null, targetHz: telemetry.targetRefreshHz ?? null,
        reducedMotion: matchMedia('(prefers-reduced-motion: reduce)').matches},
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

export function compareTimelineBudget(arms, quality, runtime) {
  const reasons = [];
  const finitePoint = point => point?.length === 3 && point.every(Number.isFinite);
  if (arms.map(arm => arm.name).join() !== timelineBudgetOrder.join())
    reasons.push('Expected a hidden / open / hidden bracket');
  const reference = arms[0]?.controls?.first;
  for (const arm of arms) {
    const {name, room, controls, callbackMs, transport, timeline} = arm;
    const first = controls?.first;
    const reject = why => reasons.push(name + ': ' + why);
    if (arm.probeError) reject(arm.probeError);
    if (!first || controls.observations < 3) reject('missing Room control observations');
    else {
      if (first.timelineOpen !== (name === 'open')) reject('Timeline state is wrong');
      if (controls.changed.length) reject('controls changed during the sample: ' + controls.changed.join(', '));
      if (controls.focusInterrupted) reject('document focus or visibility changed');
      if (first.focusedElement !== 'BODY') reject('DOM focus is on a control');
      if (quality === 'auto' || first.tier?.requested !== quality || first.tier?.actual !== quality)
        reject('fixed render tier was not applied');
      if (first.scene?.runtime !== runtime || !first.rig || !first.renderer?.device ||
          !(first.renderer.targetHz > 0) || !first.renderer.reducedMotion ||
          !(first.raster?.scene?.length === 2 && first.raster.scene.every(v => v > 0)) ||
          !(first.raster?.backing?.length === 2 && first.raster.backing.every(v => v > 0)) ||
          first.camera?.name !== 'audience' || !finitePoint(first.camera.position) || !finitePoint(first.camera.target) ||
          first.lighting?.mode !== 'hold' || first.lighting.fog !== 0 || !Number.isFinite(first.lighting.fogTime) ||
          first.lighting.budget !== 4 || first.lighting.film?.bloom !== 0 || first.lighting.film?.grain !== 0 ||
          !first.lighting.output?.length ||
          !(first.lighting.active > 0))
        reject('fixture scene, renderer, raster, camera or active lighting is missing');
      if (reference) {
        const differences = Object.keys(reference).filter(key => key !== 'timelineOpen' &&
          JSON.stringify(reference[key]) !== JSON.stringify(first[key]));
        if (differences.length) reject('controls differ from the first arm: ' + differences.join(', '));
      }
    }
    if (!(room?.presented?.frames >= 2) || arm.interrupted)
      reject('Room did not render continuously');
    for (const problem of room?.invalid || []) {
      if (problem !== 'headless browser has no foreground display') reject(problem);
    }
    if (room && JSON.stringify(room.css) !== JSON.stringify(arms[0]?.room?.css)) reject('Room CSS size changed');
    if (!transport?.before?.playing || !transport?.after?.playing ||
        !(transport.after.beat > transport.before.beat) || transport.after.bpm !== transport.before.bpm ||
        transport.before.bpm !== arms[0]?.transport?.before?.bpm ||
        transport.before.runtime !== runtime || transport.after.runtime !== runtime ||
        !(transport.before.pending > 0) || !(transport.after.pending > 0))
      reject('fixture transport or scheduled workload was interrupted');
    if (name === 'open' && (!(timeline?.after?.beat > timeline?.before?.beat) ||
        !(timeline.before.events > 0) || !(timeline.after.events > 0)))
      reject('rendered Timeline did not advance with events');
    if (!Number.isFinite(callbackMs?.median) || !Number.isFinite(callbackMs?.p95))
      reject('missing complete callback timing');
  }
  if (reasons.length) return {status: 'unqualified', reasons};

  const [before, open, after] = arms.map(arm => arm.callbackMs);
  // Compare the open arm with the mean of the two hidden arm statistics.
  // Apply the calculation separately to the median and p95.
  return {status: 'matched', baseline: 'mean of bracketing hidden arm statistics',
    addedMedianMs: open.median - (before.median + after.median) / 2,
    addedP95Ms: open.p95 - (before.p95 + after.p95) / 2,
    hiddenBracketSpreadMs: {median: after.median - before.median, p95: after.p95 - before.p95}};
}
