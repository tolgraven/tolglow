// Installed before Studio starts. The Room sampler opens and closes each
// window in the document, at the same boundaries as its presentation count.
export function installCallbackMeter(target = window) {
  const raf = target.requestAnimationFrame.bind(target);
  let sample, roomActive = false;
  target.document.addEventListener('tolglow-preview-activity', event => {
    roomActive = event.detail;
    if (sample && !roomActive) sample.interrupted = true;
  }, true);
  target.startRoomPassSample = () => { sample = {rows: [], interrupted: !roomActive}; };
  target.finishRoomPassSample = () => {
    if (!sample) return;
    const {rows, interrupted} = sample;
    sample = null;
    // A sample can start or finish partway through a refresh. Only compare
    // buckets bounded by a different frame timestamp on both sides.
    return {rows: rows.slice(1, -1), interrupted};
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
