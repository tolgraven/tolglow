import {findSource, readPlan, schema, sourceKey} from './plan.mjs';

const query = new URL(self.location.href).searchParams;
const mode = query.get('mode');
const report = {stages: [], hooks: {}, planMs: 0, planStatus: 'unused'};
const saved = new Map();
let entries = null;
const add = (entry, label, elapsed) => entry[label] = (entry[label] || 0) + elapsed;

export const probe = {
  phase: 'initialization',
  async load() {
    if (!query.has('plan')) return;
    const before = performance.now();
    try {
      const response = await fetch('/plan/' + query.get('plan'), {signal: AbortSignal.timeout(10000)});
      entries = await readPlan(response, ROOM_BUILD, query.get('expected'));
    } catch {
      // Missing files, malformed compression and unavailable network all miss.
    }
    report.planMs = performance.now() - before;
    report.planStatus = entries ? 'accepted' : 'miss';
  },
  hook(elapsed) {add(report.hooks, this.phase, elapsed);},
  start(parameters) {
    const elapsedStart = performance.now();
    const record = {name: parameters.shaderName || parameters.shaderType, phase: this.phase,
      spotLights: parameters.numSpotLights, precision: parameters.precision,
      hit: false, assemblyMs: 0, lookupMs: 0};
    if (mode === 'capture' || entries) {
      record.key = sourceKey(parameters);
      record.cached = findSource(entries, record.key, parameters);
      record.hit = Boolean(record.cached);
      record.lookupMs = performance.now() - elapsedStart;
    }
    report.stages.push(record);
    return record;
  },
  assembled(record, parameters, source, elapsed) {
    record.assemblyMs = elapsed;
    if (mode === 'capture' && record.key !== null) {
      const bucket = saved.get(record.key) || [];
      if (!findSource(saved, record.key, parameters)) bucket.push({
        baseVertex: parameters.vertexShader, baseFragment: parameters.fragmentShader, ...source
      });
      saved.set(record.key, bucket);
    }
    delete record.key;
    delete record.cached;
    return source;
  },
  publish(frameId, timings) {
    postMessage({type: 'room-startup-probe', frameId, timings, report,
      plan: mode === 'capture' ? {schema, build: ROOM_BUILD, entries: [...saved]} : null});
  }
};
