// The synthetic dense moving-head rig shared by the Room GPU profiler and the
// look harness. Engineering workload only: no host, show, device or output.
export const ROOM = {width: 12, height: 5, depth: 10};

export function denseRig(count, room = ROOM) {
  const rows = Math.max(1, Math.ceil(count / 16)), perRow = Math.ceil(count / rows);
  const fixtures = [], trusses = [];
  for (let row = 0; row < rows; row++) {
    const z = rows === 1 ? -1 : -3 + row * 6 / (rows - 1);
    trusses.push({id: 'truss-' + row, position: [0, 4.35, z], length: 11});
    for (let i = 0; i < perRow && fixtures.length < count; i++) {
      const x = -5 + (perRow === 1 ? 5 : i * 10 / (perRow - 1));
      fixtures.push({id: `head-${String(fixtures.length).padStart(3, '0')}`, position: [x, 3.55, z],
        channels: {pan: 1, tilt: 2}, 'zoom-range-deg': [8, 40]});
    }
  }
  return {room, fixtures, trusses};
}

export const palette = [[1, .25, .08], [.15, .35, 1], [.9, .1, .7], [.2, 1, .45], [1, .8, .3], [.6, .2, 1]];

export function denseOutput(rig, time, moving) {
  const values = {};
  rig.fixtures.forEach((fixture, i) => {
    const phase = moving ? time * .9 + i * .7 : i * .7;
    const sweep = Math.sin(phase) * .55, tilt = .35 + .25 * Math.cos(phase * .6 + i);
    values[fixture.id] = {direction: [Math.sin(sweep) * tilt * 1.6, -1, Math.cos(sweep) * tilt * 1.2 + .15],
      'emitted-color': palette[i % palette.length].map(v => v * (.55 + .45 * ((i * 37) % 11) / 10)),
      zoom: .15 + .2 * ((i * 13) % 7) / 6};
  });
  return values;
}
