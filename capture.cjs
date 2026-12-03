"use strict";
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const vm = require("node:vm");

const checkout = path.resolve(process.argv[2] || ".");
const value = process.argv[3] && process.argv[3] !== "-" ? JSON.parse(fs.readFileSync(process.argv[3], "utf8")) : null;
const expectsFix = process.argv[4] === "fixed";
const { liveSet } = require(path.join(checkout, "test/js/ableton-live/live_set_fixture.js"));
const directory = path.join(checkout, "resources/devices/ableton-live");
const { createBridge } = require(path.join(directory, "node_bridge.js"));

// Deliberately made-up palette with two nearby and two far-away entries. The
// fixture implements the documented nearest-color rule, not Live's palette.
const colors = { a: 0xff3a34, b: 0xff3a74, blue: 0x10a4ee, white: 0xffffff };
const snapped = new Map([[0xff2200, colors.a], [0xff3a85, colors.b],
  [colors.blue, colors.blue], [colors.white, colors.white]]);
const wanted = value || {
  name: "Tolglow launcher palette-review", "scroll-row": 9,
  pads: [{ note: 36, name: "Ember", color: 0xff2200 }, { note: 64, name: "White", color: colors.white },
    { note: 68, name: "Blue", color: colors.blue }, { note: 99, name: "Iris", color: 0xff3a85 }]
};
const changedPads = wanted.pads.map(pad => pad.note === 36 ? { ...pad, color: 0xff3a70 } : pad);
const live = liveSet({tracks: [{name: "Bass"}, {name: "MIDI"}], host: 1, launcher: true, palette: Object.values(colors)});
const context = vm.createContext({
  include(name) {
    vm.runInContext(fs.readFileSync(path.join(directory, name), "utf8"), context, {filename: name});
  },
  LiveAPI: function (_notify, selector) {
    let target = live.api(selector || "");
    return {
      get id() { return target.id; },
      set id(value) { target = live.api({id: value}); },
      get(key) { return target.get(key); },
      set(key, value) { return target.set(key, value); },
      call(method, ...args) { return target.call(method, ...args); }
    };
  },
  outlet(port, kind, value) {
    if (port === 0 && kind === "response") bridge.receive(value);
  }
});
const bridge = createBridge({sendToMax: (_, request) => context.request(request)});
context.include("max_adapter.js");

(async () => {
  const {port} = await bridge.start({ port: 0 });
  const post = async (id, op, payload = {}) => {
    const response = await fetch(`http://127.0.0.1:${port}/live`, {
      method: "POST", headers: {"content-type": "application/json"},
      body: JSON.stringify({id, op, payload: { ...payload, "sync-session-id": "palette-review", "expected-bridge-id": "tolglow-m4l" }})
    });
    const receipt = await response.json();
    assert.equal(response.status, 200, JSON.stringify(receipt));
    assert.equal(receipt.status, "executed", JSON.stringify(receipt));
    return receipt;
  };
  const node36 = (receipt) => receipt.result.rack.pads.find(pad => pad.note === 36);
  try {
    await post("hello", "inspect");
    const launcher = await post("ensure", "ensure-launcher", {name: wanted.name, "scroll-row": wanted["scroll-row"]});
    const route = {"track-id": launcher.result["track-id"], "expected-name": wanted.name};
    const apply = (id, pads) => post(id, "write-pads", {...route, pads});
    const inspect = (id) => post(id, "inspect-launcher");
    const writes = (after) => live.writes.slice(after).map(({id, key, value: input}) => ({kind: live.entities[id].kind, key, input}));
    await apply("initial", wanted.pads);
    const initial = await inspect("initial-readback");
    assert.equal(initial.result.rack["scroll-row"], 9);
    assert.equal(live.song.tracks[0].props.name, "Bass");
    assert.deepEqual(initial.result.rack.pads,
      wanted.pads.map(({note, name, color}) => ({note, name, color: snapped.get(color), chains: 1})));
    assert.equal(node36(initial).color, colors.a);
    let before = live.writes.length;
    await apply("same", wanted.pads);
    assert.deepEqual(writes(before), [], "same authored colors in the same live session do not rewrite");
    const changed = await apply("changed", changedPads);
    const colorWrites = writes(before);
    before = live.writes.length;
    assert.deepEqual(await apply("changed", changedPads), changed);
    assert.deepEqual(writes(before), [], "a repeated HTTP request ID does not write again");
    const edited = await inspect("changed-readback");
    await apply("fresh-rerun", changedPads);
    assert.deepEqual(writes(before), [], "a subsequent request for the same snapped state does not write again");
    const repeated = await inspect("repeat-readback");
    assert.deepEqual(repeated.result.rack.pads, edited.result.rack.pads);
    assert.deepEqual(writes(before), [], "inspecting the repeated result does not write");
    const padBytes = (pads) => pads.map(({note, name, color}) => ({
      note, name, rgb: [(color >>> 16) & 255, (color >>> 8) & 255, color & 255]
    }));
    if (expectsFix) {
      assert.deepEqual(colorWrites, [{kind:"chain",key:"color",input:0xff3a70}]);
      assert.equal(node36(edited).color, colors.b);
      assert.deepEqual(edited.result.rack.pads,
        initial.result.rack.pads.map(pad => pad.note === 36 ? { ...pad, color: colors.b } : pad));
      const chain = live.rackOf(1).chains.find(item => item.props.in_note === 36);
      chain.props.color = colors.a;
      await apply("manual-drift", changedPads);
      assert.equal(node36(await inspect("drift-readback")).color, colors.b);
    } else {
      assert.deepEqual(colorWrites, []);
      assert.equal(node36(edited).color, colors.a);
    }
    console.log(JSON.stringify({bridge: "loopback HTTP and shipped Max adapter with simulated LiveAPI", syntheticPalette: colors,
      launcher: initial.result.name, scrollRow: initial.result.rack["scroll-row"], pads: initial.result.rack.pads,
      revision: process.argv[5], request: { note: 36, color: changedPads.find(pad => pad.note === 36).color },
      editedPad: node36(edited), editedPads: edited.result.rack.pads, repeatedPads: repeated.result.rack.pads,
      paletteBytes: {
        initial: padBytes(initial.result.rack.pads), edited: padBytes(edited.result.rack.pads), repeated: padBytes(repeated.result.rack.pads)
      },
      colorWrites, duplicateRequest: "same receipt, zero writes", unrelatedTrack: live.song.tracks[0].props.name}, null, 2));
  } finally { await bridge.stop(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
