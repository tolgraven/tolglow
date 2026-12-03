"use strict";
const test = require("node:test");
const assert = require("node:assert/strict");
const http = require("node:http");
const { readFileSync } = require("node:fs");
const { runInNewContext } = require("node:vm");
const { liveSet } = require("./live_set_fixture.js");
const { createBridge, loopbackUrl } = require("../../../resources/devices/ableton-live/node_bridge.js");

function post(port, body, headers = {}) {
  const bytes = Buffer.from(typeof body === "string" ? body : JSON.stringify(body));
  return new Promise((resolve, reject) => {
    const request = http.request({ host: "127.0.0.1", port, path: "/live", method: "POST", headers: { "Content-Type": "application/json", "Content-Length": bytes.length, ...headers } }, response => {
      const chunks = []; response.on("data", x => chunks.push(x));
      response.on("end", () => resolve({ status: response.statusCode, body: JSON.parse(Buffer.concat(chunks)) }));
    }); request.on("error", reject); request.end(bytes);
  });
}
function scoped(body, session = "test-run") {
  return { ...body, payload: { ...(body.payload || {}), "sync-session-id": session, "expected-bridge-id": "tolglow-m4l" } };
}
function testBridge(options) {
  const bridge = createBridge({ ...options, sendToMax: (kind, text) => {
    const request = JSON.parse(text);
    if (request.op === "inspect" && request.payload?.["sync-session-id"] === "test-run")
      bridge.receive({ id: request.id, status: "executed", result: {} });
    else return options.sendToMax(kind, text);
  } });
  return bridge;
}
async function startTestBridge(bridge) {
  const result = await bridge.start({ port: 0 });
  await post(result.port, scoped({ id: "test-handshake", op: "inspect" }));
  return result;
}
function deferred() { let resolve; const promise = new Promise(r => { resolve = r; }); return { promise, resolve }; }

test("actual loopback HTTP waits for Max execution acknowledgement and deduplicates requests", async () => {
  const sent = [], arrived = deferred(); const bridge = testBridge({ sendToMax: (kind, text) => { sent.push(JSON.parse(text)); arrived.resolve(); } });
  const { port } = await startTestBridge(bridge);
  try {
    const first = post(port, scoped({ id: "write-1", op: "record-event", payload: {} })); await arrived.promise;
    const duplicate = post(port, scoped({ id: "write-1", op: "record-event", payload: {} }));
    bridge.receive({ id: "write-1", "protocol-version": 1, status: "executed", result: { "note-id": 7 } });
    assert.equal((await first).body.result["note-id"], 7); assert.equal((await duplicate).body.result["note-id"], 7);
    assert.equal(sent.length, 1);
    assert.equal((await post(port, { id: "write-1", op: "inspect", payload: {} })).status, 409);
  } finally { await bridge.stop(); }
});

test("timeout is indeterminate, duplicate is not retried, and late receipt can resolve it", async () => {
  const sent = []; const bridge = testBridge({ timeoutMs: 25, sendToMax: (_, text) => sent.push(JSON.parse(text)) });
  const { port } = await startTestBridge(bridge);
  try {
    const request = scoped({ id: "slow", op: "record-event", payload: {} });
    assert.equal((await post(port, request)).body.status, "indeterminate");
    assert.equal((await post(port, request)).body.status, "indeterminate"); assert.equal(sent.length, 1);
    bridge.receive({ id: "slow", "protocol-version": 1, status: "executed", result: { "recorded?": true } });
    assert.equal((await post(port, request)).body.status, "executed"); assert.equal(sent.length, 1);
  } finally { await bridge.stop(); }
});

test("a delayed parameter write cannot reach a slot in the restored layout", async () => {
  const live = liveSet({ tracks: [{ name: "Tolglow run a", parameterDevices: 1 }] });
  const track = live.song.tracks[0], [device] = live.parameterDevicesOf(0);
  const target = { "track-id": "track:" + track.id, "expected-name": "Tolglow run a" };
  const setup = { ...target, "device-id": "device:" + device.id, ordinal: 0 };
  const level = { index: 5, name: "Level", "short-name": "Level", type: "float", min: 0, max: 1 };
  const aim = { index: 5, name: "Aim X", "short-name": "Aim X", type: "float", min: -1, max: 1 };
  let delayed, deliveryCount = 0;
  const bridge = testBridge({ timeoutMs: 40, sendToMax: (_, text) => {
    const request = JSON.parse(text);
    if (request.id === "old-value") { delayed = request; deliveryCount++; }
    else bridge.receive(live.adapter.handle(request));
  } });
  const { port } = await startTestBridge(bridge);
  const send = (id, op, payload) => post(port, scoped({ id, op, payload }));
  const configure = async (id, layoutId, slots) => (await send(id, "configure-parameter-device", {
    ...setup, "parameter-layout-id": layoutId, slots
  })).body.result["parameter-layout-id"];
  const bind = async (id, layoutId, binding) => (await send(id, "inspect-set", {
    "parameter-layout-id": layoutId, "parameter-layout-binding": binding
  })).body.result;
  try {
    const initial = (await send("initial-layout", "inspect-set", {})).body.result["parameter-layout-id"];
    const original = await bind("original-layout", await configure("original-configuration", initial, [level]), "original-show");
    const oldPayload = { ...target, "parameter-layout-id": original["parameter-layout-id"], values: [{ device: 0, index: 5, value: 0.83 }] };
    const unknown = await send("old-value", "set-parameter-values", oldPayload);
    assert.deepEqual([unknown.status, unknown.body.status], [504, "indeterminate"]);

    const updated = await configure("restored-configuration", original["parameter-layout-id"], [{ ...level, index: 0 }, aim]);
    const restored = await bind("restored-layout", updated, "restored-show");
    assert.equal(device.params[6].props.name, "Aim X");
    const priorValue = device.params[6].props.value;
    await send("watch-restored", "watch-run-tracks", { "track-ids": [target["track-id"]],
      "parameter-layout-id": restored["parameter-layout-id"], "run-watch-revision": restored["run-watch-revision"] });
    bridge.receive(live.adapter.handle(delayed));
    const late = await send("old-value", "set-parameter-values", oldPayload);
    assert.deepEqual([late.body.status, late.body.error?.code, device.params[6].props.value], ["rejected", "stale-parameter-layout", priorValue]);
    assert.equal(deliveryCount, 1, "checking the receipt does not retry the operation");

    const freshPayload = { ...target, "parameter-layout-id": restored["parameter-layout-id"], values: [{ device: 0, index: 0, value: 0.61 }] };
    assert.equal((await send("restored-value", "set-parameter-values", freshPayload)).body.status, "executed");
    assert.equal(device.params[1].props.value, Math.fround(0.61));
    const staleBinding = await send("old-binding", "inspect-set", {
      "parameter-layout-id": original["parameter-layout-id"], "parameter-layout-binding": "original-show"
    });
    assert.equal(staleBinding.body.error?.code, "stale-parameter-layout");
    const stable = await bind("reinspect-restored-show", restored["parameter-layout-id"], "restored-show");
    assert.equal(stable["parameter-layout-id"], restored["parameter-layout-id"]);
    await bind("bind-equivalent-display", stable["parameter-layout-id"], "second-restored-show");
    const unchangedDisplay = await send("earlier-binding", "set-parameter-values", freshPayload);
    assert.equal(unchangedDisplay.body.error?.code, "stale-parameter-layout", "binding again needs no changed slot attributes");
  } finally { await bridge.stop(); }
});

test("a delayed parameter configuration cannot relabel a restored slot", async () => {
  const live = liveSet({ tracks: [{ name: "Tolglow run a", parameterDevices: 1 }] });
  const track = live.song.tracks[0], [device] = live.parameterDevicesOf(0);
  const target = { "track-id": "track:" + track.id, "expected-name": "Tolglow run a" };
  const setup = { ...target, "device-id": "device:" + device.id, ordinal: 0 };
  const level = { index: 5, name: "Level", "short-name": "Level", type: "float", min: 0, max: 1 };
  const aim = { index: 5, name: "Aim X", "short-name": "Aim X", type: "float", min: -1, max: 1 };
  let delayed;
  const bridge = testBridge({ timeoutMs: 40, sendToMax: (_, text) => {
    const request = JSON.parse(text);
    if (request.id === "old-configuration") delayed = request;
    else bridge.receive(live.adapter.handle(request));
  } });
  const { port } = await startTestBridge(bridge);
  const send = (id, op, payload) => post(port, scoped({ id, op, payload }));
  const inspect = async (id, payload = {}) => (await send(id, "inspect-set", payload)).body.result["parameter-layout-id"];
  try {
    const original = await inspect("original-layout");
    const oldPayload = { ...setup, "parameter-layout-id": original, slots: [level] };
    const unknown = await send("old-configuration", "configure-parameter-device", oldPayload);
    assert.deepEqual([unknown.status, unknown.body.status], [504, "indeterminate"]);

    const applied = await send("restored-configuration", "configure-parameter-device", {
      ...setup, "parameter-layout-id": original, slots: [{ ...level, index: 0 }, aim]
    });
    assert.equal(applied.body.status, "executed");
    const restored = await inspect("restored-layout", { "parameter-layout-binding": "restored-show",
      "parameter-layout-id": applied.body.result["parameter-layout-id"] });
    assert.equal(device.params[6].props.name, "Aim X");

    bridge.receive(live.adapter.handle(delayed));
    const late = await send("old-configuration", "configure-parameter-device", oldPayload);
    assert.deepEqual([late.body.status, late.body.error?.code, device.params[6].props.name], ["rejected", "stale-parameter-layout", "Aim X"]);
    const fresh = await send("restored-value", "set-parameter-values", {
      ...target, "parameter-layout-id": restored, values: [{ device: 0, index: 0, value: 0.61 }]
    });
    assert.equal(fresh.body.status, "executed");
    assert.equal(device.params[1].props.value, Math.fround(0.61));
  } finally { await bridge.stop(); }
});

test("a delayed watch cannot replace a restored clip-only watch", async () => {
  const live = liveSet({ tracks: [{ name: "Tolglow run a", clip: true, parameterDevices: 1 },
                                 { name: "Tolglow run b", clip: true, parameterDevices: 1 }] });
  const [oldTrack, newTrack] = live.song.tracks.map(t => "track:" + t.id);
  const [device] = live.parameterDevicesOf(1);
  const parked = new Map(), callbacks = [];
  const studio = http.createServer((request, response) => {
    const chunks = [];
    request.on("data", chunk => chunks.push(chunk));
    request.on("end", () => { callbacks.push(JSON.parse(Buffer.concat(chunks))); response.end("{}"); });
  });
  await new Promise(resolve => studio.listen(0, "127.0.0.1", resolve));
  const bridge = createBridge({ timeoutMs: 40, sendToMax: (_, text) => {
    const request = JSON.parse(text);
    if (["old-watch", "pending-configure"].includes(request.id)) parked.set(request.id, request);
    else bridge.receive(live.adapter.handle(request));
  } });
  const { port } = await bridge.start({ port: 0, callback: "http://127.0.0.1:" + studio.address().port + "/api/live" });
  const send = (id, op, payload, session = "old-run") => post(port, scoped({ id, op, payload }, session));
  const deliver = id => { const receipt = live.adapter.handle(parked.get(id)); bridge.receive(receipt); return receipt; };
  const inspect = async (id, session) => (await send(id, "inspect-set", {}, session)).body.result;
  const watchPayload = (track, layout) => ({ "track-ids": [track], "parameter-layout-id": layout["parameter-layout-id"],
    "run-watch-revision": layout["run-watch-revision"] });
  try {
    await send("old-run-handshake", "inspect", {});
    const initial = await inspect("old-layout", "old-run");
    const pending = await send("old-watch", "watch-run-tracks", watchPayload(oldTrack, initial));
    assert.deepEqual([pending.status, pending.body.status], [504, "indeterminate"]);

    await send("fresh-run-handshake", "inspect", {}, "fresh-run");
    const config = await send("pending-configure", "configure-parameter-device", {
      "track-id": newTrack, "device-id": "device:" + device.id, ordinal: 0, "parameter-layout-id": initial["parameter-layout-id"],
      slots: [{ index: 5, name: "Aim X", "short-name": "Aim X", type: "float", min: -1, max: 1 }]
    }, "fresh-run");
    assert.deepEqual([config.status, config.body.status], [504, "indeterminate"]);
    const readBack = await inspect("unsettled-layout", "fresh-run");
    assert.equal(readBack["parameter-layout-id"], initial["parameter-layout-id"], "the restored device has not applied the configuration");
    const watched = await send("restored-watch", "watch-run-tracks", {
      ...watchPayload(newTrack, readBack), "parameter-devices?": false
    }, "fresh-run");
    const late = deliver("old-watch");
    assert.deepEqual([late.status, late.error?.code], ["rejected", "stale-run-watch"]);
    assert.deepEqual(watched.body.result, { watching: 1, "watching-slots": 0 });
    live.play(0, 0); live.play(1, 0); live.turn(device.params[6].id, 0.61);
    await Promise.all(live.emitted.map(event => bridge.forward({ kind: event.type === "clip-started" ? "run-clip" : "parameter-device", event })));
    assert.deepEqual(callbacks.map(event => [event["sync-session-id"], event.kind, event.event["track-id"]]),
      [["fresh-run", "run-clip", newTrack]]);
    assert.equal(device.params[6].props.name, "slot 6");
    assert.equal(deliver("pending-configure").status, "executed", "the layout can still settle after the partial sync");
    assert.equal(device.params[6].props.name, "Aim X");
    live.turn(device.params[6].id, 0.72);
    assert.equal(live.emitted.length, 1, "parameter input still needs a successful bound sync");
    const settled = await inspect("settled-layout", "fresh-run");
    const bound = (await send("confirmed-layout", "inspect-set", {
      "parameter-layout-binding": "restored-show", "parameter-layout-id": settled["parameter-layout-id"]
    }, "fresh-run")).body.result;
    assert.equal((await send("confirmed-watch", "watch-run-tracks", watchPayload(newTrack, bound), "fresh-run")).body.status, "executed");
    const current = await inspect("current-watches", "fresh-run");
    const obsoleteLayout = await send("unbound-watch", "watch-run-tracks", {
      ...watchPayload(oldTrack, current), "parameter-layout-id": initial["parameter-layout-id"]
    }, "fresh-run");
    assert.equal(obsoleteLayout.body.error?.code, "stale-parameter-layout");
    live.turn(device.params[6].id, 0.8);
    await bridge.forward({ kind: "parameter-device", event: live.emitted[1] });
    assert.deepEqual([callbacks[1].event["track-id"], callbacks[1].event["parameter-layout-id"]], [newTrack, bound["parameter-layout-id"]]);
  } finally { await bridge.stop(); await new Promise(resolve => studio.close(resolve)); }
});

const fractionalBeat = 512 + 1 / 960;
const legacyContext = { module: { exports: {} } };
const sessionSource = readFileSync(require.resolve("../../../resources/devices/ableton-live/live_session.js"), "utf8");
runInNewContext("Math.fround = undefined;\n" + sessionSource, legacyContext);
const LegacySession = legacyContext.module.exports.Session;
const placementCases = [
  { label: "a missing copy", beat: 16.375, copy: () => {} },
  { label: "a shortened copy", beat: 16.375, copy: (duplicate, source, beat) => duplicate(source, beat, 0.25) },
  { label: "an extended copy", beat: 16.375, copy: (duplicate, source, beat) => duplicate(source, beat, 6.375) },
  { label: "a neighboring MIDI tick", beat: fractionalBeat,
    copy: (duplicate, source, beat) => duplicate(source, Math.fround(beat + 1 / 960)) },
  { label: "an unrelated copy with the same name and length", beat: 16.375,
    copy: (duplicate, _source, beat, other) => duplicate(other, beat) },
  { label: "two concurrent copies on the same track", beat: 16.375,
    copy: (duplicate, source, beat, other) => { duplicate(source, beat); duplicate(other, beat + 8); } },
  { label: "the requested copy with Live's float beat", beat: fractionalBeat, executed: true,
    copy: (duplicate, source, beat) => duplicate(source, Math.fround(beat)) },
  { label: "a float tie that rounds down to the even value", beat: 512 + 1 / 32768, executed: true,
    copy: (duplicate, source, beat) => duplicate(source, Math.fround(beat)) },
  { label: "a float tie that rounds up to the even value", beat: 512 + 3 / 32768, executed: true,
    copy: (duplicate, source, beat) => duplicate(source, Math.fround(beat)) }
];

for (const placement of placementCases) {
  test(`place-clip checks ${placement.label} through loopback`, async () => {
    const live = liveSet({ tracks: [{ name: "Tolglow run a", clip: true }, { name: "Another track", clip: true }] });
    Object.setPrototypeOf(live.session, LegacySession.prototype);
    const [track, otherTrack] = live.song.tracks;
    const edited = track.slots[0].clip;
    const other = otherTrack.slots[0].clip;
    for (const clip of [edited, other]) {
      clip.props.name = "A run [r.1]";
      clip.props.length = 5.375;
    }
    edited.notes.push({ note_id: 1, pitch: 60, start_time: 1.25, duration: 0.75, velocity: 113, mute: 0 });
    other.notes.push({ ...edited.notes[0], note_id: 2, pitch: 65 });
    const api = live.session.api;
    let copyCalls = 0;
    live.session.api = where => {
      const object = api(where);
      if (object.id === track.id) {
        const call = object.call;
        object.call = (method, ...args) => {
          if (method !== "duplicate_clip_to_arrangement") return call(method, ...args);
          copyCalls++;
          const duplicate = (clipId, beat, returnedLength) => {
            const result = call(method, clipId, beat);
            if (returnedLength !== undefined) {
              const placed = live.entities[track.props.arrangement_clips.at(-1)];
              placed.props.length = returnedLength;
              placed.props.end_time = beat + returnedLength;
            }
            return result;
          };
          return placement.copy(duplicate, args[0], args[1], "id " + other.id);
        };
      }
      return object;
    };
    const bridge = testBridge({ sendToMax: (_, text) => bridge.receive(live.adapter.handle(JSON.parse(text))) });
    const { port } = await startTestBridge(bridge);
    try {
      const request = scoped({ id: "place-edited-take", op: "place-clip", payload: {
        "track-id": "track:" + track.id, "expected-name": "Tolglow run a",
        "clip-id": "clip:" + edited.id, "arrangement-beat": placement.beat
      } });
      const { body: receipt } = await post(port, request);
      if (placement.executed) {
        assert.equal(receipt.status, "executed");
        assert.deepEqual(receipt.result, { "arrangement-beat": placement.beat });
        const placed = live.entities[track.props.arrangement_clips[1]];
        assert.equal(placed.props.start_time, Math.fround(placement.beat));
        assert.notEqual(placed.notes[0].note_id, edited.notes[0].note_id);
      } else {
        assert.equal(receipt.status, "indeterminate");
        assert.equal(receipt.error.code, "placement-unconfirmed");
      }
      assert.deepEqual((await post(port, request)).body, receipt);
      assert.equal(copyCalls, 1, "the bridge must not repeat a possibly applied write");
    } finally { await bridge.stop(); }
  });
}

test("loopback boundary rejects origins, wrong media types and oversized bodies", async () => {
  let sent = 0; const bridge = createBridge({ maxBody: 100, sendToMax: () => sent++ }); const { port } = await bridge.start({ port: 0 });
  try {
    assert.equal((await post(port, {}, { Origin: "http://other.example" })).status, 403);
    assert.equal((await post(port, {}, { "Content-Type": "text/plain" })).status, 415);
    assert.equal((await post(port, " ".repeat(101))).status, 413);
    assert.equal((await post(port, "{")).status, 400); assert.equal(sent, 0);
    assert.throws(() => loopbackUrl("http://example.com/api/live"), /loopback/);
    assert.throws(() => loopbackUrl("http://user:secret@127.0.0.1/"), /credentials/);
  } finally { await bridge.stop(); }
});

test("MIDI callbacks reach the real receiving HTTP server in order with unique event IDs", async () => {
  const received = [], firstArrived = deferred(), releaseFirst = deferred();
  const studio = http.createServer((request, response) => {
    const chunks = []; request.on("data", x => chunks.push(x)); request.on("end", async () => {
      received.push(JSON.parse(Buffer.concat(chunks))); if (received.length === 1) { firstArrived.resolve(); await releaseFirst.promise; }
      response.writeHead(200, { "Content-Type": "application/json" }); response.end('{"status":"accepted"}');
    });
  });
  await new Promise(resolve => studio.listen(0, "127.0.0.1", resolve));
  const bridge = createBridge({ sendToMax: (_, text) => bridge.receive({ id: JSON.parse(text).id, status: "executed", result: {} }) });
  const { port } = await bridge.start({ port: 0, callback: "http://127.0.0.1:" + studio.address().port + "/api/live", id: "test-bridge" });
  try {
    await post(port, { id: "handshake", op: "inspect", payload: { "sync-session-id": "run-1", "expected-bridge-id": "test-bridge" } });
    const first = bridge.forward({ kind: "midi", event: { type: "note-on", note: 36, velocity: 127, channel: 1 } });
    await firstArrived.promise;
    const second = bridge.forward({ kind: "midi", event: { type: "note-off", note: 36, velocity: 0, channel: 1 } });
    assert.equal(received.length, 1); releaseFirst.resolve(); await Promise.all([first, second]);
    assert.deepEqual(received.map(x => x.event.type), ["note-on", "note-off"]);
    assert.ok(received.every(x => x["bridge-id"] === "test-bridge" && x["sync-session-id"] === "run-1" && x["protocol-version"] === 1));
    assert.notEqual(received[0]["event-id"], received[1]["event-id"]);
  } finally { releaseFirst.resolve(); await bridge.stop(); await new Promise(resolve => studio.close(resolve)); }
});

test("run-clip playback events are forwarded to the studio like MIDI (#683)", async () => {
  const received = [];
  const studio = http.createServer((request, response) => {
    const chunks = []; request.on("data", x => chunks.push(x)); request.on("end", () => {
      received.push(JSON.parse(Buffer.concat(chunks)));
      response.writeHead(200, { "Content-Type": "application/json" }); response.end('{"accepted":true}');
    });
  });
  await new Promise(resolve => studio.listen(0, "127.0.0.1", resolve));
  const bridge = createBridge({ sendToMax: (_, text) => bridge.receive({ id: JSON.parse(text).id, status: "executed", result: {} }) });
  const { port } = await bridge.start({ port: 0, callback: "http://127.0.0.1:" + studio.address().port + "/api/live", id: "test-bridge" });
  try {
    await post(port, { id: "handshake", op: "inspect", payload: { "sync-session-id": "run-1", "expected-bridge-id": "test-bridge" } });
    const event = { type: "clip-started", "track-id": "track:5", "clip-id": "clip:9", "watch-session": "w1", serial: 1, "song-beat": 32 };
    await bridge.forward({ kind: "run-clip", event });
    assert.equal(received.length, 1);
    assert.equal(received[0].kind, "run-clip");
    assert.deepEqual(received[0].event, event);
    assert.equal(received[0]["sync-session-id"], "run-1");
    await assert.rejects(bridge.forward({ kind: "run-clips", event }), /Unknown Live callback kind/);
  } finally { await bridge.stop(); await new Promise(resolve => studio.close(resolve)); }
});

test("sync handshake rejects wrong bridge and retains the owner of queued callbacks", async () => {
  const received = [], firstArrived = deferred(), releaseFirst = deferred(), sent = [];
  const studio = http.createServer((request, response) => {
    const chunks = []; request.on("data", x => chunks.push(x)); request.on("end", async () => {
      received.push(JSON.parse(Buffer.concat(chunks)));
      if (received.length === 1) { firstArrived.resolve(); await releaseFirst.promise; }
      response.writeHead(200, { "Content-Type": "application/json" }); response.end('{}');
    });
  });
  await new Promise(resolve => studio.listen(0, "127.0.0.1", resolve));
  const bridge = createBridge({ sendToMax: (_, text) => {
    const request = JSON.parse(text); sent.push(request);
    bridge.receive({ id: request.id, status: "executed", result: {} });
  } });
  const { port } = await bridge.start({ port: 0, callback: "http://127.0.0.1:" + studio.address().port + "/api/live" });
  try {
    await assert.rejects(bridge.forward({ kind: "midi", event: {} }), /handshake/);
    assert.deepEqual(await bridge.forward({ kind: "status", status: {} }), { "not-forwarded": "awaiting-sync-handshake" });
    const handshake = id => post(port, { id, op: "inspect", payload: { "sync-session-id": id, "expected-bridge-id": "tolglow-m4l" } });
    assert.equal((await post(port, { id: "wrong", op: "inspect", payload: { "sync-session-id": "bad", "expected-bridge-id": "other" } })).status, 409);
    assert.equal(sent.length, 0);
    assert.equal((await handshake("old-run")).body["sync-session-id"], "old-run");
    const first = bridge.forward({ kind: "midi", event: { type: "note-on" } }); await firstArrived.promise;
    const second = bridge.forward({ kind: "midi", event: { type: "note-off" } });
    await handshake("new-run");
    assert.equal((await post(port, scoped({ id: "stale-write", op: "record-event" }, "old-run"))).status, 409);
    assert.equal((await post(port, { id: "wrong-destination", op: "configure-destination", payload: { "sync-session-id": "new-run", "expected-bridge-id": "other" } })).status, 409);
    assert.equal(sent.length, 2, "only the two inspect handshakes reached Max");
    const third = bridge.forward({ kind: "midi", event: { type: "note-on" } });
    releaseFirst.resolve(); await Promise.all([first, second, third]);
    assert.deepEqual(received.map(x => x["sync-session-id"]), ["old-run", "old-run", "new-run"]);
  } finally { releaseFirst.resolve(); await bridge.stop(); await new Promise(resolve => studio.close(resolve)); }
});

test("late older inspect acknowledgement cannot replace a newer sync owner", async () => {
  const requests = [], arrived = [deferred(), deferred()];
  const bridge = createBridge({ sendToMax: (_, text) => {
    requests.push(JSON.parse(text)); arrived[requests.length - 1].resolve();
  } });
  const { port } = await bridge.start({ port: 0 });
  try {
    const first = post(port, scoped({ id: "old", op: "inspect" }, "old-run")); await arrived[0].promise;
    const second = post(port, scoped({ id: "new", op: "inspect" }, "new-run")); await arrived[1].promise;
    bridge.receive({ id: "new", status: "executed", result: {} }); await second;
    bridge.receive({ id: "old", status: "executed", result: {} }); await first;
    assert.equal((await post(port, scoped({ id: "old-write", op: "record-event" }, "old-run"))).status, 409);
    assert.equal(requests.length, 2);
  } finally { await bridge.stop(); }
});

test("stop resolves outstanding host execution as indeterminate and closes ownership", async () => {
  const arrived = deferred(); const bridge = testBridge({ sendToMax: () => arrived.resolve() }); const { port } = await startTestBridge(bridge);
  const response = post(port, scoped({ id: "stop-me", op: "record-event", payload: {} })); await arrived.promise;
  await bridge.stop(); const stopped = await response;
  assert.equal(stopped.body.status, "indeterminate");
  assert.equal(stopped.status, 504, "a delivered request is not answered with 503, which Tolglow reads as never sent");
  await assert.rejects(bridge.forward({ kind: "midi", event: {} }), /Start the bridge/);
});

test("an asynchronous Max outlet failure has an explicitly uncertain outcome", async () => {
  const bridge = testBridge({ sendToMax: () => Promise.reject(new Error("IPC delivery interrupted")) });
  const { port } = await startTestBridge(bridge);
  try {
    const result = await post(port, scoped({ id: "ipc-failure", op: "record-event", payload: {} }));
    assert.equal(result.body.status, "indeterminate"); assert.equal(result.body.error.code, "max-delivery-unknown");
  } finally { await bridge.stop(); }
});
