"use strict";
const assert = require("node:assert/strict");
const { liveSet } = require("./test/js/ableton-live/live_set_fixture.js");
const { createBridge } = require("./resources/devices/ableton-live/node_bridge.js");

const session = "independent-placement-review";
const scoped = (body) => ({...body, payload: {...body.payload,
  "sync-session-id": session, "expected-bridge-id": "tolglow-m4l"}});

async function run({title, at, left, right, length = 5.375, effect, occupied}) {
  const live = liveSet({tracks: [{name: "Tolglow run a", clip: true}, {name: "Other take", clip: true}]});
  const [track, other] = live.song.tracks;
  const source = track.slots[0].clip;
  source.props.name = "Selected take [r.1]";
  source.props.length = length;
  const otherSource = other.slots[0].clip;
  otherSource.props.name = "Independent MIDI take [r.2]";
  otherSource.props.length = length;
  const positionOf = (id) => live.entities[id].props.start_time;
  const inventory = () => track.props.arrangement_clips.filter((x) => typeof x === "number");
  const copy = (clipId, at) => live.api({id: track.id}).call("duplicate_clip_to_arrangement", "id " + clipId, at);
  copy(otherSource.id, left[0]);
  const leftId = inventory().at(-1);
  live.entities[leftId].props.end_time = left[1];
  copy(otherSource.id, right[0]);
  const rightId = inventory().at(-1);
  live.entities[rightId].props.end_time = right[1];
  if (occupied) copy(otherSource.id, at);
  const before = inventory();
  let calls = 0;
  const direct = live.session.api;
  live.session.api = (selector) => {
    const object = direct(selector);
    if (object.id === track.id) {
      const invoke = object.call;
      object.call = (name, ...args) => {
        if (name !== "duplicate_clip_to_arrangement") return invoke(name, ...args);
        calls++;
        return effect({invoke, copy, source, otherSource, args, live, inventory, leftId, rightId});
      };
    }
    return object;
  };
  const bridge = createBridge({sendToMax: (_, wire) => bridge.receive(live.adapter.handle(JSON.parse(wire)))});
  const {port} = await bridge.start({port: 0});
  const post = async (command) => {
    const response = await fetch(`http://127.0.0.1:${port}/live`, {
      method: "POST", headers: {"content-type": "application/json"}, body: JSON.stringify(scoped(command))});
    const data = await response.json();
    return {http: response.status, receipt: data};
  };
  try {
    const handshake = await post({id: "hello", op: "inspect", payload: {}});
    assert.equal(handshake.receipt.status, "executed", JSON.stringify(handshake));
    const command = {id: "same-id", op: "place-clip", payload: {
      "track-id": "track:" + track.id, "expected-name": track.props.name,
      "clip-id": "clip:" + source.id, "arrangement-beat": at}};
    const initial = await post(command);
    const repeat = await post(command);
    assert.deepEqual(repeat, initial);
    const added = inventory().filter(id => !before.includes(id));
    return {title, at, before: before.map(positionOf), after: inventory().map(positionOf), calls,
      added: added.map(id => ({id, ...live.entities[id].props})),
      sameIdReceipt: true, http: initial.http, status: initial.receipt.status, code: initial.receipt.error?.code};
  } finally { await bridge.stop(); }
}

(async () => {
  const f32 = Math.fround;
  const at = 512 + 1 / 960;
  const preciseStart = f32(at);
  const length = 5.375;
  const preciseEnd = f32(preciseStart + length);
  const tick = 1 / 960;
  const writeF32 = duration => ({invoke,args,live,inventory}) => {
    invoke("duplicate_clip_to_arrangement", args[0], f32(args[1]));
    const placed = live.entities[inventory().at(-1)];
    placed.props.end_time = f32(placed.props.start_time + duration);
  };
  const exactTriplet = 2/3;
  const tripletRead = f32(exactTriplet);
  const tripletEnd = f32(1 + exactTriplet);
  const cases = [
    await run({title:"two neighbors abutting at f32", at, left:[508,preciseStart], right:[preciseEnd,530], length,
      effect:writeF32(length)}),
    await run({title:"a pre-existing left clip overlaps exactly one tick", at, left:[508,f32(preciseStart + tick)],
      right:[preciseEnd,530], length, effect:writeF32(length)}),
    await run({title:"a pre-existing right clip overlaps exactly one tick", at, left:[508,preciseStart],
      right:[f32(preciseEnd - tick),530], length, effect:writeF32(length)}),
    await run({title:"a copy ends exactly one tick early", at, left:[508,preciseStart], right:[preciseEnd,530], length,
      effect:writeF32(length - tick)}),
    await run({title:"a copy ends exactly one tick late", at, left:[508,preciseStart], right:[520,530], length,
      effect:writeF32(length + tick)}),
    await run({title:"a full triplet duration with independently rounded length and end", at:1, left:[0,1],
      right:[2,3], length:tripletRead, effect:writeF32(exactTriplet)}),
    await run({title:"a full triplet duration exactly abuts the following clip", at:1, left:[0,1],
      right:[tripletEnd,3], length:tripletRead, effect:writeF32(exactTriplet)})
  ];
  console.log(JSON.stringify({timing:{exactTriplet,tripletRead,tripletEnd,endpointComputedFromTwoF32Reads:f32(1 + tripletRead)},cases},null,2));
})().catch(err => {console.error(err); process.exitCode = 1;});
