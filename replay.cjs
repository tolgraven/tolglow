"use strict";

// Profile the real release /push-display page through worker.createWorker.
// Input: [{ "id": "first-room", "phase": "first-room", "view": { ... } }, ...].
// A { "steps": [...] } object, an array of raw views or a map keyed by state works.
// --visits and --palette-frames repeat the same immutable #530 views on one page.
// --expect-parked adds assertions for the candidate. --verify-hidden-teardown
// separately exercises simulated document visibility while parked, outside timings.
// --verify-expiry waits for the real park timer, and --verify-owner-change
// feeds a new epoch while the palette remains visible. Both are candidate-only.
// Optional step.expect keys are per-capture deltas: contextCreated,
// rendererCreated, rendererDisposed, draws, and after-capture visibleCanvases.
const assert = require("node:assert/strict");
const { createHash } = require("node:crypto");
const { readFile, writeFile, mkdir } = require("node:fs/promises");
const { createRequire } = require("node:module");
const path = require("node:path");
const { performance } = require("node:perf_hooks");
const { parseArgs } = require("node:util");

const usage = "node /tmp/push530-release-comparison.cjs " +
  "--repo REPO --url http://127.0.0.1:PORT/push-display --chromium CHROMIUM " +
  "--input VIEWS.json --out OUTPUT [--reference BASELINE/receipt.json] " +
  "[--visits N] [--palette-frames N] [--expect-parked] [--verify-hidden-teardown] " +
  "[--verify-expiry] [--park-ttl-ms MS] [--verify-owner-change] " +
  "[--require-pixel-parity] [--no-sandbox] [--swiftshader] [--worker WORKER.cjs] [--auth-token-env ENV_NAME]";
const { values: args } = parseArgs({ options: {
  repo: { type: "string" }, url: { type: "string" }, chromium: { type: "string" },
  input: { type: "string" }, out: { type: "string" }, worker: { type: "string" },
  reference: { type: "string" }, "auth-token-env": { type: "string" },
  swiftshader: { type: "boolean" }, "no-sandbox": { type: "boolean" },
  visits: { type: "string", default: "1" }, "palette-frames": { type: "string", default: "1" },
  "expect-parked": { type: "boolean" }, "verify-hidden-teardown": { type: "boolean" },
  "verify-expiry": { type: "boolean" }, "park-ttl-ms": { type: "string", default: "30000" },
  "verify-owner-change": { type: "boolean" },
  "require-pixel-parity": { type: "boolean" }
} });
const sha256 = bytes => createHash("sha256").update(bytes).digest("hex");
function object(value) {
  return value !== null && typeof value === "object" && !Array.isArray(value);
}

const rehearsalOrder = ["parameters", "variation-full", "room-untouched", "room-one-touch",
  "room-two-touch", "room-color-palette", "room-after-palette", "parameters-one-touch"];

function orderedInput(value) {
  if (Array.isArray(value)) return value;
  assert(object(value), "The capture input must be a keyed map or ordered list");
  if (Array.isArray(value.steps)) return value.steps;
  const extra = Object.keys(value).filter(id => !rehearsalOrder.includes(id)).sort();
  return [...rehearsalOrder, ...extra]
    .filter(id => Object.hasOwn(value, id))
    .map(id => ({ id, view: value[id] }));
}

function installProbe() {
  const canvasPrototype = HTMLCanvasElement.prototype;
  const originalGetContext = canvasPrototype.getContext;
  const seenContexts = new WeakSet();
  const seenEngines = new WeakSet();
  const contexts = new WeakMap();
  const engines = new WeakMap();
  const totals = { contextCreated: 0, contextLost: 0, contextRestored: 0,
    rendererCreated: 0, rendererDisposed: 0, draws: 0, drawCalls: 0 };
  const events = [];
  let phase = "startup";
  function event(name, fields) {
    totals[name]++;
    events.push({ name, phase, atMs: performance.now(), ...fields });
  }
  canvasPrototype.getContext = function(kind, ...options) {
    const context = originalGetContext.call(this, kind, ...options);
    if (context && /^(webgl2?|experimental-webgl)$/.test(kind) && !seenContexts.has(context)) {
      const id = totals.contextCreated + 1;
      seenContexts.add(context);
      contexts.set(this, id);
      event("contextCreated", { id, kind });
      this.addEventListener("webglcontextlost", () => event("contextLost", { id }));
      this.addEventListener("webglcontextrestored", () => event("contextRestored", { id }));
    }
    return context;
  };
  Object.defineProperty(canvasPrototype, "tolglowPreview", {
    configurable: true,
    set(engine) {
      // Match the app's normal own-property assignment and later deletion.
      Object.defineProperty(this, "tolglowPreview", {
        value: engine, writable: true, configurable: true, enumerable: true
      });
      if (!engine || seenEngines.has(engine)) return;
      seenEngines.add(engine);
      const id = totals.rendererCreated + 1;
      engines.set(engine, id);
      event("rendererCreated", { id });
      const draw = engine.draw;
      const dispose = engine.dispose;
      if (typeof draw === "function") {
        engine.draw = function(...drawArgs) {
          const before = this.draws;
          event("drawCalls", { id });
          try { return draw.apply(this, drawArgs); }
          finally { if (this.draws > before) event("draws", { id }); }
        };
      }
      if (typeof dispose === "function") {
        engine.dispose = function(...disposeArgs) {
          const before = this.disposed;
          try { return dispose.apply(this, disposeArgs); }
          finally { if (!before && this.disposed) event("rendererDisposed", { id }); }
        };
      }
    }
  });
  globalThis.push530Probe = {
    setPhase(name) { phase = name; },
    disposalCount() { return totals.rendererDisposed; },
    snapshot() {
      const canvases = [...document.querySelectorAll(".push-scene canvas")].map(canvas => {
        const engine = canvas.tolglowPreview;
        const visible = canvas.checkVisibility
          ? canvas.checkVisibility({ opacityProperty: true, visibilityProperty: true, contentVisibilityAuto: true })
          : canvas.getClientRects().length > 0;
        return { rendererId: engines.get(engine), contextId: contexts.get(canvas), visible,
          draws: engine?.draws, renderer: engine?.deviceRenderer, software: engine?.softwareRenderer,
          frameCpuSubmitMs: engine?.lastCPU, sceneFrame: engine?.snapshot?.["frame-number"],
          sceneEpoch: engine?.snapshot?.epoch };
      });
      const root = document.querySelector("#push-display");
      const palette = root?.querySelector(".push-color-pads");
      const paletteVisible = palette?.checkVisibility
        ? palette.checkVisibility({ opacityProperty: true, visibilityProperty: true })
        : Boolean(palette?.getClientRects().length);
      return { now: performance.now(), totals: { ...totals }, visibleCanvases: canvases.filter(canvas => canvas.visible).length,
        canvases, paletteVisible, pushDisplayPresent: Boolean(root), documentHidden: document.hidden };
    },
    events() { return events; }
  };
}

function metric(samples) {
  const sorted = [...samples].sort((a, b) => a - b);
  const percentile = p => sorted[Math.ceil(p * sorted.length) - 1];
  return { count: sorted.length, min: sorted[0], p50: percentile(.5), p95: percentile(.95), max: sorted.at(-1) };
}

async function pngComparison(page, actual, expected) {
  if (actual.equals(expected)) return { byteEqual: true, pixelEqual: true, differentPixels: 0 };
  return page.evaluate(async ([actualPng, expectedPng]) => {
    async function rgba(png) {
      const bytes = Uint8Array.from(atob(png), char => char.charCodeAt(0));
      const bitmap = await createImageBitmap(new Blob([bytes], { type: "image/png" }));
      try {
        const canvas = new OffscreenCanvas(bitmap.width, bitmap.height);
        const painter = canvas.getContext("2d", { willReadFrequently: true });
        painter.drawImage(bitmap, 0, 0);
        return { width: bitmap.width, height: bitmap.height,
          values: painter.getImageData(0, 0, bitmap.width, bitmap.height).data };
      } finally { bitmap.close(); }
    }
    const [a, b] = await Promise.all([rgba(actualPng), rgba(expectedPng)]);
    if (a.width !== b.width || a.height !== b.height)
      return { byteEqual: false, pixelEqual: false, dimensions: [[a.width, a.height], [b.width, b.height]] };
    let differentPixels = 0, maxChannelDifference = 0;
    for (let pixel = 0; pixel < a.values.length; pixel += 4) {
      let difference = 0;
      for (let channel = 0; channel < 4; channel++)
        difference = Math.max(difference, Math.abs(a.values[pixel + channel] - b.values[pixel + channel]));
      if (difference > 0) differentPixels++;
      maxChannelDifference = Math.max(maxChannelDifference, difference);
    }
    return { byteEqual: false, pixelEqual: differentPixels === 0, differentPixels, maxChannelDifference };
  }, [actual.toString("base64"), expected.toString("base64")]);
}

async function main() {
  if (["repo", "url", "chromium", "input", "out"].some(key => !args[key])) throw Error(usage);
  const repo = path.resolve(args.repo), out = path.resolve(args.out), url = new URL(args.url);
  const playwright = createRequire(path.join(repo, "package.json"))("playwright-core");
  const { createWorker, WIDTH, HEIGHT } = require(path.resolve(args.worker ||
    path.join(repo, "resources/devices/push-display/worker.cjs")));
  const input = await readFile(args.input);
  const list = orderedInput(JSON.parse(input));
  assert(Array.isArray(list) && list.length > 0, "The capture input is empty");
  const baseSteps = list.map((item, index) => {
    const { id = `frame-${index}`, phase = id, view, expect = {} } = object(item?.view) ? item : { view: item };
    assert(typeof id === "string" && typeof phase === "string" && object(view) && object(expect),
      `Invalid step ${index}`);
    return { id, phase, view, expect, scenario: id };
  });
  const byScenario = new Map(baseSteps.map(step => [step.scenario, step]));
  const visits = Number(args.visits), paletteFrames = Number(args["palette-frames"]);
  const parkTtlMs = Number(args["park-ttl-ms"]);
  const verifyExpiry = args["verify-expiry"], verifyOwnerChange = args["verify-owner-change"];
  if (verifyExpiry || verifyOwnerChange)
    assert(args["expect-parked"], "Expiry and owner replacement checks require --expect-parked");
  if (verifyExpiry)
    assert(Number.isSafeInteger(parkTtlMs) && parkTtlMs > 0, "park-ttl-ms must be a positive integer");
  assert(Number.isSafeInteger(visits) && visits > 0 && Number.isSafeInteger(paletteFrames) && paletteFrames > 0,
    "visits and palette-frames must be positive integers");
  const room = byScenario.get("room-two-touch"), palette = byScenario.get("room-color-palette");
  const restored = byScenario.get("room-after-palette"), parameters = byScenario.get("parameters-one-touch");
  if (visits > 1 || paletteFrames > 1 || args["expect-parked"] || args["verify-hidden-teardown"])
    assert(room && palette && restored && parameters, "Named Room, palette, restored and Parameters views are required");
  const steps = [];
  function queueVisit(opening, closing, visit) {
    for (let frame = 1; frame <= paletteFrames; frame++) {
      const id = visit === 1 && frame === 1 ? opening.id : `${opening.id}-v${visit}-f${frame}`;
      steps.push({ ...opening, id, phase: frame === 1 ? opening.phase : "room-color-palette-held" });
    }
    steps.push(visit === 1 ? closing : { ...closing, id: `${closing.id}-v${visit}` });
  }
  for (const step of baseSteps) {
    if (step === palette && (visits > 1 || paletteFrames > 1)) {
      assert(baseSteps[baseSteps.indexOf(step) + 1] === restored, "The palette and restored Room must be adjacent");
      queueVisit(palette, restored, 1);
      for (let visit = 2; visit <= visits; visit++) {
        steps.push({ ...room, id: `${room.id}-v${visit}` });
        queueVisit(palette, restored, visit);
      }
    } else if (step !== restored || visits === 1 && paletteFrames === 1) steps.push(step);
  }
  assert.equal(new Set(steps.map(step => step.id)).size, steps.length, "Every step ID must be unique");

  const referencePath = args.reference && path.resolve(args.reference);
  const reference = referencePath && JSON.parse(await readFile(referencePath));
  if (reference) {
    assert.equal(reference.fixtureSha256, sha256(input), "Reference uses different immutable fixture bytes");
    assert.deepEqual(reference.frames.map(frame => frame.id), steps.map(step => step.id),
      "Reference used a different ordered capture sequence");
  }
  const navigations = [], pageErrors = [], consoleErrors = [], engineRequests = [], checks = [];
  const lifecycle = { browserLaunches: 0, contexts: 0, pages: 0 };
  let browser, page, worker;
  const frames = [];
  await mkdir(out, { recursive: true });
  const launchAt = performance.now();
  try {
    worker = await createWorker({
      url: url.href, executablePath: args.chromium, noSandbox: args["no-sandbox"],
      authTokenEnv: args["auth-token-env"], startupTimeoutMs: 45000,
      captureTimeoutMs: 10000, sceneStartupTimeoutMs: 60000, sceneCaptureTimeoutMs: 15000
    }, async options => {
      const rendererFlags = args.swiftshader ? ["--use-gl=angle", "--use-angle=swiftshader",
        "--enable-unsafe-swiftshader"] : [];
      browser = await playwright.chromium.launch({ ...options, args: [...options.args, ...rendererFlags] });
      lifecycle.browserLaunches++;
      return {
        close: () => browser.close(),
        async newContext(settings) {
          const context = await browser.newContext(settings);
          lifecycle.contexts++;
          return {
            async newPage() {
              page = await context.newPage();
              lifecycle.pages++;
              await page.addInitScript(installProbe);
              page.on("framenavigated", frame => {
                if (frame === page.mainFrame()) navigations.push(frame.url());
              });
              page.on("pageerror", error => pageErrors.push(error.message));
              page.on("console", item => { if (item.type() === "error") consoleErrors.push(item.text()); });
              page.on("request", request => {
                const pathname = new URL(request.url()).pathname;
                if (pathname === "/studio/preview.js" || pathname === "/studio/preview-worker.js")
                  engineRequests.push(pathname);
              });
              return page;
            }
          };
        }
      };
    });
    const startupMs = performance.now() - launchAt;
    const browserVersion = browser.version();
    const cdp = await browser.newBrowserCDPSession();
    const cpu = async () => (await cdp.send("SystemInfo.getProcessInfo")).processInfo;
    const beforeCpu = await cpu();
    function check(id, key, expected, observed) {
      checks.push({ id, key, expected, observed, passed: expected === observed });
    }
    const visibleRoom = projection => projection.canvases.find(canvas => canvas.visible);
    let priorRoom;
    for (const [index, step] of steps.entries()) {
      const before = await page.evaluate(id => {
        globalThis.push530Probe.setPhase(id);
        return globalThis.push530Probe.snapshot();
      }, step.id);
      const started = performance.now();
      const result = await worker.capture(step.view);
      const workerCallMs = performance.now() - started;
      const png = Buffer.from(result.png, "base64");
      assert.deepEqual([png.readUInt32BE(16), png.readUInt32BE(20)], [WIDTH, HEIGHT], "Unexpected frame size");
      const after = await page.evaluate(() => globalThis.push530Probe.snapshot());
      const delta = Object.fromEntries(Object.entries(after.totals)
        .map(([name, total]) => [name, total - before.totals[name]]));
      const { visibleCanvases } = after;
      const observed = { ...delta, visibleCanvases };
      for (const [key, expected] of Object.entries(step.expect)) {
        assert(Object.hasOwn(observed, key), `Unknown expectation ${key}`);
        check(step.id, key, expected, observed[key]);
      }
      if (step.scenario === "room-color-palette") {
        check(step.id, "palette-visible", true, after.paletteVisible);
        check(step.id, "push-display-present", true, after.pushDisplayPresent);
        check(step.id, "room-draws", 0, delta.draws);
        check(step.id, "visible-room-canvases", 0, visibleCanvases);
        if (args["expect-parked"]) {
          check(step.id, "frames-requested-while-parked", 0, delta.drawCalls);
          check(step.id, "renderers-disposed-while-parked", 0, delta.rendererDisposed);
          check(step.id, "contexts-created-while-parked", 0, delta.contextCreated);
        }
      }
      if (args["expect-parked"] && step.scenario === "room-after-palette") {
        const resumed = visibleRoom(after);
        check(step.id, "rendered-resumed-room", true, delta.draws > 0 && Boolean(resumed));
        check(step.id, "observed-renderer-identity", true,
          Number.isSafeInteger(priorRoom?.rendererId) && Number.isSafeInteger(resumed?.rendererId));
        check(step.id, "observed-context-identity", true,
          Number.isSafeInteger(priorRoom?.contextId) && Number.isSafeInteger(resumed?.contextId));
        check(step.id, "same-renderer", priorRoom?.rendererId, resumed?.rendererId);
        check(step.id, "same-context", priorRoom?.contextId, resumed?.contextId);
        check(step.id, "new-contexts-on-resume", 0, delta.contextCreated);
        if (typeof step.view.scene?.["frame-number"] === "number")
          check(step.id, "current-scene-frame", step.view.scene["frame-number"], resumed?.sceneFrame);
      }
      if (args["expect-parked"] && step.scenario === "parameters-one-touch") {
        check(step.id, "real-room-exit-disposes", 1, delta.rendererDisposed);
        check(step.id, "visible-room-canvases", 0, visibleCanvases);
      }
      if (visibleRoom(after)) priorRoom = visibleRoom(after);
      const file = `${String(index).padStart(3, "0")}.png`;
      await writeFile(path.join(out, file), png);
      frames.push({ id: step.id, phase: step.phase, scenario: step.scenario, viewSha256: sha256(JSON.stringify(step.view)),
        displayMode: step.view["display-mode"], panelHasScene: Boolean(step.view.scene),
        overlay: step.view["pad-overlay"]?.layout ?? null, file, bytes: png.length,
        pngSha256: sha256(png), workerCallMs, captureMs: result["capture-ms"], delta, after });
    }
    const afterCpu = await cpu();
    const priorCpu = new Map(beforeCpu.map(process => [process.id, process.cpuTime]));
    const browserCpuMs = afterCpu.reduce((sum, process) =>
      sum + Math.max(0, process.cpuTime - (priorCpu.get(process.id) || 0)) * 1000, 0);
    const setPhase = id => page.evaluate(id => globalThis.push530Probe.setPhase(id), id);
    const snapshot = () => page.evaluate(() => globalThis.push530Probe.snapshot());
    async function captureUnmeasured(id, view) {
      await setPhase(id);
      await worker.capture(view);
      return snapshot();
    }
    async function beginParkedCheck(prefix) {
      const open = await captureUnmeasured(`${prefix}-room`, room.view);
      const parked = await captureUnmeasured(`${prefix}-palette`, palette.view);
      check(prefix, "room-rendered-before-park", true, Boolean(visibleRoom(open)));
      check(prefix, "palette-remains-visible", true, parked.paletteVisible);
      check(prefix, "park-does-not-dispose", 0, parked.totals.rendererDisposed - open.totals.rendererDisposed);
      check(prefix, "park-does-not-draw", 0, parked.totals.draws - open.totals.draws);
      return { open, parked };
    }
    let hiddenTeardown = null;
    if (args["verify-hidden-teardown"]) {
      const setHidden = hidden => page.evaluate(value => {
        if (value) Object.defineProperty(document, "hidden", { configurable: true, value });
        else delete document.hidden;
        document.dispatchEvent(new Event("visibilitychange"));
      }, hidden);
      await setPhase("unmeasured-visibility-room");
      await worker.capture(room.view);
      const open = await snapshot();
      await setPhase("unmeasured-visibility-palette");
      await worker.capture(palette.view);
      const parked = await snapshot();
      await setPhase("unmeasured-visibility-hidden");
      await setHidden(true);
      const hidden = await snapshot();
      await setPhase("unmeasured-visibility-visible");
      await setHidden(false);
      await worker.capture(palette.view);
      const visible = await snapshot();
      await setPhase("unmeasured-visibility-resume");
      await worker.capture(restored.view);
      const resumed = await snapshot();
      await setPhase("unmeasured-visibility-parameters");
      await worker.capture(parameters.view);
      const exited = await snapshot();
      hiddenTeardown = { open, parked, hidden, visible, resumed, exited };
      const expectedDisposals = args["expect-parked"] ? 1 : 0;
      check("visibility", "parked-renderer-disposals-when-hidden", expectedDisposals,
        hidden.totals.rendererDisposed - parked.totals.rendererDisposed);
      check("visibility", "visible-room-canvases-when-hidden", 0, hidden.visibleCanvases);
      check("visibility", "showing-parked-page-does-not-draw-room", 0, visible.totals.draws - hidden.totals.draws);
      check("visibility", "showing-parked-page-does-not-acquire-room", 0,
        visible.totals.contextCreated - hidden.totals.contextCreated);
      check("visibility", "room-resumes-on-fresh-context", 1,
        resumed.totals.contextCreated - visible.totals.contextCreated);
      check("visibility", "fresh-context-draws", true, resumed.totals.draws > visible.totals.draws);
      check("visibility", "real-room-exit-disposes", 1, exited.totals.rendererDisposed - resumed.totals.rendererDisposed);
    }
    let parkExpiry = null;
    if (verifyExpiry) {
      const prefix = "unmeasured-expiry";
      const { open, parked } = await beginParkedCheck(prefix);
      // Exercise a second palette capture before expiry. The real application timer
      // must retire the parked renderer without requests or artificial clock changes.
      await page.waitForTimeout(Math.max(0, open.now + parkTtlMs / 2 - parked.now));
      const halfway = await captureUnmeasured(`${prefix}-still-parked`, palette.view);
      check(prefix, "retained-at-half-ttl", 0, halfway.totals.rendererDisposed - parked.totals.rendererDisposed);
      check(prefix, "no-draw-at-half-ttl", 0, halfway.totals.draws - parked.totals.draws);
      await setPhase(`${prefix}-wait-for-real-timer`);
      const upperBoundMs = parkTtlMs + Math.max(2500, parkTtlMs * .10);
      let waitError = null;
      try {
        await page.waitForFunction(count => globalThis.push530Probe.disposalCount() > count,
          parked.totals.rendererDisposed, {
            polling: 50, timeout: Math.max(250, Math.ceil(parked.now + upperBoundMs - halfway.now))
          });
      } catch (error) {
        if (error.name !== "TimeoutError") throw error;
        waitError = error.message;
      }
      const expired = await snapshot();
      const expiryEvent = await page.evaluate(after => globalThis.push530Probe.events()
        .find(event => event.name === "rendererDisposed" && event.atMs > after), parked.now);
      const elapsedSinceParkReceipt = expiryEvent ? expiryEvent.atMs - parked.now : null;
      const elapsedSincePrePark = expiryEvent ? expiryEvent.atMs - open.now : null;
      check(prefix, "expired-with-real-timer", true, waitError === null);
      check(prefix, "one-disposal-on-expiry", 1, expired.totals.rendererDisposed - parked.totals.rendererDisposed);
      check(prefix, "expiry-not-premature", true, elapsedSincePrePark !== null &&
        elapsedSincePrePark >= parkTtlMs - 200);
      check(prefix, "expiry-within-observation-window", true,
        elapsedSinceParkReceipt !== null && elapsedSinceParkReceipt <= upperBoundMs);
      check(prefix, "no-room-draw-while-expired", 0, expired.totals.draws - parked.totals.draws);
      check(prefix, "expiry-does-not-acquire-context", 0, expired.totals.contextCreated - parked.totals.contextCreated);
      const paletteAfterExpiry = await captureUnmeasured(`${prefix}-palette-after-expiry`, palette.view);
      check(prefix, "palette-still-visible", true, paletteAfterExpiry.paletteVisible);
      check(prefix, "expired-palette-stays-without-renderer", 0,
        paletteAfterExpiry.totals.rendererCreated - parked.totals.rendererCreated);
      const resumed = await captureUnmeasured(`${prefix}-resume`, restored.view);
      check(prefix, "resume-creates-fresh-context", 1,
        resumed.totals.contextCreated - paletteAfterExpiry.totals.contextCreated);
      check(prefix, "fresh-context-draws", true, resumed.totals.draws > paletteAfterExpiry.totals.draws);
      const exited = await captureUnmeasured(`${prefix}-parameters`, parameters.view);
      parkExpiry = { parkTtlMs, open, parked, halfway, expiryEvent, elapsedSinceParkReceipt,
        elapsedSincePrePark, waitError, expired, paletteAfterExpiry, resumed, exited };
    }

    let ownerChange = null;
    if (verifyOwnerChange) {
      const prefix = "unmeasured-owner-change";
      const originalOwner = room.view["scene-owner"];
      assert(Array.isArray(originalOwner) && originalOwner.length === 3 && Number.isSafeInteger(originalOwner[2] + 1)
        && Number.isSafeInteger(originalOwner[2]), "Expected a real scene-owner [runtimeId, showId, epoch]");
      assert.deepEqual(palette.view["scene-owner"], originalOwner, "Room and palette must start with the same owner");
      assert.deepEqual(restored.view["scene-owner"], originalOwner, "Room resume fixture must start with the same owner");
      assert.equal(palette.view["room-palette?"], true, "Use the actual simulator-origin palette projection");
      const nextOwner = [originalOwner[0], originalOwner[1], originalOwner[2] + 1];
      const nextPalette = { ...palette.view, epoch: nextOwner[2], "scene-owner": nextOwner };
      const nextRoom = { ...restored.view, epoch: nextOwner[2], "scene-owner": nextOwner,
        scene: { ...restored.view.scene, epoch: nextOwner[2] } };
      const { open, parked } = await beginParkedCheck(prefix);
      const replaced = await captureUnmeasured(`${prefix}-new-epoch-palette`, nextPalette);
      check(prefix, "old-epoch-disposed-while-parked", 1,
        replaced.totals.rendererDisposed - parked.totals.rendererDisposed);
      check(prefix, "new-epoch-does-not-acquire-until-visible", 0,
        replaced.totals.contextCreated - parked.totals.contextCreated);
      check(prefix, "new-epoch-does-not-draw-until-visible", 0, replaced.totals.draws - parked.totals.draws);
      check(prefix, "new-epoch-palette-visible", true, replaced.paletteVisible);
      const resumed = await captureUnmeasured(`${prefix}-new-epoch-room`, nextRoom);
      check(prefix, "new-epoch-context-created", 1, resumed.totals.contextCreated - replaced.totals.contextCreated);
      check(prefix, "new-visible-room-drew", true, resumed.totals.draws > replaced.totals.draws);
      check(prefix, "new-epoch-current-scene", nextOwner[2], visibleRoom(resumed)?.sceneEpoch);
      const exited = await captureUnmeasured(`${prefix}-parameters`, parameters.view);
      ownerChange = { originalOwner, nextOwner, open, parked, replaced, resumed, exited };
    }

    const events = await page.evaluate(() => globalThis.push530Probe.events());
    if (reference) {
      const byId = new Map(reference.frames.map(frame => [frame.id, frame]));
      for (const frame of frames) {
        const expected = byId.get(frame.id);
        assert.equal(expected?.viewSha256, frame.viewSha256, `Different projected input at ${frame.id}`);
        const [baselinePng, actualPng] = await Promise.all([
          readFile(path.join(path.dirname(referencePath), path.basename(expected.file))),
          readFile(path.join(out, frame.file))
        ]);
        assert.equal(sha256(baselinePng), expected.pngSha256, `Changed reference PNG at ${frame.id}`);
        frame.parity = await pngComparison(page, actualPng, baselinePng);
        if (args["require-pixel-parity"]) check(frame.id, "reference-pixel-parity", true, frame.parity.pixelEqual);
      }
    }
    const phases = Object.fromEntries([...new Set(frames.map(frame => frame.phase))].map(phase => {
      const group = frames.filter(frame => frame.phase === phase);
      return [phase, { captureMs: metric(group.map(frame => frame.captureMs)),
        workerCallMs: metric(group.map(frame => frame.workerCallMs)) }];
    }));
    checks.push({ id: "lifecycle", expected: { browserLaunches: 1, contexts: 1, pages: 1, navigations: [url.href] },
      observed: { ...lifecycle, navigations },
      passed: Object.values(lifecycle).every(n => n === 1) && navigations.length === 1 && navigations[0] === url.href });
    checks.push({ id: "page-errors", expected: [], observed: pageErrors, passed: pageErrors.length === 0 });
    const receipt = { source: "release /push-display through the production Node capture worker with injected Playwright launch",
      url: url.href, fixtureSha256: sha256(input), startupMs, browserVersion, chromium: args.chromium,
      swiftshaderRequested: Boolean(args.swiftshader), node: process.version, platform: process.platform,
      width: WIDTH, height: HEIGHT, hardwareOutput: false, ...lifecycle, navigations, engineRequests,
      pageErrors, consoleErrors, browserCpuMs,
      timingScope: { startupMs: "launch through worker readiness and fonts",
        captureMs: "production worker update, RAF commit, scene wait, PNG screenshot and encode",
        workerCallMs: "Node caller wall time around one complete production-worker capture",
        browserCpuMs: "Chromium process CPU deltas across the measured captures and their observation/file overhead" },
      phases, checks, hiddenTeardown, parkExpiry, ownerChange, events, frames, reference: referencePath || null,
      parity: reference ? { byteIdentical: frames.filter(frame => frame.parity.byteEqual).length,
        pixelIdentical: frames.filter(frame => frame.parity.pixelEqual).length, total: frames.length } : null };
    const receiptFile = path.join(out, "receipt.json");
    await writeFile(receiptFile, JSON.stringify(receipt, null, 2) + "\n");
    process.stdout.write(JSON.stringify({ receipt: receiptFile, startupMs, phases, parity: receipt.parity,
      checksPassed: checks.every(check => check.passed) }, null, 2) + "\n");
    if (!checks.every(check => check.passed)) process.exitCode = 1;
  } finally {
    await worker?.close();
  }
}
module.exports = { orderedInput };
if (require.main === module)
  main().catch(error => { process.stderr.write(error.stack + "\n"); process.exitCode = 1; });
