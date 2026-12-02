"use strict";

const assert = require("node:assert/strict");
const readline = require("node:readline");
const {appendFileSync} = require("node:fs");
const {chromium} = require(process.env.TOL530_PLAYWRIGHT);
const {createWorker, launchOwned, WIDTH, HEIGHT} = require(process.env.TOL530_PRODUCT_WORKER);
const options = JSON.parse(process.argv[2]);
const origin = new URL(options.url).origin;
const metadataFile = process.env.TOL530_BROWSER_METADATA;
let page;
const errors = [], requests = [];

function observeFrame() {
  const box = element => {
    if (!element) return null;
    const {x, y, width, height} = element.getBoundingClientRect();
    return [x, y, width, height];
  };
  const clean = value => value?.textContent?.trim().replace(/\s+/g, " ") ?? null;
  const room = document.querySelector(".push-scene");
  const canvas = room?.querySelector("canvas");
  const engine = canvas?.tolglowPreview;
  const snapshot = engine?.snapshot;
  const strip = document.querySelector(".push-room-parameters");
  const caption = room?.querySelector(".push-scene-caption");
  window.lastRoomCanvas = canvas;
  window.replayCanvas ??= canvas;
  return {
    viewport: [innerWidth, innerHeight, devicePixelRatio],
    body: box(document.querySelector("#push-display")),
    canvas: box(canvas),
    surface: box(room),
    drawingBuffer: canvas && [canvas.width, canvas.height],
    caption: {box: box(caption), text: clean(caption)},
    status: clean(room?.querySelector(".push-scene-status")),
    room: engine && {
      retainedCanvas: canvas === window.replayCanvas,
      draws: engine.draws, ready: engine.ready, contextLost: engine.renderer.getContext().isContextLost(),
      lightCount: engine.lightEntries.length, lighting: engine.lighting.mode, device: engine.deviceRenderer,
      camera: snapshot.camera, mode: snapshot.editor?.tool ?? "simulator",
      scene: {
        runtime: snapshot["runtime-id"], epoch: snapshot.epoch, revision: snapshot.revision,
        frame: snapshot["frame-number"], time: snapshot["time-ms"], show: snapshot["show-id"],
        count: snapshot["fixture-count"], emitted: Object.values(snapshot.output?.values ?? {})
          .map(value => ({dimmer: value.dimmer, color: value["emitted-color"]}))
      }
    },
    heading: clean(document.querySelector(".push-heading")),
    strip: strip && {
      name: strip.getAttribute("aria-label"), box: box(strip), text: clean(strip),
      children: [...strip.querySelectorAll(".push-room-parameter")].map(slot => ({
        index: Number(slot.getAttribute("data-encoder")), touched: slot.classList.contains("touched"),
        text: clean(slot), label: clean(slot.querySelector(".push-room-parameter-label")),
        value: clean(slot.querySelector(".push-room-parameter-value")),
        component: clean(slot.querySelector(".push-room-parameter-component")), box: box(slot)
      }))
    }
  };
}

function write(value) {
  process.stdout.write(JSON.stringify(value) + "\n");
}

(async () => {
  const worker = await createWorker(options, async config => {
    const browser = await launchOwned(chromium, config);
    return {
      close: browser.close,
      async newContext(settings) {
        const context = await browser.newContext(settings);
        await context.route("**/*", route => {
          const url = new URL(route.request().url());
          if (url.origin === origin) return route.continue();
          errors.push("Outbound request blocked: " + url.origin + url.pathname);
          return route.abort();
        });
        context.on("page", opened => {
          page = opened;
          opened.on("pageerror", e => errors.push(e.message));
          opened.on("console", event => {if (event.type() === "error") errors.push(event.text());});
          opened.on("websocket", socket => errors.push("Unexpected socket " + socket.url()));
          opened.on("request", req => requests.push(new URL(req.url()).pathname));
          opened.on("response", res => {if (res.status() >= 400) errors.push(res.status() + " " + new URL(res.url()).pathname);});
        });
        return context;
      }
    };
  });
  const stop = () => worker.close().finally(() => process.exit(0));
  write({status: "ready", width: WIDTH, height: HEIGHT});
  const lines = readline.createInterface({input: process.stdin, crlfDelay: Infinity});
  lines.on("line", async line => {
    let request;
    try {
      assert(Buffer.byteLength(line) <= 70000);
      request = JSON.parse(line);
      assert(Number.isSafeInteger(request.id));
      const result = await worker.capture(request.view);
      const dom = await page.evaluate(observeFrame);
      const record = {id: request.id, bytes: Buffer.byteLength(JSON.stringify(request.view)),
        captureMs: result["capture-ms"], dom, errors: [...errors], requests: [...new Set(requests)]};
      appendFileSync(metadataFile, JSON.stringify(record) + "\n");
      write({id: request.id, status: "captured", ...result});
    } catch (error) {
      write({id: request?.id, status: "failed", error: error.message});
    }
  });
  lines.on("close", stop);
  process.on("SIGTERM", stop);
  process.on("SIGINT", stop);
})().catch(error => {
  write({status: "failed", error: error.message});
  process.exitCode = 1;
});
