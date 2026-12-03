const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs/promises");
const http = require("node:http");
const path = require("node:path");
const { chromium } = require("playwright-core");

const root = path.resolve(process.argv[2] || "/tmp/tol471-visual");
const destination = path.resolve(process.argv[3] || "/tmp/tol471-visual/evidence");
const shared = path.resolve(process.argv[4] || "/tmp/tol471-encoder-readouts/resources/studio");
const offset = {
  id: "offset",
  name: "Motion offset",
  value: [1, 1, 1, 1],
  "effective-value": [0.123456, -0.5, 0, 0.75],
  schema: {
    type: "vector",
    size: 4,
    bounds: [-1, 1],
    "component-labels": ["Pan", "Tilt", "Roll", "Spread"],
    "component-schemas": [{ "dmx-bits": 16 }, {}, {}, {}],
  },
};

function testAudio() {
  const count = 192;
  const duration = 1.6;
  const bins = Array.from({ length: count }, (_, window) => {
    const samples = Array.from({ length: 60 }, (_, sample) => {
      const t = (window + sample / 60) * duration / count;
      const beat = t % 0.4;
      const kick = 0.8 * Math.exp(-beat * 18) * Math.sin(2 * Math.PI * 56 * t);
      const note = 0.32 * Math.exp(-((beat + 0.24) % 0.4) * 7) * Math.sin(2 * Math.PI * 191 * t);
      return Math.max(-1, Math.min(1, kick + note));
    });
    return { min: Math.min(...samples), max: Math.max(...samples),
      rms: Math.sqrt(samples.reduce((sum, value) => sum + value * value, 0) / samples.length) };
  });
  return { "source-id": "synth-fixture", "sample-end": 11520, "sample-rate": 7200,
    "duration-ms": 1600, bins, "beat-markers": [0, 400, 800, 1200].map((ms) => ({
      "offset-ms": ms, "bar?": ms === 0,
    })) };
}

const fixture = {
  "display-mode": "audio",
  bpm: 150,
  master: 0.8,
  page: "Rehearsal",
  cue: { name: "Moving wash", "active?": true },
  "instance-id": "wash",
  "parameter-bank": { index: 0, offset: 0, total: 8, count: 1 },
  "audio-waveform": testAudio(),
  parameters: [
    { id: "level", name: "Level", value: 0.8, schema: { type: "number", bounds: [0, 1] } },
    { id: "mode", name: "Motion", value: "smooth",
      schema: { type: "choice", choices: [{ value: "smooth", label: "Smooth" }] } },
    ...[0, 1, 2, 3].map((component) => ({ ...offset, component, "component-label": offset.schema["component-labels"][component] })),
    { id: "period", name: "Period", value: 7 / 6, "ratio-label": "7/6",
      schema: { type: "number", "semantic/type": "beat-ratio", unit: "beats" } },
    { id: "gate", name: "Gate", value: true, "effective-value": false, schema: { type: "boolean" } },
  ],
};

const mime = { ".html": "text/html", ".css": "text/css", ".js": "text/javascript", ".woff2": "font/woff2" };

async function capture(browser, mode) {
  const studio = path.join(root, mode, "studio");
  const server = http.createServer(async (req, res) => {
    const url = new URL(req.url, "http://127.0.0.1");
    const route = url.pathname === "/push-display" ? "index.html" : url.pathname.replace(/^\/studio\//, "");
    if (path.isAbsolute(route) || route.split("/").includes("..")) {
      res.writeHead(404).end();
      return;
    }
    try {
      const body = await fs.readFile(path.join(studio, route)).catch((error) => {
        if (error.code === "ENOENT") return fs.readFile(path.join(shared, route));
        throw error;
      });
      res.writeHead(200, { "content-type": mime[path.extname(route)] || "application/octet-stream" })
        .end(body);
    } catch {
      res.writeHead(404).end();
    }
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const page = await browser.newPage({ viewport: { width: 960, height: 160 }, deviceScaleFactor: 1 });
  const errors = [];
  page.on("pageerror", (error) => errors.push(error.message));
  try {
    await page.goto(`http://127.0.0.1:${server.address().port}/push-display`, { waitUntil: "load" });
    await page.waitForFunction(() => window.tolglowPushDisplay?.ready === true);
    await page.evaluate((view) => window.tolglowPushDisplay.update(view), fixture);
    await page.evaluate(() => document.fonts.ready);
    await page.getByLabel("Captured audio waveform").waitFor();
    assert.equal(await page.locator(".push-parameter.touched").count(), 0);
    const values = await page.locator(".push-compact-value").evaluateAll((nodes) =>
      nodes.map((node) => ({ text: node.firstChild.textContent, unit: node.querySelector("small")?.textContent ?? null,
        width: node.clientWidth, contentWidth: node.scrollWidth, encoder: Number(node.closest("article").dataset.encoder) })));
    assert.equal(values.length, 8);
    const trace = await page.locator(".push-audio svg").evaluate((node) => node.outerHTML);
    const waveform = crypto.createHash("sha256").update(trace).digest("hex");
    await page.locator("#push-display").screenshot({ path: path.join(destination, `${mode}.png`), animations: "disabled" });

    let motion;
    if (mode === "after") {
      assert.deepEqual(values.map(({ text }) => text), ["0.8", "Smooth", "0.12346", "-0.5", "0", "0.75", "7/6", "Off"]);
      assert.equal(values[6].unit, "beats");
      assert.ok(values.every(({ width, contentWidth }) => contentWidth <= width));
      motion = [];
      for (const [label, tilt] of [["updated", -0.25], ["returned", -0.5]]) {
        const next = structuredClone(fixture);
        next.parameters.slice(2, 6).forEach((entry) => { entry["effective-value"][1] = tilt; });
        await page.evaluate((view) => window.tolglowPushDisplay.update(view), next);
        await page.waitForFunction((value) =>
          document.querySelector('.push-parameter[data-encoder="3"] .push-compact-value')?.firstChild?.textContent === value, String(tilt));
        const frameValues = await page.locator(".push-compact-value").evaluateAll((nodes) =>
          nodes.map((node) => node.firstChild.textContent));
        const expected = values.map(({ text }, i) => i === 3 ? String(tilt) : text);
        assert.deepEqual(frameValues, expected);
        const frameTrace = await page.locator(".push-audio svg").evaluate((node) => node.outerHTML);
        assert.equal(frameTrace, trace);
        const filename = `tilt-${label}.png`;
        await page.locator("#push-display").screenshot({ path: path.join(destination, filename), animations: "disabled" });
        motion.push({ filename, tilt, values: frameValues });
      }
    }
    assert.deepEqual(errors, []);
    return { values, waveform, motion };
  } finally {
    await page.close();
    await new Promise((resolve) => server.close(resolve));
  }
}

async function main() {
  await fs.mkdir(destination, { recursive: true });
  const browser = await chromium.launch({ executablePath: "/usr/bin/chromium", args: ["--no-sandbox"] });
  try {
    const before = await capture(browser, "before");
    const after = await capture(browser, "after");
    assert.equal(before.waveform, after.waveform);
    assert.deepEqual(before.values.slice(2, 6).map(({ text }) => text), Array(4).fill("0.123 · -0.5 · 0 · 0.75"));
    assert.equal(before.values[6].text, "1.167");
    const receipt = { browser: browser.version(), input: "display snapshot with generated audio and no touches",
      before, after, singleAxisRefresh: true };
    await fs.writeFile(path.join(destination, "receipt.json"), JSON.stringify(receipt, null, 2) + "\n");
    process.stdout.write(JSON.stringify(receipt, null, 2) + "\n");
  } finally {
    await browser.close();
  }
}

main().catch((error) => { console.error(error); process.exitCode = 1; });
