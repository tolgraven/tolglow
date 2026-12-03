const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const http = require("node:http");
const path = require("node:path");
const { chromium } = require("playwright-core");

const root = path.resolve(process.argv[2] || "/tmp/tol471-vector-proof");
const shared = path.resolve(process.argv[3] || "/tmp/tol471-encoder-readouts/resources/studio");
const destination = path.join(root, "evidence");
const mime = { ".html": "text/html", ".css": "text/css", ".js": "text/javascript", ".woff2": "font/woff2" };

async function capture(browser, mode, views) {
  const bundle = path.join(root, mode, "studio");
  const server = http.createServer(async (req, res) => {
    const url = new URL(req.url, "http://127.0.0.1");
    const route = url.pathname === "/push-display" ? "index.html" : url.pathname.replace(/^\/studio\//, "");
    if (path.isAbsolute(route) || route.split("/").includes("..")) {
      res.writeHead(404).end();
      return;
    }
    try {
      const body = await fs.readFile(path.join(bundle, route)).catch((error) => {
        if (error.code === "ENOENT") return fs.readFile(path.join(shared, route));
        throw error;
      });
      res.writeHead(200, { "content-type": mime[path.extname(route)] || "application/octet-stream" }).end(body);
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
    const frames = {};
    for (const [phase, view] of Object.entries(views)) {
      await page.evaluate((snapshot) => window.tolglowPushDisplay.update(snapshot), view);
      await page.evaluate(() => document.fonts.ready);
      await page.getByLabel("Eight encoder parameters").waitFor();
      frames[phase] = await page.evaluate(() => {
        const panel = document.querySelector(".push-compound-area");
        const rect = panel?.getBoundingClientRect();
        const slots = [...document.querySelectorAll(".push-parameter")];
        const rings = [...document.querySelectorAll(".ring-component")];
        const centres = rings.map((node) => {
          const box = node.getBoundingClientRect();
          return box.x + box.width / 2;
        });
        return {
          panel: rect ? { x: rect.x, y: rect.y, width: rect.width, height: rect.height } : null,
          duplicateRings: document.querySelectorAll(".typed-rings").length,
          dialCentres: centres,
          assignedCentres: rings.map((_, i) => {
            const box = slots[i + 2].getBoundingClientRect();
            return box.x + box.width / 2;
          }),
          values: rings.map((node) => node.querySelector(".dial-number")?.textContent),
          touched: slots.filter((node) => node.classList.contains("touched")).map((node) => Number(node.dataset.encoder)),
        };
      });
      await page.locator("#push-display").screenshot({
        path: path.join(destination, `${mode}-${phase}.png`),
        animations: "disabled",
      });
    }
    assert.deepEqual(errors, []);
    if (mode === "before") {
      assert.ok(frames.touch.panel.width > 600);
      assert.equal(frames.linger.panel, null);
      assert.equal(frames.linger.duplicateRings, 4);
    } else {
      assert.deepEqual(frames.touch.panel, frames.linger.panel);
      assert.deepEqual(frames.retouch.panel, frames.linger.panel);
      assert.deepEqual(frames.touch.dialCentres, frames.linger.dialCentres);
      assert.deepEqual(frames.retouch.dialCentres, frames.linger.dialCentres);
      for (const phase of ["touch", "linger", "retouch"]) {
        const state = frames[phase];
        assert.equal(state.duplicateRings, 0);
        assert.equal(state.dialCentres.length, 4);
        assert.ok(state.dialCentres.every((value, i) => Math.abs(value - state.assignedCentres[i]) < 4));
      }
      assert.deepEqual(frames.touch.touched, [2]);
      assert.deepEqual(frames.linger.touched, []);
      assert.deepEqual(frames.retouch.touched, [4]);
      assert.deepEqual(frames.touch.values, ["0.25", "0.5", "0.75", "1"]);
      assert.deepEqual(frames.linger.values, frames.touch.values);
      assert.deepEqual(frames.retouch.values, ["0.25", "0.5", "0.9", "1"]);
      assert.equal(frames.expired.panel, null);
    }
    return frames;
  } finally {
    await page.close();
    await new Promise((resolve) => server.close(resolve));
  }
}

async function main() {
  const fixture = JSON.parse(await fs.readFile(path.join(destination, "projected-takeover.json"), "utf8"));
  const touch = {
    ...fixture,
    "display-mode": "parameters",
    page: "Rehearsal",
    bpm: 120,
    master: 0.8,
    cue: { name: "Moving wash", "active?": true },
    cells: ["Moving wash", "Accent", "Warm", "Cool", "Wide", "Fade", "Pulse", "Blackout"].map((name) => ({ name })),
    parameters: fixture.parameters.slice(0, 6),
  };
  touch.parameters[0].name = "Level";
  touch.parameters[1].name = "Shape";
  const linger = structuredClone(touch);
  delete linger["touched-parameter"];
  delete linger["touched-parameters"];
  for (const component of linger["vector-encoders"].components) component["touched?"] = false;

  const retouch = structuredClone(linger);
  retouch["touched-parameter"] = { "instance-id": "i1", param: "offset", component: 2, encoder: 4 };
  retouch["touched-parameters"] = [retouch["touched-parameter"]];
  for (const component of retouch.parameters.slice(2)) component.value[2] = 0.9;
  Object.assign(retouch["vector-encoders"].components[2], { value: 0.9, amount: 0.9, text: "0.900", "touched?": true });

  const expired = structuredClone(linger);
  const oldOffset = { ...expired.parameters[2] };
  delete oldOffset["vector-component?"];
  expired.parameters = [...expired.parameters.slice(0, 2), oldOffset,
    ...["Focus", "Size", "Spread"].map((name) => ({ id: name.toLowerCase(), name, value: 0.5,
      schema: { type: "number", bounds: [0, 1] } }))];
  delete expired["vector-encoders"];

  const browser = await chromium.launch({ executablePath: "/usr/bin/chromium", args: ["--no-sandbox"] });
  try {
    const views = { touch, linger, retouch, expired };
    const before = await capture(browser, "before", views);
    const after = process.env.TOL471_BEFORE_ONLY ? undefined : await capture(browser, "after", views);
    const receipt = { browser: browser.version(), input: "JVM-projected vector fixture and injected browser snapshots", before, after };
    if (after) await fs.writeFile(path.join(destination, "receipt.json"), JSON.stringify(receipt, null, 2) + "\n");
    process.stdout.write(JSON.stringify(receipt, null, 2) + "\n");
  } finally {
    await browser.close();
  }
}

main().catch((error) => { console.error(error); process.exitCode = 1; });
