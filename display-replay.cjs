const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const http = require("node:http");
const path = require("node:path");
const { chromium } = require("playwright-core");

const assets = path.resolve(process.argv[2] || "/tmp/tolglow-813-studio");
const output = path.resolve(process.argv[3] || ".");
const mime = {
  ".html": "text/html", ".css": "text/css", ".js": "text/javascript", ".woff2": "font/woff2",
};

async function main() {
  const server = http.createServer(async (req, res) => {
    const url = new URL(req.url, "http://127.0.0.1");
    const route = url.pathname === "/push-display" ? "index.html" : url.pathname.replace(/^\/studio\//, "");
    if (path.isAbsolute(route) || route.split("/").includes("..")) {
      res.writeHead(404).end();
      return;
    }
    try {
      const file = await fs.readFile(path.join(assets, route));
      res.writeHead(200, { "content-type": mime[path.extname(route)] || "application/octet-stream" }).end(file);
    } catch {
      res.writeHead(404).end();
    }
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const browser = await chromium.launch({ executablePath: "/usr/bin/chromium", args: ["--no-sandbox"] });
  try {
    const receipt = { browser: browser.version(), input: "Semantic display frames captured from real Push MIDI sessions" };
    for (const kind of ["push-2", "push-3"]) {
      const views = JSON.parse(await fs.readFile(path.join(output, `${kind}-views.json`), "utf8"));
      const page = await browser.newPage({ viewport: { width: 960, height: 160 }, deviceScaleFactor: 1 });
      const errors = [];
      const frames = {};
      page.on("pageerror", (error) => errors.push(error.message));
      try {
        await page.goto(`http://127.0.0.1:${server.address().port}/push-display`, { waitUntil: "load" });
        await page.waitForFunction(() => window.tolglowPushDisplay?.ready === true);
        for (const [phase, view] of Object.entries(views)) {
          await page.evaluate((snapshot) => window.tolglowPushDisplay.update(snapshot), view);
          await page.evaluate(() => document.fonts.ready);
          await page.getByLabel("Eight encoder parameters").waitFor();
          frames[phase] = await page.evaluate(() => {
            const panel = document.querySelector(".push-compound-area");
            const rect = panel?.getBoundingClientRect();
            const slots = [...document.querySelectorAll(".push-parameter")];
            const dials = [...(panel?.querySelectorAll(".ring-component") || [])];
            const centre = (node) => {
              const box = node.getBoundingClientRect();
              return box.x + box.width / 2;
            };
            return {
              panel: rect ? { x: rect.x, y: rect.y, width: rect.width, height: rect.height } : null,
              slots: slots.length,
              dialCentres: dials.map(centre),
              encoderCentres: slots.slice(2, 6).map(centre),
              values: dials.map((node) => Number(node.querySelector(".dial-number")?.textContent)),
              touched: slots.filter((node) => node.classList.contains("touched")).map((node) => Number(node.dataset.encoder)),
            };
          });
          await page.locator("#push-display").screenshot({
            path: path.join(output, `${kind}-${phase}.png`),
            animations: "disabled",
          });
        }
        assert.deepEqual(errors, []);
        assert.equal(frames.bank.panel, null);
        assert.equal(frames.expired.panel, null);
        assert.equal(frames.bank.slots, 8);
        assert.equal(frames.expired.slots, 8);
        assert.deepEqual(frames.touch.panel, frames.linger.panel);
        assert.deepEqual(frames.retouch.panel, frames.linger.panel);
        assert.deepEqual(frames.touch.touched, [2]);
        assert.deepEqual(frames.linger.touched, []);
        assert.deepEqual(frames.retouch.touched, [4]);
        for (const phase of ["touch", "linger", "retouch"]) {
          const state = frames[phase];
          const targetValues = views[phase]["vector-encoders"].components.map((entry) => entry.value);
          assert.equal(state.dialCentres.length, 4);
          assert.ok(state.dialCentres.every((value, i) => Math.abs(value - state.encoderCentres[i]) < 4));
          assert.ok(state.values.every((value, i) => Math.abs(value - targetValues[i]) < 0.0001));
        }
        receipt[kind] = frames;
      } finally {
        await page.close();
      }
    }
    await fs.writeFile(path.join(output, "browser-receipt.json"), JSON.stringify(receipt, null, 2) + "\n");
    console.log(JSON.stringify(receipt, null, 2));
  } finally {
    await browser.close();
    await new Promise((resolve) => server.close(resolve));
  }
}

main().catch((error) => { console.error(error); process.exitCode = 1; });
