const assert = require("node:assert/strict");
const path = require("node:path");
const { chromium } = require("playwright-core");

async function replay(origin, output) {
  const browser = await chromium.launch({ executablePath: "/usr/bin/chromium" });
  try {
    const page = await browser.newPage({ viewport: { width: 1280, height: 850 } });
    page.on("pageerror", error => console.error(error));
    await page.goto(origin, { waitUntil: "domcontentloaded" });
    await page.getByRole("button", { name: "Open operator history" }).click({ timeout: 12000 });
    const history = page.getByRole("dialog", { name: "Operator history" });
    const undo = history.getByRole("button", { name: "Undo", exact: true });
    await history.locator("button:not([disabled])").and(undo).waitFor({ timeout: 8000 });
    await page.screenshot({ path: path.join(output, "03-studio-undo-enabled.png") });

    const receipt = page.waitForResponse(response =>
      new URL(response.url()).pathname === "/api/command"
      && response.request().method() === "POST"
      && /history\/undo/.test(response.request().postData() || ""),
      { timeout: 8000 });
    await undo.click();
    const response = await receipt;
    const body = await response.text();
    assert.equal(response.status(), 200);
    assert.match(body, /accepted/);
    await history.locator("button[disabled]").and(undo).waitFor({ timeout: 6000 });
    const redo = history.getByRole("button", { name: "Redo", exact: true });
    await history.locator("button:not([disabled])").and(redo).waitFor({ timeout: 6000 });
    await page.screenshot({ path: path.join(output, "04-studio-undo-restored.png") });
    console.log(JSON.stringify({
      chromium: browser.version(),
      action: "Studio History Undo",
      request: response.request().postData(),
      route: "/api/command",
      status: response.status(),
      body,
      redoEnabledAfterUndo: true,
    }, null, 2));
  } finally {
    await browser.close();
  }
}

replay(...process.argv.slice(2)).catch(error => {
  console.error(error);
  process.exitCode = 1;
});
