// Run against a disposable preview-only Studio with its production bundle.
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

(async () => {
  const browser = await chromium.launch({
    executablePath: process.env.STUDIO_CHROMIUM || "/usr/bin/chromium",
    args: ["--no-sandbox", "--use-angle=swiftshader", "--enable-unsafe-swiftshader"],
  });
  try {
    const page = await browser.newPage({
      baseURL: process.env.STUDIO_URL || "http://127.0.0.1:8500",
      viewport: {width: 834, height: 1112}, hasTouch: true,
    });
    const errors = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto("/compose");
    // A name of this run's own: the identifier follows the name, and a
    // host that already has one gets a second composition, not an edit.
    const name = `Layer test ${Date.now().toString(36)}`;
    await page.locator("#new-composition").tap();
    await page.locator("#row-compose-draft #composition-name:focus").waitFor();
    await page.locator("#composition-name").fill(name);
    await page.locator("#composition-mode").selectOption("macro");
    await page.locator("#composition-opacity").fill("0.65");
    await page.locator("#slot-cue option").first().waitFor({state: "attached"});
    await page.locator("#add-slot").tap();
    await page.locator("#add-slot").tap();
    const slot = page.locator(".layer-transforms").nth(1);
    await slot.locator("summary").tap();
    await slot.getByLabel("Include earlier members’ heads").tap();
    await page.waitForFunction(() => document.querySelectorAll(".layer-transforms input[type=checkbox]")[1]?.checked);
    const select = slot.getByRole("combobox");
    await select.selectOption("beat-hue");
    await select.selectOption("ratio");
    await slot.getByLabel("Denominator").fill("3");
    await slot.getByLabel("Move transform earlier, slot 2, transform 2").tap();
    // Compose is rows (#1488): the saved composition is a row, named by its title.
    const saved = page.locator('[data-row-group="compose/compositions"] .row')
      .filter({has: page.locator(".row__title", {hasText: name})});
    await page.locator("#run-composition").tap();
    await saved.locator(".row__line").getByText("playing").waitFor();
    await page.reload();
    await saved.waitFor();
    if (!(await saved.evaluate(row => row.hasAttribute("data-open")))) await saved.locator(".row__head").tap();
    await saved.getByRole("button", {name: "Edit"}).tap();
    await saved.locator("#composition-name").waitFor();
    await slot.locator("summary").tap();
    assert.equal(await page.locator("#composition-opacity").inputValue(), "0.65");
    assert.equal(await slot.getByLabel("Include earlier members’ heads").isChecked(), true);
    assert.deepEqual(await slot.locator(".layer-transform-heading strong").allTextContents(),
      ["Set beat ratio", "Rotate hue by beat ratio"]);
    assert.equal(await slot.getByLabel("Denominator").inputValue(), "3");
    await saved.locator(".row__control").getByRole("button", {name: `Stop ${name}`}).tap();
    await saved.locator(".row__control").getByRole("button", {name: `Play ${name}`}).waitFor();
    assert.deepEqual(errors, []);
    console.log("Tablet touch passed compound editing, playback, reload, ordering and opacity.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
