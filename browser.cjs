const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");
const {chromium} = require(process.env.PLAYWRIGHT_CORE);

(async () => {
  const [control, output] = process.argv.slice(2);
  const portFile = path.join(control, "port");
  for (let attempt = 0; attempt < 240; attempt++) {
    if (await fs.access(portFile).then(() => true, () => false)) break;
    await new Promise(resolve => setTimeout(resolve, 500));
  }
  const origin = `http://127.0.0.1:${await fs.readFile(portFile, "utf8")}`;
  const browser = await chromium.launch({
    executablePath: "/usr/bin/chromium",
    args: ["--no-sandbox", "--disable-dev-shm-usage"],
  });
  const errors = [];
  const results = {chromium: browser.version(), viewports: []};
  const clock = state => fs.writeFile(path.join(control, state), "");
  const waitValue = (page, value) => page.waitForFunction(
    expected => document.querySelector("#reference-profile")?.value === expected, value);
  const waitSelection = (page, value, reason) => page.waitForFunction(async ({value, reason}) => {
    const response = await fetch("/api/section-reference", {headers: {Accept: "application/json"}});
    const data = await response.json();
    return data["selected-profile-id"] === value && (reason ? data.reason === reason : data.status === "aligned");
  }, {value, reason});
  const open = async (width, height, hasTouch) => {
    const context = await browser.newContext({viewport: {width, height}, hasTouch});
    const page = await context.newPage();
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(`${origin}/connections`, {waitUntil: "domcontentloaded"});
    const card = page.getByRole("region", {name: "Track reference"});
    const select = card.getByLabel("Saved track profile");
    const apply = card.getByRole("button", {name: "Apply profile"});
    await select.waitFor();
    await card.scrollIntoViewIfNeeded();
    const bounds = await card.boundingBox();
    const selectorBounds = await select.boundingBox();
    const buttonBounds = await apply.boundingBox();
    assert.ok(bounds.x >= -1 && bounds.x + bounds.width <= width + 1);
    assert.ok(selectorBounds.width <= bounds.width && selectorBounds.height >= 44);
    assert.ok(buttonBounds.height >= 44);
    results.viewports.push({width, height, hasTouch, cardWidth: bounds.width,
                           selectHeight: selectorBounds.height, applyHeight: buttonBounds.height});
    return {page, card, select, apply};
  };
  try {
    const desktop = await open(1440, 900, false);
    assert.equal(await desktop.select.inputValue(), "original");
    assert.ok(await desktop.apply.isDisabled());
    const selected = desktop.page.waitForResponse(response =>
      new URL(response.url()).pathname === "/api/section-reference/select-profile");
    await desktop.select.selectOption("revised");
    await desktop.apply.focus();
    await desktop.apply.press("Enter");
    assert.equal((await selected).status(), 200);
    await waitSelection(desktop.page, "revised", "waiting");
    await desktop.card.getByText("Waiting for a trusted position observation.").waitFor();
    await clock("qualify-revised");
    await desktop.card.getByText("Aligned", {exact: true}).waitFor();
    await waitSelection(desktop.page, "revised");
    await desktop.card.screenshot({path: path.join(output, "studio-aligned-desktop.png")});
    const tablet = await open(820, 1180, true);
    const phone = await open(390, 844, true);
    assert.equal(await phone.select.inputValue(), "revised");
    await phone.card.screenshot({path: path.join(output, "studio-aligned-phone.png")});

    await desktop.page.locator('nav a[data-view="perform"]').click();
    await desktop.page.waitForURL("**/perform");
    const section = '#timeline-panel .timeline-section[data-source="reference"]';
    await desktop.page.locator(section).first().waitFor();
    results.matchedSections = await desktop.page.locator(section).evaluateAll(elements =>
      elements.map(element => element.querySelector("strong").textContent));
    await phone.select.selectOption("");
    assert.equal(await phone.select.inputValue(), "");
    await clock("select-original-in-repl");
    await waitValue(phone.page, "original");
    await waitValue(tablet.page, "original");
    results.replSelectionSupersededLocalDraft = true;
    await phone.card.getByText("Waiting for a trusted position observation.").waitFor();
    await desktop.page.locator(section).first().waitFor({state: "detached"});
    await clock("restore-show");
    await phone.card.getByText("Apply the saved profile for the current show session.").waitFor();
    await waitSelection(phone.page, "original", "show-changed");
    await phone.apply.tap();
    await waitSelection(phone.page, "original", "waiting");
    results.reappliedAfterRestore = true;
    await phone.select.selectOption("");
    const cleared = phone.page.waitForResponse(response =>
      new URL(response.url()).pathname === "/api/section-reference/select-profile");
    await phone.apply.tap();
    assert.equal((await cleared).status(), 200);
    await waitSelection(phone.page, null, "no-profile-selected");
    await waitValue(tablet.page, "");
    await phone.card.getByText("Select a saved profile to use as the track reference.").waitFor();
    assert.deepEqual(errors, []);
    console.log(JSON.stringify({...results, errors}, null, 2));
  } finally {
    await clock("stop");
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
