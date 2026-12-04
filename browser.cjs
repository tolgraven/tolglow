const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { chromium } = require(process.env.PLAYWRIGHT_CORE);

(async () => {
  const [control, output] = process.argv.slice(2);
  const portFile = path.join(control, 'port');
  for (let attempt = 0; attempt < 100; attempt++) {
    if (await fs.access(portFile).then(() => true, () => false)) break;
    await new Promise(resolve => setTimeout(resolve, 500));
  }
  const origin = `http://127.0.0.1:${await fs.readFile(portFile, 'utf8')}`;
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH, args: ['--no-sandbox', '--disable-dev-shm-usage']});
  const page = await browser.newPage({viewport: {width: 1440, height: 900}});
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  const panel = page.locator('#timeline-panel');
  const selector = '#timeline-panel .timeline-section[data-source="reference"]';
  const read = () => page.locator(selector).evaluateAll(elements => elements.map(element => ({
    label: element.querySelector('strong').textContent, state: element.dataset.state,
    width: parseFloat(element.style.width),
  })));
  const results = {};
  try {
    await page.goto(`${origin}/perform`, {waitUntil: 'domcontentloaded'});
    await page.waitForFunction(sel => document.querySelectorAll(sel).length === 2, selector);
    results.unbounded = await read();
    assert.deepEqual(results.unbounded.map(row => row.label), ['B', 'A']);
    await panel.screenshot({path: path.join(output, '01-unbounded.png')});

    await fs.writeFile(path.join(control, 'clip'), '');
    await page.waitForFunction(sel => document.querySelectorAll(sel).length === 1, selector);
    results.cutWithinB = await read();
    assert.equal(results.cutWithinB[0].label, 'B');
    assert.ok(results.cutWithinB[0].width < results.unbounded[0].width);
    await panel.screenshot({path: path.join(output, '02-cut-inside.png')});

    await fs.writeFile(path.join(control, 'edge'), '');
    await page.waitForFunction(({selector, prior}) => {
      const rows = document.querySelectorAll(selector);
      return rows.length === 1 && parseFloat(rows[0].style.width) > prior;
    }, {selector, prior: results.cutWithinB[0].width});
    results.cutAtA = await read();
    assert.equal(results.cutAtA[0].label, 'B');
    await panel.screenshot({path: path.join(output, '03-cut-at-boundary.png')});

    await fs.writeFile(path.join(control, 'loop'), '');
    await page.waitForFunction(sel => !document.querySelector(sel)
      && document.querySelector('.timeline-sections .timeline-match')?.textContent.includes('loop'), selector);
    results.afterLoop = await read();
    assert.deepEqual(results.afterLoop, []);
    assert.deepEqual(errors, []);
    console.log(JSON.stringify({results, errors}, null, 2));
  } finally {
    await browser.close();
    await fs.writeFile(path.join(control, 'stop'), '');
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
