// Exercise the shared route metadata through the optimized Studio and Ring asset server.
import assert from 'node:assert/strict';
import {mkdir, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium, webkit} from 'playwright-core';

const [origin, directory] = process.argv.slice(2);
const useWebKit = process.env.STUDIO_TEST_BROWSER === 'webkit';
const profiles = [
  ['phone-320', 320, 640], ['phone-360', 360, 780],
  ['phone', 390, 844], ['ipad-portrait', 820, 1180],
  ['ipad', 1024, 768], ['desktop', 1440, 900]
];

async function measureShell(page) {
  return page.evaluate(() => {
    const bounds = element => {
      const {left, right, top, bottom, width, height} = element.getBoundingClientRect();
      return {left, right, top, bottom, width, height};
    };
    const rail = ['.page-tab', '.grid-toolbar .segmented', '.cue-cell', '.grid-footer button'];
    const nav = document.querySelector('.sidebar nav');
    const links = [...nav.querySelectorAll('a.nav-item')].map(link => {
      const icon = link.querySelector('.nav-icon');
      const title = [...link.querySelectorAll('.nav-title,.nav-short')].find(el => el.offsetWidth);
      return {
        url: link.pathname, name: link.getAttribute('aria-label'), label: title.textContent,
        size: parseFloat(getComputedStyle(title).fontSize), box: bounds(link), text: bounds(title),
        mask: getComputedStyle(icon).maskImage, shortcut: link.querySelector('.nav-key').textContent
      };
    });
    return {
      overflow: document.documentElement.scrollWidth - innerWidth, links,
      nav: {box: bounds(nav), clientWidth: nav.clientWidth, scrollWidth: nav.scrollWidth},
      gutter: rail.map(selector => bounds(document.querySelector(selector)).left),
      firstRow: [...document.querySelectorAll('.cue-cell[data-y="0"]')].map(bounds)
    };
  });
}

async function visibleNavLink(link) {
  await link.page().waitForFunction(name => {
    const nav = document.querySelector('.sidebar nav');
    const anchor = [...nav.querySelectorAll('a')].find(a => a.getAttribute('aria-label') === name);
    const rail = nav.getBoundingClientRect();
    const box = anchor.getBoundingClientRect();
    const hit = document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2);
    return box.left >= rail.left - 1 && box.right <= rail.right + 1 && anchor.contains(hit);
  }, await link.getAttribute('aria-label'), {timeout: 4000});
}

async function scrollNav(page, nav, direction) {
  const box = await nav.boundingBox();
  const y = box.y + box.height / 2;
  if (useWebKit) {
    const scrollWidth = await nav.evaluate(rail => rail.scrollWidth);
    await page.mouse.move(box.x + box.width / 2, y);
    await page.mouse.wheel(direction * scrollWidth, 0);
    return;
  }
  const cdp = await page.context().newCDPSession(page);
  try {
    const start = direction > 0 ? .85 : .15;
    const finger = fraction => [{x: box.x + fraction * box.width, y}];
    await cdp.send('Input.dispatchTouchEvent', {type: 'touchStart', touchPoints: finger(start)});
    for (let step = 1; step <= 8; step++) {
      await cdp.send('Input.dispatchTouchEvent', {type: 'touchMove', touchPoints: finger(start - direction * step * .09)});
    }
    await cdp.send('Input.dispatchTouchEvent', {type: 'touchEnd', touchPoints: []});
  } finally { await cdp.detach(); }
}

async function verifyCueGridScroll(page, id) {
  const grid = page.locator('.cue-grid-scroll');
  const documentPosition = () => page.evaluate(() => [scrollX, scrollY, document.documentElement.scrollWidth]);
  const [, originalTop] = await documentPosition();
  await grid.scrollIntoViewIfNeeded();
  const before = await documentPosition();
  const box = await grid.boundingBox();
  const scrollWidth = await grid.evaluate(element => element.scrollWidth);
  await page.mouse.move(box.x + box.width / 2, box.y + 28);
  await page.mouse.wheel(scrollWidth, 0);
  await page.waitForFunction(() => {
    const grid = document.querySelector('.cue-grid-scroll');
    const pad = grid.querySelector('.cue-cell[data-x="7"][data-y="0"]');
    const rail = grid.getBoundingClientRect();
    const box = pad.getBoundingClientRect();
    const hit = document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2);
    return grid.scrollLeft > 0 && box.left >= rail.left - 1 && box.right <= rail.right + 1 && pad.contains(hit);
  }, null, {timeout: 4000});
  assert.deepEqual(await documentPosition(), before, id + ' cue scroll stays inside the grid');
  await grid.evaluate((element, top) => {
    element.scrollLeft = 0;
    scrollTo(0, top);
  }, originalTop);
}

async function verifyPhoneNavigation(page, id, report) {
  const nav = page.getByRole('navigation', {name: 'Studio views'});
  const perform = nav.getByRole('link', {name: 'Perform', exact: true});
  const debug = nav.getByRole('link', {name: 'Debug', exact: true});
  const current = async (link, path) => {
    await page.waitForURL('**' + path);
    await page.waitForFunction(path => {
      const selected = document.querySelectorAll('.sidebar a[aria-current="page"]');
      return selected.length === 1 && selected[0].pathname === path;
    }, path);
    await visibleNavLink(link);
  };

  // Tab from the preceding skip link, including into the clipped part of the rail.
  await page.getByRole('link', {name: 'Skip to show controls'}).focus();
  for (const {name} of report.links) {
    const link = nav.getByRole('link', {name, exact: true});
    await page.keyboard.press('Tab');
    assert.ok(await link.evaluate(a => a === document.activeElement && a.matches(':focus-visible')),
      id + ' keyboard focus ' + name);
    await visibleNavLink(link);
  }
  await page.keyboard.press('Enter');
  await current(debug, '/debug');
  await page.keyboard.press('Control+1');
  await current(perform, '/perform');
  await page.goBack();
  await current(debug, '/debug');
  await page.goForward();
  await current(perform, '/perform');

  if (report.nav.scrollWidth > report.nav.clientWidth) {
    await scrollNav(page, nav, 1);
    await visibleNavLink(debug);
  }
  // Tap the exposed target by coordinates to avoid locator auto-scrolling.
  const target = await debug.boundingBox();
  await page.touchscreen.tap(target.x + target.width / 2, target.y + target.height / 2);
  await current(debug, '/debug');
  await page.goto(origin + '/debug');
  await current(debug, '/debug');
  if (id === 'phone-320') {
    const phone = page.viewportSize();
    for (let round = 0; round < 6; round++) {
      await page.setViewportSize({width: 1024, height: 768});
      await current(debug, '/debug');
      await page.setViewportSize(phone);
      await current(debug, '/debug');
    }

    await page.evaluate(() => document.documentElement.style.setProperty('--studio-nav-inset', '34px'));
    await current(debug, '/debug');
    const safeArea = await nav.evaluate(rail => ({
      clearance: innerHeight - rail.getBoundingClientRect().bottom,
      clientHeight: rail.clientHeight, scrollHeight: rail.scrollHeight
    }));
    assert.ok(safeArea.clearance >= 34, id + ' bottom safe-area clearance');
    assert.equal(safeArea.scrollHeight, safeArea.clientHeight, id + ' no vertical nav overflow');

    await scrollNav(page, nav, -1);
    await visibleNavLink(perform);
    await page.setViewportSize({...phone, height: phone.height - 40});
    const manualOffset = await nav.evaluate(rail => new Promise(resolve => {
      requestAnimationFrame(() => requestAnimationFrame(() => resolve(rail.scrollLeft)));
    }));
    assert.equal(manualOffset, 0, id + ' preserves manual navigation scroll on a height-only resize');
    assert.equal(await debug.getAttribute('aria-current'), 'page');
  }
}

async function verify(page, id, width) {
  await page.goto(origin + '/perform');
  await page.getByRole('button', {name: /^Ember, column/}).waitFor();
  await page.locator('.connection .connected').waitFor({state: 'attached'});
  await page.evaluate(() => document.fonts.ready);
  const report = await measureShell(page);
  console.log('Checking', id, 'at', width, 'CSS pixels');
  await writeFile(join(directory, id + '.json'), JSON.stringify(report, null, 2));
  await page.screenshot({path: join(directory, id + '.png')});
  assert.equal(report.overflow, 0, id + ' document overflow');
  assert.ok(Math.max(...report.gutter) - Math.min(...report.gutter) <= 1, id + ' grid gutters');
  assert.equal(report.firstRow.length, 8);
  if (width >= 390) {
    assert.ok(report.firstRow.every(pad => pad.left >= 0 && pad.right <= width), id + ' visible pads');
  } else {
    await verifyCueGridScroll(page, id);
  }
  assert.equal(report.links.length, 8);
  for (const [index, {mask, name, size, box, text}] of report.links.entries()) {
    assert.ok(size >= 10 && text.left >= box.left - 1 && text.right <= box.right + 1, id + ' label ' + name);
    if (width <= 1000) assert.ok(box.height >= 44 && box.width >= 44, id + ' touch target ' + name);
    if (width <= 600) {
      assert.ok(text.left - box.left >= 5 && box.right - text.right >= 5, id + ' label padding ' + name);
      if (index > 0) {
        const previous = report.links[index - 1];
        assert.ok(text.left - previous.text.right >= 10, id + ' adjacent label gap ' + name);
        assert.ok(Math.abs(text.top - previous.text.top) <= 1, id + ' label baseline ' + name);
      }
    }
    const url = /^url\("([^"]+)"\)$/.exec(mask)?.[1];
    assert.ok(url, name + ' has an icon mask');
    const res = await page.request.get(url);
    assert.ok(res.ok(), name + ' asset served');
    assert.match(await res.text(), /<svg\s/);
    await page.evaluate(async src => { const img = new Image(); img.src = src; await img.decode(); }, url);
  }
  if (width <= 600) {
    if (width <= 360) assert.ok(report.nav.scrollWidth > report.nav.clientWidth, id + ' overflowing nav scrolls');
    await verifyPhoneNavigation(page, id, report);
    return;
  }
  const debug = page.getByRole('link', {name: 'Debug', exact: true});
  await debug.click();
  await page.waitForURL('**/debug');
  await page.keyboard.press('Control+1');
  await page.waitForURL('**/perform');
  await page.locator('a[data-view="perform"][aria-current="page"]').waitFor();
}

await mkdir(directory, {recursive: true});
const browser = useWebKit
  ? await webkit.launch()
  : await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
      args: ['--disable-dev-shm-usage', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
try {
  for (const [id, width, height] of profiles) {
    const page = await browser.newPage({viewport: {width, height}, hasTouch: id !== 'desktop'});
    await verify(page, id, width);
    await page.close();
  }
} finally { await browser.close(); }
