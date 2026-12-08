// In the mix under a show that launches a one-beat cue every 0.35 s
// (tolglow.qa.performance-layout "mix-churn"). Samples every card each
// animation frame and checks the board stays calm: a new card fades in, an
// ended card lingers tinted red and fades out, and cards that change place
// glide there instead of jumping. Writes samples, a summary and screenshots.
import assert from 'node:assert/strict';
import {mkdir, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin, directory] = process.argv.slice(2);
await mkdir(directory, {recursive: true});
const seconds = Number(process.env.MIX_CHURN_SECONDS || 8);
const browser = await chromium.launch({executablePath: process.env.CHROMIUM_PATH || '/usr/bin/chromium',
  args: ['--disable-dev-shm-usage', '--use-angle=swiftshader', '--enable-unsafe-swiftshader']});
const context = await browser.newContext({viewport: {width: 1440, height: 1000}, deviceScaleFactor: 2});
const page = await context.newPage();
const errors = [];
page.on('pageerror', error => errors.push(String(error)));
try {
  await page.goto(origin + '/perform');
  const board = page.locator('.live-board');
  await board.locator('[data-live-instance]').first().waitFor({timeout: 30000});
  await board.evaluate(node => scrollTo(0, node.getBoundingClientRect().top + scrollY - 60));

  const frames = await page.evaluate(seconds => new Promise(resolve => {
    const frames = [], end = performance.now() + seconds * 1000;
    const step = now => {
      frames.push({t: now, cards: [...document.querySelectorAll('.live-board .live-effect-grid>[data-live-instance]')].map(card => {
        const {x, y} = card.getBoundingClientRect(), style = getComputedStyle(card);
        // The ended fade is a filter: opacity() on top of the card's opacity.
        const filtered = /opacity\(([\d.]+)\)/.exec(style.filter);
        return {id: card.dataset.liveInstance, x, y, opacity: Number(style.opacity) * (filtered ? Number(filtered[1]) : 1),
          ended: Number(style.getPropertyValue("--ended") || 0)};
      })});
      if (now < end) requestAnimationFrame(step); else resolve(frames);
    };
    requestAnimationFrame(step);
  }), seconds);

  // Per card: when it was in the DOM, whether it faded in and out, its largest
  // single-frame move while staying, and how many frames that move took.
  const cards = new Map(), rem = 14;
  const moves = frames.map((frame, index) => {
    const before = new Map((frames[index - 1]?.cards || []).map(card => [card.id, card]));
    return new Map(frame.cards.filter(card => before.has(card.id)).map(card => {
      const prior = before.get(card.id);
      return [card.id, Math.hypot(card.x - prior.x, card.y - prior.y)];
    }));
  });
  let jumps = 0, glides = 0;
  frames.forEach((frame, index) => {
    for (const card of frame.cards) {
      const entry = cards.get(card.id) || {first: frame.t, minOpacity: 1, maxEnded: 0, fadedIn: false};
      entry.last = frame.t;
      entry.minOpacity = Math.min(entry.minOpacity, card.opacity);
      entry.maxEnded = Math.max(entry.maxEnded, card.ended);
      if (!cards.has(card.id) && index > 0 && card.opacity < 0.9) entry.fadedIn = true;
      cards.set(card.id, entry);
      const moved = moves[index].get(card.id);
      if (!(moved > 0.5)) continue;
      // A jump is a move of more than 2rem that starts and finishes in one
      // frame: the card was still the frame before and is still the frame
      // after. Any other move is a glide frame.
      // Skips the first half second (page warm-up under SwiftShader drops
      // frames mid-glide) and cards already faded out.
      const still = other => !(other?.get(card.id) > 0.5);
      const counted = frame.t - frames[0].t > 500 && card.opacity > 0.05;
      if (counted && moved > 2 * rem && still(moves[index - 1]) && still(moves[index + 1])) jumps += 1; else glides += 1;
    }
  });
  // Order changes are reported, not asserted: the show's effective order
  // itself reshuffles releasing launches now and then. An ended card's fade
  // never restarts.
  let swaps = 0, restarts = 0;
  frames.forEach((frame, index) => {
    if (!index) return;
    const was = frames[index - 1].cards.map(card => card.id), now = frame.cards.map(card => card.id);
    const kept = now.filter(id => was.includes(id));
    if (kept.join() !== was.filter(id => now.includes(id)).join()) swaps += 1;
    const before = new Map(frames[index - 1].cards.map(card => [card.id, card]));
    for (const card of frame.cards) {
      const prior = before.get(card.id);
      if (prior && prior.ended > 0.9 && card.ended > 0.9 && card.opacity > prior.opacity + 0.2) restarts += 1;
    }
  });
  const born = [...cards.values()].filter(card => card.first > frames[0].t);
  const ended = [...cards.values()].filter(card => card.maxEnded > 0.9);
  const summary = {seconds, frames: frames.length, cards: cards.size, born: born.length,
    fadedIn: born.filter(card => card.fadedIn).length, endedRed: ended.length,
    fadedOut: ended.filter(card => card.minOpacity < 0.5).length, jumps, glides, swaps, restarts,
    meanVisibleMs: Math.round(born.reduce((sum, card) => sum + card.last - card.first, 0) / Math.max(1, born.length)),
    errors};
  console.log('mix-churn', JSON.stringify(summary));
  await writeFile(join(directory, 'mix-churn.json'), JSON.stringify({summary, frames}));

  // A board with an ended card still on screen.
  const ghost = page.locator('.live-board .live-effect-grid>[data-live-instance][data-ended]').first();
  await ghost.waitFor({timeout: 5000}).then(() => ghost.evaluate(card => card.scrollIntoView({block: 'center'})))
    .catch(() => {});
  await page.waitForTimeout(120);
  // Viewport shot: an element shot of the tall board resizes the viewport,
  // which restarts the card animations.
  await page.screenshot({path: join(directory, 'mix-churn-ended.png')});

  if (!process.env.MIX_CHURN_REPORT_ONLY) {
    assert.deepEqual(errors, [], 'no page errors');
    assert.ok(born.length >= 5, 'the show launched cards while sampling');
    assert.ok(summary.fadedIn >= born.length * 0.6, 'new cards fade in');
    assert.ok(summary.endedRed >= 3 && summary.fadedOut >= 3, 'ended cards linger red, then fade out');
    assert.equal(jumps, 0, 'cards glide to a new place instead of jumping');
    assert.equal(restarts, 0, 'an ended card fades out once');
    assert.ok(glides > 0, 'cards moved while the show changed');
  }
} finally {
  await context.close();
  await browser.close();
}
