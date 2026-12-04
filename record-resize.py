from pathlib import Path
import sys

path = Path(sys.argv[1])
source = path.read_text()
source = source.replace("    return box.left >= rail.left - 1 && box.right <= rail.right + 1 && anchor.contains(hit);", """    const visible = box.left >= rail.left - 1 && box.right <= rail.right + 1 && anchor.contains(hit);
    if (window.resizeTrace) {
      const check = {kind: 'hit-test', name, visible, viewport: innerWidth,
        offset: nav.scrollLeft, link: [box.left, box.right], rail: [rail.left, rail.right]};
      const previous = window.resizeTrace.at(-1);
      if (!previous || JSON.stringify(check) !== JSON.stringify(previous.result)) {
        window.resizeTrace.push({t: performance.now(), result: check});
      }
    }
    return visible;""")
source = source.replace("""    const phone = page.viewportSize();
    for (let round = 0; round < 6; round++) {""", """    const phone = page.viewportSize();
    try {
    for (let round = 0; round < 6; round++) {""")
source = source.replace("""      await current(debug, '/debug');
    }

    await page.evaluate(() => document.documentElement.style.setProperty('--studio-nav-inset', '34px'));""", """      await current(debug, '/debug');
    }
    } catch (error) {
      await page.screenshot({path: join(directory, 'resize-failed.png')});
      await writeFile(join(directory, 'resize-trace.json'), JSON.stringify(await page.evaluate(() => window.resizeTrace), null, 2));
      throw error;
    }
    await page.screenshot({path: join(directory, 'resize-passed.png')});
    await writeFile(join(directory, 'resize-trace.json'), JSON.stringify(await page.evaluate(() => window.resizeTrace), null, 2));

    await page.evaluate(() => document.documentElement.style.setProperty('--studio-nav-inset', '34px'));""")
source = source.replace("""    await verify(page, id, width);""", """    await page.addInitScript(() => {
      window.resizeTrace = [];
      const trace = (result) => window.resizeTrace.push({t: performance.now(), result});
      window.addEventListener('resize', () => trace({kind: 'window-resize', viewport: innerWidth}));
      const NativeResizeObserver = window.ResizeObserver;
      window.ResizeObserver = class extends NativeResizeObserver {
        constructor(callback) {
          super((entries, observer) => {
            for (const entry of entries) {
              if (entry.target.matches('.sidebar nav')) {
                trace({kind: 'rail-observer', viewport: innerWidth, railWidth: entry.contentRect.width});
              }
            }
            callback(entries, observer);
          });
        }
      };
    });
    await verify(page, id, width);""")
path.write_text(source)
