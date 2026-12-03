import assert from 'node:assert/strict';
import {readFile,writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {setTimeout as sleep} from 'node:timers/promises';
import {chromium} from 'playwright-core';
import {createHash} from 'node:crypto';
const {CONTROL,RECEIPT}=process.env;
async function report(name) {
  const end=Date.now()+(name==='ready.json'?120000:35000);
  while (Date.now()<end) {
    try {return JSON.parse(await readFile(join(CONTROL,name),'utf8'));}
    catch(e){if(e.code!=='ENOENT') throw e;}
    await sleep(60);
  }
  throw Error('Timed out awaiting '+name);
}
const {port}=await report('ready.json');
const browser=await chromium.launch({executablePath:'/usr/bin/chromium',args:['--no-sandbox','--disable-dev-shm-usage','--disable-gpu']});
try {
  const page=await browser.newPage({viewport:{width:1260,height:850}});
  const errors=[],requests=[];
  page.on('pageerror',e=>errors.push(String(e)));
  page.on('request',r=>{if(new URL(r.url()).pathname==='/api/command') requests.push(r.postData());});
  const origin='http://127.0.0.1:'+port;
  const compiled=await readFile('resources/studio/js/main.js');
  const served=await (await page.request.get(origin+'/studio/js/main.js')).body();
  assert.equal(createHash('sha256').update(compiled).digest('hex'),createHash('sha256').update(served).digest('hex'));
  await page.goto(origin+'/connections',{waitUntil:'domcontentloaded'});
  const card=page.locator('[data-lfo-id="wash"]');
  await card.waitFor();
  const morph=card.getByLabel('Morph over'),window=card.getByRole('combobox',{name:/^Window\b/});
  const label=select=>select.locator('option:checked').textContent();
  async function expectLabel(select,expected) {
    await select.locator('option:checked').filter({hasText:expected}).waitFor({state:'attached'});
    assert.equal(await label(select),expected);
  }
  await expectLabel(morph,'4/3 beats'); await expectLabel(window,'3 bars');
  await card.scrollIntoViewIfNeeded();
  await card.screenshot({path:join(RECEIPT,'01-fractional-morph.png')});
  const smoothing=card.getByLabel('Smoothing');
  await smoothing.press('Home');
  const settleInput=()=>page.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))));
  await settleInput();
  for(let step=1;step<=8;step++) {
    await smoothing.press('ArrowRight');
    await settleInput();
    assert.equal(await smoothing.inputValue(),String(step/20));
  }
  assert.equal(await smoothing.inputValue(),'0.4');
  await writeFile(join(CONTROL,'update-repl'),'');
  await report('repl.json');
  await page.waitForFunction(()=>document.querySelector('[data-lfo-id="wash"] select:last-of-type') &&
    [...document.querySelectorAll('[data-lfo-id="wash"] select')].some(s=>s.value==='release'));
  const apply=card.getByRole('button',{name:'Apply'});
  await apply.click();
  const retained=await report('applied.json');
  assert.deepEqual(retained,{smoothing:0.4,policy:'release',morph:'{:beats 4/3}',window:'{:bars 3}',exactRatio:true,sameMorph:true,sameShape:true});
  await expectLabel(morph,'4/3 beats');
  await card.screenshot({path:join(RECEIPT,'02-smoothing-applied.png')});
  await morph.selectOption('bars-2'); await apply.click();
  const changed=await report('preset.json'); assert.deepEqual(changed,{morph:'{:bars 2}',window:'{:bars 3}',policy:'release'});
  await expectLabel(morph,'2 bars'); await card.screenshot({path:join(RECEIPT,'03-duration-edited.png')});
  await writeFile(join(CONTROL,'near-unit'),'');
  await report('near-unit.json');
  const nearUnit='9007199254740993/9007199254740992 beats';
  await morph.locator('option:checked').filter({hasText:nearUnit}).waitFor({state:'attached'});
  assert.equal(await label(morph),nearUnit);
  await morph.selectOption('bars-2'); await morph.selectOption('current');
  await smoothing.press('ArrowRight'); assert.equal(await smoothing.inputValue(),'0.45');
  await writeFile(join(CONTROL,'replace-morph'),'');
  await report('replace-morph.json');
  await page.waitForFunction(()=>[...document.querySelectorAll('[data-lfo-id="wash"] select')].some(x=>x.value==='bars-4'));
  assert.equal(await label(morph),'4 bars');assert.equal(await smoothing.inputValue(),'0.45');
  await apply.click();
  const followed=await report('followed.json');
  assert.deepEqual(followed,{morph:'{:bars 4}',window:'{:bars 3}',smoothing:0.45});
  assert.deepEqual(errors,[]); assert.equal(requests.length,3);
  const result={retained,changed,nearUnit,followed,requests,browser:await browser.version(),errors};
  await writeFile(join(RECEIPT,'replay.json'),JSON.stringify(result,null,2));console.log(JSON.stringify(result));
} finally {await browser.close(); await writeFile(join(CONTROL,'stop'),'');}
