// Debug > DMX output groups each fixture's channels and draws each channel's
// function. Run against the disposable preview host:
//   lein run -m tolglow.qa.studio-browser dmx-channel-map [output-dir]
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin,output]=process.argv.slice(2);
await mkdir(output,{recursive:true});
const browser=await chromium.launch({executablePath:process.env.CHROMIUM_PATH || '/usr/bin/chromium'});

async function launch(ids) {
  const state=await (await fetch(origin+'/api/state',{headers:{accept:'application/json'}})).json();
  for (const id of ids) {
    const response=await fetch(origin+'/api/command',{
      method:'POST',headers:{accept:'application/json','content-type':'application/json'},
      body:JSON.stringify({op:'cue/launch','cue-id':id,'command-id':crypto.randomUUID(),
        'runtime-id':state['runtime-id'],'show-id':state['show-id'],epoch:state.epoch,
        source:{adapter:'web','session-id':'dmx-channel-map-qa'}})
    });
    assert.ok(response.ok);
  }
}

async function check(name,width,height) {
  const page=await browser.newPage({viewport:{width,height},hasTouch:name!=='desktop',deviceScaleFactor:2});
  const errors=[];
  page.on('pageerror',error=>errors.push(error.message));
  try {
    await page.goto(origin+'/debug');
    await page.getByRole('button',{name:'DMX output'}).click();
    await page.getByRole('combobox',{name:'Output universe'}).selectOption('1');
    await page.locator('.debug-channel').first().waitFor();
    assert.equal(await page.locator('.debug-channel').count(),64);
    // Beam 1 is 12 channels from address 1: one full row, then 4 on the next.
    const names=await page.locator('.debug-fixture-name').allInnerTexts();
    assert.deepEqual(names.slice(0,3),['Beam 1','Beam 1','Beam 2']);
    const first=page.locator('.debug-channel[aria-label^="Channel 1,"]');
    assert.match(await first.getAttribute('aria-label'),/Beam 1 · Dimmer$/);
    assert.equal(await first.getAttribute('data-kind'),'intensity');
    assert.equal(await page.locator('.debug-channel[aria-label^="Channel 2,"]').getAttribute('data-kind'),'emitter');
    assert.equal(await page.locator('.debug-channel[aria-label^="Channel 7,"]').getAttribute('data-part'),'fine');
    assert.equal(await page.locator('.debug-channel[aria-label^="Channel 8,"]').getAttribute('data-axis'),'y');
    assert.equal(await page.locator('.debug-channel[aria-label^="Channel 12,"]').getAttribute('data-kind'),'strobe');
    // A fixture run and its channels share columns and the channel sits inside the backdrop.
    const inside=await page.evaluate(()=>{
      const box=document.querySelector('.debug-fixture').getBoundingClientRect();
      return [...document.querySelectorAll('.debug-channel')].slice(0,8).every(cell=>{
        const r=cell.getBoundingClientRect();
        return r.left>=box.left-1 && r.right<=box.right+1 && r.bottom<=box.bottom+1 && r.top>=box.top;
      });
    });
    assert.ok(inside,'first row of channels sits inside the Beam 1 backdrop');
    // Bank picker names the fixtures that start in each bank.
    assert.match(await page.locator('select[aria-label="Channel bank"] option').nth(1).innerText(),/^65–128: Beam 7, Beam 8, Wash 7ch/);
    await page.screenshot({path:join(output,name+'-bank-1.png'),fullPage:true});
    await page.getByRole('combobox',{name:'Channel bank'}).selectOption('1');
    await page.locator('.debug-channel[aria-label^="Channel 101,"]').waitFor();
    const uv=page.locator('.debug-channel[aria-label^="Channel 106,"]');
    assert.equal(await uv.getAttribute('data-kind'),'emitter');
    assert.match(await uv.evaluate(el=>getComputedStyle(el).getPropertyValue('--tint').trim()),/^oklch\(/);
    assert.match(await uv.getAttribute('aria-label'),/Wash 7ch · UV$/);
    assert.equal(await page.locator('.debug-channel[aria-label^="Channel 108,"]').getAttribute('data-kind'),'reserved');
    assert.equal(await page.locator('.debug-channel[aria-label^="Channel 109,"]').getAttribute('data-kind'),null);
    await page.screenshot({path:join(output,name+'-bank-2.png'),fullPage:true});
    const right=await page.evaluate(()=>document.querySelector('#view-debug').getBoundingClientRect().right<=innerWidth+1);
    assert.ok(right,'Debug view fits the viewport');
    assert.deepEqual(errors,[]);
  } finally { await page.close(); }
}

try {
  await launch(['breathe','spot','sweep']);
  for (const [name,w,h] of [['desktop',1360,900],['tablet',834,1112],['phone',390,844]]) await check(name,w,h);
  console.log('DMX output groups fixture channels, names runs, marks fine/reserved channels and draws function kinds on desktop, tablet and phone.');
} finally { await browser.close(); }
