import assert from 'node:assert/strict';
import {readFile,writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {setTimeout as sleep} from 'node:timers/promises';
import {createHash} from 'node:crypto';
import {chromium} from 'playwright-core';

const {CONTROL,CAPTURE_OUTPUT}=process.env;
const clips=[];
const flag=name=>writeFile(join(CONTROL,name),'');
async function report(name) {
  const deadline=Date.now()+(name==='ready.json'?95000:30000);
  while(Date.now()<deadline) {
    try {return JSON.parse(await readFile(join(CONTROL,name),'utf8'));}
    catch(error) {if(error.code!=='ENOENT') throw error;}
    await sleep(60);
  }
  throw Error('Timed out awaiting '+name);
}
const selectValue=(scope,index,value)=>scope.waitForFunction(([index,value])=>
  document.querySelectorAll('[data-lfo-id="wash"] .audio-lfo-form select')[index]?.value===value,[index,value]);
const commandId=body=>{const wire=JSON.parse(body);return wire[wire.indexOf('~:command-id')+1];};
const matchingCommand=response=>/\/api\/command$/.test(response.url())&&response.request().method()==='POST';

await flag('fix-durations');
const baseline=await report('ready.json');
const browser=await chromium.launch({executablePath:'/usr/bin/chromium',args:['--no-sandbox','--disable-dev-shm-usage','--disable-gpu']});
try {
  const page=await browser.newPage({viewport:{width:1260,height:850}});
  page.setDefaultTimeout(15000);
  const errors=[];
  page.on('pageerror',error=>errors.push(String(error)));
  const origin='http://127.0.0.1:'+baseline.port;
  const sha=bytes=>createHash('sha256').update(bytes).digest('hex');
  const bundle=sha(await readFile('resources/studio/js/main.js'));
  assert.equal(bundle,sha(await (await page.request.get(origin+'/studio/js/main.js')).body()));
  let heldProjection=null, flushProjection;
  await page.routeWebSocket(url=>url.pathname==='/api/state/stream',socket=>{
    const server=socket.connectToServer();
    socket.onMessage(message=>server.send(message));
    server.onMessage(message=>{if(heldProjection) heldProjection.push(message);else socket.send(message);});
    flushProjection=()=>{
      const buffered=heldProjection;
      heldProjection=null;
      for (const message of buffered) socket.send(message);
      return buffered.length;
    };
  });
  await page.goto(origin+'/connections',{waitUntil:'domcontentloaded'});
  const card=page.locator('[data-lfo-id="wash"]');
  const selects=card.locator('.audio-lfo-form select');
  const band=selects.nth(0), window=selects.nth(2), morph=selects.nth(3);
  const projected=card.locator('.audio-lfo-band');
  const apply=card.getByRole('button',{name:'Apply',exact:true});
  const alert=page.locator('.audio-lfo-panel [role="alert"]');
  const status=card.locator('p[role="status"]');
  const label=select=>select.locator('option:checked').textContent();
  const capture=async (name,detail={})=>{
    await card.screenshot({path:join(CAPTURE_OUTPUT,name+'.png'),animations:'disabled',timeout:4000});
    clips.push({image:name+'.png',band:await band.inputValue(),ownerBand:await projected.textContent(),
      morph:await label(morph),applyDisabled:await apply.isDisabled(),pending:await status.isVisible(),
      alert:await alert.count()?await alert.textContent():null,...detail});
  };
  await card.waitFor();
  assert.equal(baseline.output,'preview');
  assert.equal(await band.inputValue(),'bass');
  assert.equal(await label(window),'3 bars');
  assert.equal(await label(morph),'4/3 beats');

  let seesRequest;
  const intercepted=new Promise(resolve=>{seesRequest=resolve;});
  await page.route(/\/api\/command$/,route=>seesRequest(route),{times:1});
  await band.selectOption('low-mid');
  await apply.click();
  const first=await intercepted;
  const initialCommand=first.request().postData();
  await status.waitFor();
  assert.equal(await band.inputValue(),'low-mid');
  assert.equal(await apply.isDisabled(),true);
  await first.abort('failed');
  await alert.waitFor();
  assert.match(await alert.textContent(),/has not confirmed/);
  assert.equal(await band.inputValue(),'low-mid');
  assert.equal(await apply.isEnabled(),true);
  const retained={formBand:await band.inputValue(),projection:await projected.textContent(),notice:await alert.textContent(),command:initialCommand};
  await capture('01-connection-loss',{simulation:'intercepted Apply request was aborted before delivery'});
  console.log('transport loss',JSON.stringify(retained));

  let releaseRetry, receivedAtOwner;
  const retryGate=new Promise(resolve=>{releaseRetry=resolve;});
  const ownerResult=new Promise(resolve=>{receivedAtOwner=resolve;});
  await page.route(/\/api\/command$/,async route=>{
    const response=await route.fetch();
    receivedAtOwner({response,command:route.request().postData()});
    await retryGate;
    await route.fulfill({response});
  },{times:1});
  await apply.click();
  const {response,command}=await ownerResult;
  assert.equal(commandId(command),commandId(initialCommand));
  assert.equal(response.status(),200);
  assert.match(await response.text(),/~:accepted/);
  const installed=await report('retry-applied.json');
  assert.equal(installed.band,'low-mid');
  assert.equal(installed.window,'{:bars 3}');
  assert.equal(installed.morph,'{:beats 4/3}');
  await page.waitForFunction(()=>/low-mid/.test(document.querySelector('[data-lfo-id="wash"] .audio-lfo-band')?.textContent));
  await band.selectOption('full');
  await selectValue(page,0,'full');
  assert.equal(await apply.isDisabled(),true);
  await capture('02-projection-first',{simulation:'the real owner HTTP response is held while the new projection has arrived'});
  releaseRetry();
  await status.waitFor({state:'hidden'});
  assert.equal(await apply.isEnabled(),true);
  assert.equal(await band.inputValue(),'full');
  assert.equal(await label(window),'3 bars');
  assert.equal(await label(morph),'4/3 beats');
  const accepted={owner:installed,command,acknowledgement:await response.text(),nextForm:await band.inputValue()};
  await capture('03-newer-edit-retained',{simulation:'the held HTTP response was released'});
  console.log('accepted while editing',JSON.stringify(accepted));

  await page.route(/\/api\/command$/,route=>route.continue({postData:route.request().postData().replace('~:full','~:invalid-band')}),{times:1});
  const refuses=page.waitForResponse(matchingCommand);
  await apply.click();
  const rejected=await refuses;
  assert.equal(rejected.status(),422);
  await alert.waitFor();
  assert.equal(await band.inputValue(),'full');
  assert.match(await rejected.text(),/~:rejected/);
  const refusal={acknowledgement:await rejected.text(),retainedBand:await band.inputValue()};
  await capture('04-owner-refusal',{simulation:'the test changes the submitted band to an invalid value before owner validation'});
  console.log('owner refusal',JSON.stringify(refusal));

  await flag('import-replacement');
  const imported=await report('import-replacement.json');
  await card.getByText('Imported LFO',{exact:true}).waitFor();
  await selectValue(page,0,'mid');
  assert.equal(await alert.count(),0);
  assert.ok(imported.epoch>baseline.epoch);
  assert.equal(imported['runtime-id'],baseline['runtime-id']);

  let releaseOld, capturedOld;
  const oldGate=new Promise(resolve=>{releaseOld=resolve;});
  const oldRequest=new Promise(resolve=>{capturedOld=resolve;});
  await page.route(/\/api\/command$/,async route=>{capturedOld(route.request().postData()); await oldGate; await route.continue();},{times:1});
  await band.selectOption('low-mid');
  await apply.click();
  const lateCommand=await oldRequest;
  await flag('import-original');
  const reset=await report('import-original.json');
  await card.getByText('Original LFO',{exact:true}).waitFor();
  const lateResponse=page.waitForResponse(matchingCommand);
  releaseOld();
  const stale=await lateResponse;
  assert.equal(stale.status(),422);
  assert.match(await stale.text(),/~:stale-epoch/);
  await page.evaluate(()=>new Promise(done=>requestAnimationFrame(()=>requestAnimationFrame(done))));
  assert.equal(await band.inputValue(),'bass');
  assert.equal(await alert.count(),0);
  const staleReply={command:lateCommand,acknowledgement:await stale.text(),form:await band.inputValue()};
  console.log('reply after switch',JSON.stringify(staleReply));

  await band.selectOption('high');
  await flag('restart-runtime');
  const restarted=await report('restart-runtime.json');
  await card.getByText('Restarted LFO',{exact:true}).waitFor();
  await selectValue(page,0,'sub');
  assert.notEqual(restarted['runtime-id'],reset['runtime-id']);
  await morph.selectOption('bars-2');
  await selectValue(page,3,'bars-2');
  heldProjection=[];
  const explicitResponse=page.waitForResponse(matchingCommand);
  await apply.click();
  const explicitAck=await explicitResponse;
  assert.equal(explicitAck.status(),200);
  assert.match(await explicitAck.text(),/~:accepted/);
  const explicitDuration=await report('morph-applied.json');
  await page.evaluate(()=>new Promise(done=>requestAnimationFrame(()=>requestAnimationFrame(done))));
  const previousPeriod=morph.locator('option[value="current"]');
  assert.equal(await previousPeriod.textContent(),'4/3 beats');
  assert.equal(await apply.isDisabled(),true);
  await status.waitFor();
  await capture('05-acknowledgement-first',{simulation:'the real owner WebSocket projection is held',projectedMorph:'4/3 beats'});
  const releasedProjections=flushProjection();
  assert.ok(releasedProjections>0);
  assert.equal(explicitDuration.morph,'{:bars 2}');
  assert.equal(explicitDuration.window,'{:bars 3}');
  assert.equal(await label(morph),'2 bars');
  await status.waitFor({state:'hidden'});

  assert.equal(await previousPeriod.count(),0);
  assert.equal(await apply.isEnabled(),true);
  await capture('06-projection-confirmed',{simulation:'the held WebSocket message was released',releasedProjections});

  let lostReceiptAtOwner;
  const committedBeforeLost=new Promise(resolve=>{lostReceiptAtOwner=resolve;});
  await page.route(/\/api\/command$/,async route=>{
    const response=await route.fetch();
    lostReceiptAtOwner({status:response.status(),body:await response.text(),command:route.request().postData()});
    await route.abort('failed');
  },{times:1});
  await band.selectOption('bass');
  await apply.click();
  const lost=await committedBeforeLost;
  assert.equal(lost.status,200);
  await alert.waitFor();
  assert.equal(await band.inputValue(),'bass');
  const deduplicated=page.waitForResponse(matchingCommand);
  await apply.click();
  const repeated=await deduplicated;
  assert.equal(repeated.status(),200);
  assert.equal(commandId(repeated.request().postData()),commandId(lost.command));
  assert.equal(await repeated.text(),lost.body);
  await status.waitFor({state:'hidden'});
  assert.equal(await alert.count(),0);
  assert.deepEqual(errors,[]);
  await writeFile(join(CAPTURE_OUTPUT,'capture.json'),JSON.stringify({browser:browser.version(),bundle,
    output:baseline.output,captures:clips,acknowledgementOrders:['projection first','HTTP first'],deduplicated:true,pageErrors:errors},null,2)+'\n');
  console.log(JSON.stringify({browser:browser.version(),bundle,retained,accepted,refusal,imported,staleReply,restarted,explicitDuration,
    repeatedReceipt:await repeated.text(),errors}));
} finally {
  await browser.close();
  await flag('stop');
}
