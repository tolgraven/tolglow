import assert from 'node:assert/strict';
import {join} from 'node:path';
import {chromium} from 'playwright-core';
const [origin,directory] = process.argv.slice(2);
const browser = await chromium.launch({executablePath:'/usr/bin/chromium',args:['--disable-dev-shm-usage']});
try {
  const page = await browser.newPage({viewport:{width:1200,height:800}});
  let frames = 0;
  page.on('websocket', ws => ws.on('framereceived', () => frames++));
  await page.goto(origin + '/perform');
  await page.locator('#cue-grid [data-cue-id="ice"]:enabled').waitFor();
  const card = page.getByRole('listitem', {name:'Staged Ice'});
  assert.equal(await card.count(),0);
  const reads = [];
  page.on('request', req => { if (new URL(req.url()).pathname === '/api/state') reads.push(req.method()) });
  const firstFrame = frames;
  async function command(source) {
    const status = await page.evaluate(async source => {
      const r = await fetch('/api/repl/eval',{method:'POST',headers:{'Content-Type':'application/json',Accept:'application/json'},
        body:JSON.stringify({source,'request-id':crypto.randomUUID(),'session-id':'stage-from-repl'})});
      const events = (await r.text()).split('\n').filter(l=>l.startsWith('data: '));
      return events.length ? JSON.parse(events.at(-1).slice(6)).status : r.status;
    },source);
    assert.equal(status,'completed');
  }
  const session = await page.context().newCDPSession(page);
  const framesOnScreen = [];
  session.on('Page.screencastFrame', event => {
    framesOnScreen.push({data:event.data, timestamp:event.metadata.timestamp});
    session.send('Page.screencastFrameAck',{sessionId:event.sessionId}).catch(()=>{});
  });
  await session.send('Page.startScreencast',{format:'jpeg',quality:82,maxWidth:1024,maxHeight:700,everyNthFrame:2});
  await command('@(tolglow.show/submit! runtime :command {:op :cue-stage/open :cue-id :ice :stage-id "open-page"})');
  await card.waitFor();
  await card.evaluate(node=>node.scrollIntoView({block:'center',behavior:'instant'}));
  await command('@(tolglow.show/submit! runtime :command {:op :cue-stage/edit :stage-id "open-page" :param :level :value 0.42} {:operator-id "repl/qa"})');
  await card.locator('output').filter({hasText:'0.42'}).waitFor();
  await card.screenshot({path:join(directory,'push-to-open-page.png')});
  await card.getByRole('button',{name:'Cancel',exact:true}).click();
  await card.waitFor({state:'detached'});
  await page.screenshot({path:join(directory,'after-cancel.png')});
  await session.send('Page.stopScreencast');
  const {writeFile, mkdir} = await import('node:fs/promises');
  const target = join(directory, 'open-page-capture');
  await mkdir(target,{recursive:true});
  const index=[];
  for (const [n, frame] of framesOnScreen.entries()) {
    const file=String(n).padStart(4,'0')+'.jpg';
    await writeFile(join(target,file),Buffer.from(frame.data,'base64'));
    index.push({file,time:frame.timestamp});
  }
  await writeFile(join(target,'timestamps.json'),JSON.stringify(index));
  assert.deepEqual(reads,[]);
  assert.ok(frames > firstFrame);
  console.log(JSON.stringify({alreadyOpen:true,editedLevel:0.42,cancelled:true,apiStateReads:reads.length,receivedSocketFrames:frames-firstFrame}));
} finally { await browser.close() }
