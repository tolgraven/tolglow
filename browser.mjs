import assert from 'node:assert/strict';
import {gzipSync} from 'node:zlib';
import {createHash} from 'node:crypto';
import {writeFile,readFile,rename} from 'node:fs/promises';
import {chromium} from 'playwright-core';
const [origin, out, control] = process.argv.slice(2);
const browser = await chromium.launch({executablePath:'/usr/bin/chromium', args:['--disable-dev-shm-usage']});
const errors = [], receipt = [];
const asset=await fetch(origin+'/studio/js/main.js');
assert.equal(asset.status,200);
const bytes=Buffer.from(await asset.arrayBuffer());
await writeFile(out+'/main.js.gz',gzipSync(bytes));
await writeFile(out+'/bundle-sha256.txt',createHash('sha256').update(bytes).digest('hex')+'\n');
try {
 const page = await browser.newPage({viewport:{width:390,height:844},hasTouch:true,isMobile:true});
 page.on('pageerror', e => errors.push(e.message));
 await page.goto(origin+'/perform', {waitUntil:'domcontentloaded'});
 const panel=page.locator('#timeline-panel');
 const lanes=panel.locator('.timeline-lanes');
 await lanes.scrollIntoViewIfNeeded();
 const cdp=await page.context().newCDPSession(page);
 const {x,y,width,height}=await lanes.boundingBox();
 const cx=x+width/2, cy=y+Math.min(height/2,90);
 async function check(span) {
  await page.waitForFunction(span => {
   const panel=document.querySelector('#timeline-panel');
   const px=Number(panel?.querySelector('.timeline-grid .timeline-layer')?.dataset.ppb);
   return panel?.querySelector('.timeline-zoom')?.textContent==='±'+span+' bars' &&
    Math.abs(panel.querySelector('.timeline-viewport').clientWidth-px*8*span)<1.1;
  },span,{timeout:15000});
  const center=await panel.evaluate(el=>{
   const window=el.querySelector('.timeline-viewport').getBoundingClientRect();
   const now=el.querySelector('.timeline-now').getBoundingClientRect();
   return (now.left+now.right-window.left-window.right)/2;
  });
  assert.ok(Math.abs(center)<=1);
  receipt.push({span,center});
 }
 const touch=(type,d)=>cdp.send('Input.dispatchTouchEvent',{type,touchPoints:d===null?[]:[{x:cx-d,y:cy,id:1},{x:cx+d,y:cy,id:2}]});
 await check(8);
 await panel.screenshot({path:out+'/01-before.png'});
 await touch('touchStart',32);
 for(const d of [36,40,44,48,54,60,64]) await touch('touchMove',d);
 await check(4);
 await panel.screenshot({path:out+'/02-spread.png'});
 for(const d of [60,54,48,42,36,32]) await touch('touchMove',d);
 await check(8);
 await touch('touchEnd',null);
 await touch('touchStart',64);
 for(const d of [60,54,48,42,36,32]) await touch('touchMove',d);
 await check(16);
 await touch('touchCancel',null);
 await panel.screenshot({path:out+'/03-pinch.png'});
 await cdp.send('Input.dispatchMouseEvent',{type:'mouseWheel',x:cx,y:cy,deltaX:0,deltaY:-70,modifiers:2});
 await check(8);
 for(const [id,device,steps,span] of [[1,'push-2',1,4],[2,'push-3',-2,16],[3,'push-2',1,8]]) {
  const name=control+'/turn-000'+id;
  await writeFile(name+'.tmp','{:device :'+device+' :steps '+steps+'}');
  await rename(name+'.tmp',name+'.edn');
  await check(span);
  const event=JSON.parse(await readFile(name+'.json','utf8'));
  assert.equal(event.request.bars,span);
  receipt.push({device,packet:event.packet,owner:event.request});
  await panel.screenshot({path:out+'/0'+(3+id)+'-'+device+'.png'});
 }
 const before=await page.evaluate(()=>window.scrollY);
 await cdp.send('Input.dispatchMouseEvent',{type:'mouseWheel',x:cx,y:cy,deltaX:0,deltaY:90});
 await page.waitForFunction(before=>Math.abs(window.scrollY-before)>1,before);
 await check(8);
 await lanes.scrollIntoViewIfNeeded();
 const bounds=await lanes.boundingBox();
 const dragX=bounds.x+bounds.width*0.68, dragY=bounds.y+Math.min(bounds.height*.6,140);
 const y0=await page.evaluate(()=>window.scrollY);
 await cdp.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[{x:dragX,y:dragY,id:5}]});
 for(let dy=10;dy<=90;dy+=10) await cdp.send('Input.dispatchTouchEvent',{type:'touchMove',touchPoints:[{x:dragX,y:dragY-dy,id:5}]});
 await cdp.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
 await page.waitForFunction(y0=>Math.abs(window.scrollY-y0)>5,y0);
 await check(8);
 assert.deepEqual(errors,[]);
 await writeFile(out+'/pinch.json',JSON.stringify({receipt,errors},null,2));
 console.log(receipt);
} finally {await browser.close();}
