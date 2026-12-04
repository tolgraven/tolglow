const {chromium}=require('playwright-core');
const fs=require('node:fs'), assert=require('node:assert/strict');
const [origin,out]=process.argv.slice(2);
const sleep=ms=>new Promise(r=>setTimeout(r,ms));
(async()=>{
  fs.mkdirSync(out,{recursive:true});
  const browser=await chromium.launch({executablePath:'/usr/bin/chromium',args:['--no-sandbox','--disable-dev-shm-usage']});
  try {
    const page=await browser.newPage({viewport:{width:920,height:720},hasTouch:true,reducedMotion:'reduce'});
    const posts=[], reports=[], errors=[];
    let offline=false, current;
    page.on('pageerror',e=>errors.push(e.message));
    page.on('request',r=>{if(r.method()==='POST' && new URL(r.url()).pathname==='/api/command')posts.push(r.postData())});
    await page.routeWebSocket(/\/api\/state\/stream/, ws=>{
      if (offline){ws.close({code:1001,reason:'offline'});return}
      current={ws,server:ws.connectToServer()};
    });
    await page.goto(origin+'/perform',{waitUntil:'domcontentloaded'});
    const panel=page.locator('#timeline-panel'), lanes=panel.locator('.timeline-lanes'), zoom=panel.locator('.timeline-zoom');
    await panel.scrollIntoViewIfNeeded();
    const bars=async n=>page.waitForFunction(n=>document.querySelector('.timeline-zoom')?.textContent==='±'+n+' bars',n);
    async function capture(name){await panel.screenshot({path:out+'/'+name+'.png',timeout:12000})}
    async function dispatch(type,value=0,ctrl=true){
      return lanes.evaluate((node,{type,value,ctrl})=>{
        let event=type==='wheel'?new WheelEvent(type,{ctrlKey:ctrl,deltaY:value,bubbles:true,cancelable:true}):new Event(type,{bubbles:true,cancelable:true});
        if(type.startsWith('gesture')) Object.defineProperty(event,'scale',{value});
        if(type.startsWith('touch')) Object.defineProperty(event,'touches',{value:value===0?[]:[{target:node,clientX:10,clientY:10},{target:node,clientX:10+value,clientY:10}]});
        node.dispatchEvent(event);return event.defaultPrevented;
      },{type,value,ctrl});
    }
    async function record(label,events){
      const cancel=[]; for(const args of events)cancel.push(await dispatch(...args));
      reports.push({label,cancel}); console.log(label,cancel); return cancel;
    }
    await bars(8);
    await page.waitForFunction(()=>document.querySelector('[aria-label="Zoom in: show fewer bars"]')?.getAttribute('aria-disabled')==='false');
    await record('ordinary scroll',[['wheel',-70,false]]);
    await record('connected trackpad',[['wheel',-70]]);
    await bars(4); await capture('01-connected');
    await record('begin pinch while connected',[['gesturestart',1]]);
    offline=true;current.ws.close({code:1001,reason:'offline'});current.server.close({code:1001,reason:'offline'});
    await panel.getByRole('status').filter({hasText:'Showing the previous sample'}).waitFor();
    const before=posts.length;
    await record('disconnected continuation',[['gesturechange',2],['gestureend',2]]);
    await record('disconnected wheel',[['wheel',-70]]);
    await record('disconnected Safari events',[['gesturestart',1],['gesturechange',2],['gestureend',2]]);
    await record('disconnected touch',[['touchstart',30],['touchmove',60],['touchend',0]]);
    await capture('02-disconnected');
    await record('gesture started offline',[['gesturestart',1]]);
    assert.equal(posts.length,before);
    offline=false;
    await page.waitForFunction(()=>document.querySelector('[aria-label="Zoom in: show fewer bars"]')?.getAttribute('aria-disabled')==='false',null,{timeout:20000});
    await record('old gesture after reconnect',[['gesturechange',1.1],['gestureend',1.1]]);
    await record('new touch after reconnect',[['touchstart',32],['touchmove',64],['touchend',0]]);
    await bars(2);await capture('03-reconnected');
    await record('fresh Safari pinch',[['gesturestart',1],['gesturechange',0.5],['gestureend',0.5]]);
    await bars(4);await sleep(350);
    fs.writeFileSync(out+'/receipt.json',JSON.stringify({reports,posts,errors,final:await zoom.innerText()},null,2));
    assert.equal(posts.length,3);assert.deepEqual(errors,[]);
    console.log(reports);
  } finally {await browser.close()}
})().catch(e=>{console.error(e);process.exitCode=1});
