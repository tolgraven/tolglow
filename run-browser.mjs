import {readFile} from 'node:fs/promises';
const [profile, shaderFile, validationFile] = process.argv.slice(2);
const sleep = ms => new Promise(resolve => setTimeout(resolve, ms));
const deadline = Date.now() + 15_000;
let page;
while (!page && Date.now() < deadline) {
  try {
    const port = (await readFile(profile + '/DevToolsActivePort', 'utf8')).split('\n')[0];
    const response = await fetch('http://127.0.0.1:' + port + '/json/list', {signal: AbortSignal.timeout(1000)});
    page = (await response.json()).find(target => target.type === 'page');
  } catch {
    await sleep(125);
  }
}
if (!page) throw new Error('Chromium did not expose a local debug target');
const json = await readFile(shaderFile, 'utf8');
const validation = await readFile(validationFile, 'utf8');
const expression = `(() => {
  document.body.innerHTML = '<canvas width="1" height="1"></canvas><pre></pre><script type="application/json" id="shipping-cases"><' + '/script>';
  document.querySelector('#shipping-cases').textContent = ${JSON.stringify(json)};
  ${validation}
  return JSON.parse(document.querySelector('pre').textContent);
})()`;
const socket = new WebSocket(page.webSocketDebuggerUrl);
const results = await new Promise((resolve, reject) => {
  const expire = setTimeout(() => reject(new Error('Local WebGL2 evaluation timed out')), 12000);
  socket.onopen = () => socket.send(JSON.stringify({id: 1, method: 'Runtime.evaluate', params: {expression, returnByValue: true}}));
  socket.onerror = event => reject(event.error || new Error('CDP socket error'));
  socket.onmessage = ({data}) => {
    const message = JSON.parse(data);
    if (message.id !== 1) return;
    clearTimeout(expire);
    if (message.error || message.result.exceptionDetails) reject(new Error(JSON.stringify(message)));
    else resolve(message.result.result.value);
  };
}).finally(() => socket.close());
console.log(JSON.stringify(results, null, 2));
if (!results.renderer || results.results.length !== 32 ||
    results.results.some(result => result.error || result.glError !== 0)) {
  process.exitCode = 1;
}
