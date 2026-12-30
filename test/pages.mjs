// Checks the web pages in headless Chrome, and saves screenshots.
//   node test/pages.mjs server <outdir>   needs the server running on port 8000
//   node test/pages.mjs phone <outdir>    needs android/build/assets served on port 8011
import { spawn } from 'child_process';
import fs from 'fs';
import path from 'path';

const [mode, dir] = process.argv.slice(2);
const out = path.resolve(dir);
const port = mode === 'phone' ? 9335 : 9333;
const sleep = ms => new Promise(r => setTimeout(r, ms));
fs.mkdirSync(out, { recursive: true });
const chrome = spawn('/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
  ['--headless=new', '--use-angle=metal', '--no-first-run', `--user-data-dir=${out}/profile`,
   `--remote-debugging-port=${port}`, '--window-size=900,600', 'about:blank'], { stdio: 'ignore' });
let failures = 0;
const fail = (...m) => { failures++; console.log('FAIL', ...m); };

async function browser(method, params) {
  const { webSocketDebuggerUrl } = await (await fetch(`http://127.0.0.1:${port}/json/version`)).json();
  const ws = new WebSocket(webSocketDebuggerUrl);
  await new Promise(r => { ws.onopen = r; });
  const reply = new Promise(r => { ws.onmessage = e => r(JSON.parse(e.data).result); });
  ws.send(JSON.stringify({ id: 1, method, params }));
  const result = await reply;
  ws.close();
  return result;
}

async function open(url, setup = async () => {}) {
  // A window each, since Chrome stops animating tabs that are not in front.
  const { targetId } = await browser('Target.createTarget', { url: 'about:blank', newWindow: true });
  const ws = new WebSocket(`ws://127.0.0.1:${port}/devtools/page/${targetId}`);
  await new Promise(r => { ws.onopen = r; });
  let id = 0;
  const pending = {}, errors = [];
  ws.onmessage = e => {
    const m = JSON.parse(e.data);
    if (m.id) pending[m.id](m.result);
    else if (m.method === 'Runtime.exceptionThrown') errors.push(m.params.exceptionDetails.exception?.description ?? 'exception');
    else if (m.method === 'Runtime.consoleAPICalled' && m.params.type === 'error') errors.push(m.params.args.map(a => a.value ?? a.description).join(' '));
  };
  const send = (method, params = {}) => new Promise(r => { pending[++id] = r; ws.send(JSON.stringify({ id, method, params })); });
  await send('Runtime.enable');
  await send('Page.enable');
  await setup(send);
  await send('Page.navigate', { url });
  return {
    errors, send,
    run: async expression => (await send('Runtime.evaluate', { expression, awaitPromise: true, returnByValue: true })).result?.value,
    shot: async name => fs.writeFileSync(`${out}/${name}.png`, Buffer.from((await send('Page.captureScreenshot', { format: 'png' })).data, 'base64')),
    close: async () => { ws.close(); await browser('Target.closeTarget', { targetId }); },
  };
}

async function server() {
  const source = fs.readFileSync(new URL('../src/Routes.hs', import.meta.url), 'utf8');
  const names = [...source.split('\nroutes =')[1].matchAll(/^  [[,] \("([^"]*)"/gm)].map(m => m[1]);
  const queue = [...names, 'winky', 'vlad'];
  const total = queue.length;
  const routes = async () => {
    while (queue.length) {
      const name = queue.shift();
      const page = await open('http://localhost:8000/' + name);
      await sleep(1200);
      if (!await page.run(`document.querySelector('canvas')?.width > 300`)) fail(name, 'nothing drawn');
      if (page.errors.length) fail(name, page.errors[0]);
      await page.shot('route-' + (name || 'root'));
      await page.close();
    }
  };
  const infinity = async () => {
    const page = await open('http://localhost:8000/infinity.html');
    let t = 0;
    for (const at of [2, 4.5, 6.2, 8, 10, 13.2, 15, 20]) {
      await sleep((at - t) * 1000); t = at;
      await page.shot('infinity-' + String(at * 10).padStart(3, '0'));
    }
    if (page.errors.length) fail('infinity', page.errors[0]);
  };
  await Promise.all([infinity(), routes(), routes(), routes()]);
  console.log('checked', total, 'routes and infinity');
}

async function phone() {
  const page = await open('http://127.0.0.1:8011/index.html', async send => {
    await send('Emulation.setDeviceMetricsOverride', { width: 390, height: 844, deviceScaleFactor: 2, mobile: true });
    await send('Emulation.setTouchEmulationEnabled', { enabled: true });
  });
  await sleep(2500);
  await page.shot('00-infinity');
  const choose = name => page.run(`(() => { const s = document.getElementById('route'); s.value = ${JSON.stringify(name)}; s.onchange(); })()`);
  const current = () => page.run(`document.getElementById('route').value`);
  const drag = async (x0, x1) => {
    const touch = (type, x) => page.send('Input.dispatchTouchEvent', { type, touchPoints: type === 'touchEnd' ? [] : [{ x, y: 400 }] });
    await touch('touchStart', x0);
    for (let i = 1; i <= 5; i++) await touch('touchMove', x0 + (x1 - x0) * i / 5);
    await touch('touchEnd');
    await sleep(900);
  };
  const names = JSON.parse(await page.run(`JSON.stringify([...document.querySelectorAll('option')].map(o => o.value))`));
  for (const name of names) {
    const before = page.errors.length;
    await choose(name);
    await sleep(450);
    const state = await page.run(`document.querySelectorAll('canvas').length + '|' + document.getElementById('message').textContent`);
    if (state !== '1|' || page.errors.length > before) fail(name, state, page.errors[before]);
    await page.shot('route-' + (name || 'root'));
  }
  const expect = async (what, name) => { const c = await current(); if (c !== name) fail(what, 'got', c); };
  await choose('c'); await sleep(600);
  await drag(300, 80); await expect('swipe left', 'lcd');
  await drag(80, 300); await expect('swipe right', 'c');
  await choose('potd'); await sleep(600);
  await drag(195, 280); await expect('drag as mouse', 'potd');
  await page.shot('potd-dragged');
  await choose('infinity'); await sleep(9000);
  await page.shot('99-infinity');
  if (page.errors.length) fail('errors', page.errors[0]);
  console.log('checked', names.length, 'routes and gestures');
}

try {
  for (let i = 0; i < 60; i++) {
    try { await fetch(`http://127.0.0.1:${port}/json/version`); break; } catch { await sleep(250); }
  }
  await { server, phone }[mode]();
} finally {
  chrome.kill();
}
process.exit(failures ? 1 : 0);
