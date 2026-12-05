// Development helper: open the built file in headless Chrome, run a few actions, take screenshots.
//   node tests/shot.mjs out.png ['#cone/cuH'] [width] [height] ['js to evaluate'] [wait ms]
import puppeteer from 'puppeteer-core';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const [out = 'shot.png', hash = '', w = '1600', h = '950', script = '', wait = '1800'] = process.argv.slice(2);
const file = 'file://' + path.join(here, '../dist/SMEFT-ADM-Atlas.html') + hash;

const browser = await puppeteer.launch({
  executablePath: process.env.CHROME || '/usr/bin/google-chrome', headless: 'new',
  args: ['--no-sandbox', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist', '--hide-scrollbars'],
});
const page = await browser.newPage();
await page.setViewport({ width: +w, height: +h, deviceScaleFactor: 1 });
const errors = [];
page.on('console', (m) => { if (m.type() === 'error' || m.type() === 'warning') errors.push(m.type() + ': ' + m.text()); });
page.on('pageerror', (e) => errors.push('pageerror: ' + e.message));
await page.goto(file);
await page.waitForFunction('document.body.classList.contains("ready") || document.querySelector("#boot-status.err")', { timeout: 30000 });
await page.evaluate('window.atlas && (window.atlas.stage.controls.autoRotate = false)');
if (script) { const r = await page.evaluate(script); if (r !== undefined) console.log('result:', JSON.stringify(r)); }
await new Promise((r) => setTimeout(r, +wait));
await page.screenshot({ path: out });
if (errors.length) console.log(errors.slice(0, 12).join('\n'));
await browser.close();
