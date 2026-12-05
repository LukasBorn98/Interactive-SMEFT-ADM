// End-to-end smoke test of the built single file in headless Chrome (opened from file://, offline).
//   node tests/smoke.mjs [--shots dir]
import puppeteer from 'puppeteer-core';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { existsSync, mkdirSync } from 'node:fs';

const here = path.dirname(fileURLToPath(import.meta.url));
const file = 'file://' + path.join(here, '../dist/SMEFT-ADM-Atlas.html');
const si = process.argv.indexOf('--shots');
const shots = si > 0 ? process.argv[si + 1] : null;
if (shots && !existsSync(shots)) mkdirSync(shots, { recursive: true });

const chrome = process.env.CHROME || ['/usr/bin/google-chrome', '/usr/bin/chromium', '/usr/bin/chromium-browser'].find(existsSync);
const browser = await puppeteer.launch({
  executablePath: chrome, headless: 'new',
  args: ['--no-sandbox', '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist', '--hide-scrollbars'],
});
const page = await browser.newPage();
await page.setViewport({ width: 1600, height: 950 });
// the file must work offline: fail on any network request
await page.setRequestInterception(true);
const external = [];
page.on('request', (r) => { const u = r.url(); if (u.startsWith('file://') || u.startsWith('data:') || u.startsWith('blob:')) r.continue(); else { external.push(u); r.abort(); } });
const errors = [];
page.on('console', (m) => { if (m.type() === 'error') errors.push(m.text()); });
page.on('pageerror', (e) => errors.push('pageerror: ' + e.message));

let failed = 0, n = 0;
const check = (name, ok, info = '') => { n++; if (!ok) failed++; console.log(`${ok ? 'ok  ' : 'FAIL'} ${name}${info ? '  (' + info + ')' : ''}`); };
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const ev = (f, ...a) => page.evaluate(f, ...a);
const shot = async (name) => { if (shots) await page.screenshot({ path: path.join(shots, name + '.png') }); };

await page.goto(file);
await page.waitForFunction('document.body.classList.contains("ready")', { timeout: 30000 });
await ev(() => { window.atlas.stage.controls.autoRotate = false; });
await sleep(1500);

// ---- data ----
const st = await ev(() => { const m = window.atlas.model; return { N: m.N, stats: m.meta.stats, sizes: m.hasSizes, unv: m.rules.map((r) => r.count) }; });
check('59 operators', st.N === 59);
check('edge counts 622 / 2051 / 1429', st.stats.edges_one_loop === 622 && st.stats.edges_total === 2051 && st.stats.edges_two_loop_only === 1429);
check('129 Weinberg-squared terms excluded', st.stats.excluded.weinberg_squared === 129);
check('unverified two-loop entries: 0, 56, 30, 5, 0, 56, 12', JSON.stringify(st.unv) === '[0,56,30,5,0,56,12]', JSON.stringify(st.unv));

// ---- light cone ----
const cone = async () => ev(() => { const c = window.atlas.cone; const live = [...c.nodes.values()].filter((x) => !x.dying); const by = {}; live.forEach((x) => { by[x.ring] = (by[x.ring] || 0) + 1; }); return { by, edges: c.edges.length, ribbons: c.ribbons.count }; });
let c = await cone();
check('C_H: no one-loop target, 3 two-loop targets, 15 + 22 sources', !c.by.u1 && c.by.u2 === 3 && c.by.d1 === 15 && c.by.d2 === 22, JSON.stringify(c.by));
check('ribbons drawn for every edge', c.ribbons === c.edges && c.edges === 40, `${c.ribbons}/${c.edges}`);
await shot('01_cone_cH');

await ev(() => window.atlas.setCenter(window.atlas.model.op.cuH.index));
await sleep(1800);
c = await cone();
check('C_uH: 3 + 17 targets, 30 + 26 sources', c.by.u1 === 3 && c.by.u2 === 17 && c.by.d1 === 30 && c.by.d2 === 26, JSON.stringify(c.by));
check('address follows the state', (await ev(() => location.hash)) === '#cone/cuH');
await shot('02_cone_cuH');

// click a chip -> entry in the panel
const chip = await page.$('#labels-cone .chip[data-key="d1:' + (await ev(() => window.atlas.model.op.cHG.index)) + '"]');
check('chip of C_HG exists in the past cone', !!chip);
await chip.hover(); await sleep(400);
check('tooltip on hover', await ev(() => !document.querySelector('#tip').hidden && /one loop/.test(document.querySelector('#tip').textContent)));
await shot('03_cone_hover');
await chip.click(); await sleep(500);
const panel = await ev(() => document.querySelector('#panel').innerText);
check('entry panel C_HG -> C_uH', /One loop/i.test(panel) && /Two loops/i.test(panel) && /8 terms/.test(panel), panel.slice(0, 80).replace(/\n/g, ' | '));
check('KaTeX rendered without errors', await ev(() => document.querySelectorAll('#panel .katex').length > 10 && !document.querySelector('#panel .katex-error')));
await shot('04_entry');

// copy buttons (clipboard may be unavailable in headless mode: test the generated strings)
const copied = await ev(async () => {
  const out = [];
  window.atlas.copy = (text) => out.push(text);
  document.querySelectorAll('#panel [data-act="copy"]').forEach((b) => b.click());
  return out;
});
check('copy as LaTeX / Mathematica', copied.length === 4 && copied[0].includes('\\frac{1}{16\\pi^2}') && copied[1].includes('Coupling[cHG, {}, 0]') && copied[1].includes('hbar'), String(copied.length));

// unverified banner
await ev(() => { const a = window.atlas, m = a.model; a.setCenter(m.op.cuG.index); a.selectEdge([m.op.cuG.index, m.op.cHGt.index]); });
await sleep(600);
check('warning for an entry that is not cross-checked', await ev(() => /not cross-checked/.test(document.querySelector('#panel .banner.warn')?.textContent || '')));
await shot('05_unverified');

// double-click recentres
await ev(() => { const a = window.atlas; a.setCenter(a.model.op.cH.index); a.selectEdge(null); });
await sleep(1500);
const chip2 = await page.$('#labels-cone .chip.l1');
const key2 = await chip2.evaluate((e) => +e.dataset.key.split(':')[1]);
await chip2.click({ count: 2 }); await sleep(800);
check('double-click puts the operator at the apex', (await ev(() => window.atlas.state.center)) === key2);

// chain mode
await ev(() => { const a = window.atlas; a.setCenter(a.model.op.cHWB.index); a.setMode('chain'); });
await sleep(1800);
c = await cone();
check('chain mode has a second floor', c.by.uc > 0 && c.by.dc > 0, JSON.stringify(c.by));
await shot('06_chain');
await ev(() => window.atlas.setMode('12'));

// coupling lens: pure QCD
const before = await ev(() => { const m = window.atlas.model; let k = 0; for (let i = 0; i < m.N; i++) for (let j = 0; j < m.N; j++) if (i !== j && m.kind(i, j)) k++; return k; });
await page.click('.preset[data-mask="4"]'); await sleep(900);
const after = await ev(() => { const m = window.atlas.model; let k = 0; for (let i = 0; i < m.N; i++) for (let j = 0; j < m.N; j++) if (i !== j && m.kind(i, j)) k++; return k; });
check('coupling lens removes entries (all -> QCD only)', before === 2051 && after > 0 && after < before, `${before} -> ${after}`);
await shot('07_lens_qcd');
await page.click('.preset[data-mask="127"]');

// search
await page.keyboard.press('/');
await page.keyboard.type('HGt');
await sleep(200);
await page.keyboard.press('Enter'); await sleep(600);
check('search "HGt" selects C_HG~', (await ev(() => window.atlas.model.ops[window.atlas.state.center].id)) === 'cHGt');

// ---- matrix ----
await page.keyboard.press('2'); await sleep(2200);
const mx = await ev(() => { const m = window.atlas.matrix; let nz = 0; for (const h of m.hT) if (h > 0) nz++; return { visible: m.group.visible, nz }; });
check('matrix view: one tower per entry (2110)', mx.visible && mx.nz === 2110, String(mx.nz));
await shot('08_matrix');
for (const [layer, expect] of [['1', 681], ['2', 2110]]) {
  await ev((l) => window.atlas.setLayer(l), layer); await sleep(300);
  const nz = await ev(() => { let k = 0; for (const h of window.atlas.matrix.hT) if (h > 0) k++; return k; });
  check(`matrix layer ${layer}: ${expect} towers`, nz === expect, String(nz));
}
await ev(() => window.atlas.setLayer('sq')); await sleep(1500);
await shot('09_matrix_sq');
// hover and click a tower through the canvas
await ev(() => window.atlas.setLayer('both')); await sleep(1200);
const pt = await ev(() => { const a = window.atlas, m = a.matrix, o = {}; const s = a.model.op.cHG.index, t = a.model.op.cuH.index; a.stage.project(new a.matrix.mesh.position.constructor(m.X[s], m.h[s * m.N + t], m.X[t]), o); return o; });
await page.mouse.move(pt.x, pt.y); await sleep(300);
check('matrix hover shows the pair', await ev(() => /one loop/.test(document.querySelector('#tip').textContent)), await ev(() => document.querySelector('#tip').textContent.slice(0, 40)));
await page.mouse.down(); await page.mouse.up(); await sleep(500);
const sel = await ev(() => { const a = window.atlas; return a.state.edge && a.state.edge.map((i) => a.model.ops[i].id).join('>'); });
check('matrix click selects the entry', sel === 'cHG>cuH', String(sel));
await shot('10_matrix_entry');

// ---- routing ----
await page.goBack(); await sleep(600);
check('browser back restores the previous state', await ev(() => !!window.atlas.state));
await page.goto(file + '#cone/cHq1/cHq2>cHq1?mode=1');
await page.reload();
await page.waitForFunction('document.body.classList.contains("ready")');
await sleep(800);
const rs = await ev(() => { const a = window.atlas; return [a.model.ops[a.state.center].id, a.state.mode, a.state.edge && a.state.edge.length]; });
check('deep link #cone/cHq1/cHq2>cHq1?mode=1', rs[0] === 'cHq1' && rs[1] === '1' && rs[2] === 2, JSON.stringify(rs));

// help
await page.keyboard.press('?'); await sleep(300);
check('help dialog', await ev(() => !document.querySelector('#help').hidden && document.querySelector('#help').innerText.length > 1500));
await shot('11_help');
await page.keyboard.press('Escape');

check('no network requests (works offline)', external.length === 0, external.slice(0, 2).join(' '));
check('no console errors', errors.length === 0, errors.slice(0, 3).join(' | '));
await browser.close();
console.log(`\n${n - failed}/${n} checks passed`);
process.exit(failed ? 1 : 0);
