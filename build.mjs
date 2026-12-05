// Builds the single-file deliverable  dist/SMEFT-ADM-Atlas.html
//   node build.mjs            (needs data/adm.json, see build_data.py)
// Everything is inlined: code (three.js, KaTeX, the app), fonts, styles and the data.
import { build } from 'esbuild';
import { readFileSync, writeFileSync, mkdirSync, existsSync } from 'node:fs';
import { gzipSync } from 'node:zlib';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const p = (...a) => path.join(here, ...a);
const read = (f) => readFileSync(p(f), 'utf8');
const b64 = (f) => readFileSync(p(f)).toString('base64');

if (!existsSync(p('data/adm.json'))) { console.error('data/adm.json is missing: run  python3 build_data.py  first'); process.exit(1); }

// ---- code ----
const result = await build({
  entryPoints: [p('src/main.js')], bundle: true, minify: true, format: 'iife', target: ['es2020'], write: false, legalComments: 'none',
  logLevel: 'warning',
});
const js = result.outputFiles[0].text.replace(/<\/script/gi, '<\\/script');

// ---- styles and fonts ----
const KATEX_FONTS = ['KaTeX_Main-Regular', 'KaTeX_Main-Bold', 'KaTeX_Main-Italic', 'KaTeX_Math-Italic', 'KaTeX_Math-BoldItalic', 'KaTeX_AMS-Regular',
  'KaTeX_Size1-Regular', 'KaTeX_Size2-Regular', 'KaTeX_Size3-Regular', 'KaTeX_Size4-Regular'];
let katexCss = read('node_modules/katex/dist/katex.min.css');
katexCss = katexCss.replace(/@font-face\{[^}]*\}/g, (block) => {
  const m = block.match(/url\(fonts\/([A-Za-z0-9_-]+)\.woff2\)/);
  if (!m || !KATEX_FONTS.includes(m[1])) return '';
  return block.replace(/src:[^;}]*/, `src:url(data:font/woff2;base64,${b64(`node_modules/katex/dist/fonts/${m[1]}.woff2`)}) format("woff2")`);
});
const interDir = 'node_modules/@fontsource-variable/inter';
const interCss = read(`${interDir}/index.css`);
let inter = '';
for (const subset of ['latin', 'greek']) {
  const re = new RegExp(`@font-face\\s*\\{[^}]*inter-${subset}-wght-normal\\.woff2[^}]*\\}`);
  const block = interCss.match(re);
  if (!block) throw new Error('Inter subset not found: ' + subset);
  inter += block[0].replace(/src:[^;}]*/, `src:url(data:font/woff2;base64,${b64(`${interDir}/files/inter-${subset}-wght-normal.woff2`)}) format("woff2-variations")`) + '\n';
}
const css = inter + katexCss + '\n' + read('src/style.css');

// ---- data ----
const data = gzipSync(readFileSync(p('data/adm.json')), { level: 9 }).toString('base64');

// ---- page ----
const notice = `<!--
  SMEFT ADM Atlas: interactive atlas of the one- and two-loop anomalous dimension matrix of the dimension-six SMEFT.
  Data: L. Born, J. Fuentes-Martin, A. E. Thomsen, "Next-to-Leading Order Running in the SMEFT", arXiv:2601.19974.
  This file is self-contained and works offline. Source: https://github.com/LukasBorn98/Interactive-SMEFT-ADM
  Bundled third-party software: three.js (MIT, (c) three.js authors), KaTeX (MIT, (c) Khan Academy and contributors),
  Inter typeface (SIL Open Font License 1.1, (c) The Inter Project Authors).
-->`;
let html = read('src/index.html');
const put = (tag, content) => { if (!html.includes(tag)) throw new Error('missing ' + tag); html = html.replace(tag, () => content); };
put('/*__CSS__*/', css);
put('/*__DATA__*/', data);
put('/*__JS__*/', js);
html = html.replace('<!doctype html>', () => '<!doctype html>\n' + notice);

mkdirSync(p('dist'), { recursive: true });
const out = p('dist/SMEFT-ADM-Atlas.html');
writeFileSync(out, html);
const kb = (s) => (Buffer.byteLength(s) / 1024).toFixed(0) + ' kB';
console.log(`wrote ${path.relative(process.cwd(), out)}: ${kb(html)}  (code ${kb(js)}, styles+fonts ${kb(css)}, data ${kb(data)})`);
