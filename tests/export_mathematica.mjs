// Development check, part 1: write everything the "copy as Mathematica" buttons can produce, summed per target,
// as one Mathematica association.   node tests/export_mathematica.mjs out.m
// Part 2 (tests/roundtrip.wls) compares it numerically with the original beta functions.
import { readFileSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { entryMathematica } from '../src/notation.js';

const here = path.dirname(fileURLToPath(import.meta.url));
const data = JSON.parse(readFileSync(path.join(here, '../data/adm.json'), 'utf8'));
const out = process.argv[2] || path.join(here, 'export.m');
const byTarget = new Map(data.ops.map((o) => [o.id, []]));
let n = 0;
for (const [key, e] of Object.entries(data.entries)) {
  const [src, tgt] = key.split('>');
  for (const L of [1, 2]) if (e[L] && e[L].length) { byTarget.get(tgt).push('(' + entryMathematica(e[L], src, L) + ')'); n += e[L].length; }
}
const body = [...byTarget].map(([t, parts]) => `"${t}" -> (${parts.join(' +\n') || '0'})`).join(',\n');
writeFileSync(out, `<|\n${body}\n|>\n`);
console.log(`wrote ${out}: ${n} terms for ${byTarget.size} targets`);
