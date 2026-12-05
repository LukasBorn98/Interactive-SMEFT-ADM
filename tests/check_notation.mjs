// Checks of the notation layer, for every term of every entry:
//  1. the matrix/trace form (analyze) is numerically equal to the original index contraction,
//     for random complex Yukawa matrices and Wilson coefficients;
//  2. every LaTeX string that the app can produce is accepted by KaTeX.
// Run:  node tests/check_notation.mjs
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import path from 'node:path';
import katex from 'katex';
import { analyze, groupEntry, groupTeX, entryLaTeX, termMask, entryMathematica } from '../src/notation.js';

const here = path.dirname(fileURLToPath(import.meta.url));
const data = JSON.parse(readFileSync(path.join(here, '../data/adm.json'), 'utf8'));
const ops = Object.fromEntries(data.ops.map((o) => [o.id, o]));

// --- tiny complex arithmetic ---
let seed = 12345;
const rnd = () => { seed = (seed * 1103515245 + 12345) & 0x7fffffff; return seed / 0x7fffffff - 0.5; };
const cx = () => [rnd(), rnd()];
const mul = (a, b) => [a[0] * b[0] - a[1] * b[1], a[0] * b[1] + a[1] * b[0]];
const conj = (a) => [a[0], -a[1]];
const N = 3;
const tensor = (rank) => { const t = new Map(); return (ix) => { const k = ix.join(','); if (!t.has(k)) t.set(k, cx()); return t.get(k); }; };
const Y = { Yu: tensor(2), Yd: tensor(2), Ye: tensor(2) };
const C = Object.fromEntries(data.ops.map((o) => [o.id, tensor(o.n)]));
const G = { gY: 0.7, gL: 1.3, gs: 0.9, lam: 1.1 };

function* assignments(idx) {
  const n = idx.length;
  const v = new Array(n).fill(0);
  for (;;) {
    yield v;
    let i = 0;
    while (i < n && ++v[i] === N) v[i++] = 0;
    if (i === n) return;
  }
}

function evalRaw(term, src, free) {
  const [, w, facs] = term;
  const all = new Set(w.slice(1));
  for (const f of facs) f.slice(3).forEach((i) => all.add(i));
  const dummies = [...all].filter((i) => !(i in free));
  let sum = [0, 0];
  for (const v of assignments(dummies)) {
    const val = { ...free };
    dummies.forEach((d, k) => { val[d] = v[k]; });
    let p = [1, 0];
    for (const f of facs) {
      const ix = f.slice(3).map((i) => val[i]);
      let x;
      if (f[0] in G) x = [G[f[0]] ** f[1], 0];
      else if (f[0] === 'delta') x = [ix[0] === ix[1] ? 1 : 0, 0];
      else { x = Y[f[0]](ix); if (f[2]) x = conj(x); }
      p = mul(p, x);
    }
    let c = C[src](w.slice(1).map((i) => val[i]));
    if (w[0]) c = conj(c);
    p = mul(p, c);
    sum = [sum[0] + p[0], sum[1] + p[1]];
  }
  return sum;
}

function matElem(m, i, j) {
  const base = m.k === 'Y' ? Y[m.name] : C[m.name];
  switch (m.mode) {
    case '': return base([i, j]);
    case 'T': return base([j, i]);
    case 'conj': return conj(base([i, j]));
    default: return conj(base([j, i]));
  }
}
function chainElem(mats, i, j) {
  // (M1 M2 ... Mn)_{ij}
  let vec = new Array(N).fill(0).map((_, k) => (k === i ? [1, 0] : [0, 0]));
  for (const m of mats) {
    const nxt = new Array(N).fill(0).map(() => [0, 0]);
    for (let a = 0; a < N; a++) for (let b = 0; b < N; b++) {
      const x = mul(vec[a], matElem(m, a, b));
      nxt[b] = [nxt[b][0] + x[0], nxt[b][1] + x[1]];
    }
    vec = nxt;
  }
  return vec[j];
}
function evalStruct(a, free) {
  let pre = [1, 0];
  for (const k of Object.keys(G)) pre = mul(pre, [G[k] ** a.sc[k], 0]);
  for (const tr of a.traces) {
    let t = [0, 0];
    for (let i = 0; i < N; i++) { const x = chainElem(tr, i, i); t = [t[0] + x[0], t[1] + x[1]]; }
    pre = mul(pre, t);
  }
  const all = new Set();
  a.chains.forEach((c) => { all.add(c.a); all.add(c.b); });
  a.deltas.forEach((d) => d.forEach((i) => all.add(i)));
  if (a.wc) a.wc.idx.forEach((i) => all.add(i));
  const dummies = [...all].filter((i) => !(i in free));
  let sum = [0, 0];
  for (const v of assignments(dummies)) {
    const val = { ...free };
    dummies.forEach((d, k) => { val[d] = v[k]; });
    let p = [1, 0];
    for (const c of a.chains) p = mul(p, chainElem(c.mats, val[c.a], val[c.b]));
    for (const d of a.deltas) p = mul(p, [val[d[0]] === val[d[1]] ? 1 : 0, 0]);
    if (a.wc) { let c = C[a.src](a.wc.idx.map((i) => val[i])); if (a.wc.bar) c = conj(c); p = mul(p, c); }
    sum = [sum[0] + p[0], sum[1] + p[1]];
  }
  return mul(pre, sum);
}

const opTeX = (id) => ops[id].tex;
let nTerms = 0, nBad = 0, worst = 0, nTex = 0, nTexBad = 0, nMatrix = 0, nTraces = 0, modes = {};
const t0 = Date.now();
for (const [key, rec] of Object.entries(data.entries)) {
  const [src, tgt] = key.split('>');
  const nFree = ops[tgt].n;
  for (const L of ['1', '2']) {
    const terms = rec[L];
    if (!terms) continue;
    for (const term of terms) {
      nTerms++;
      const free = {};
      for (let i = 1; i <= nFree; i++) free[i] = Math.floor((rnd() + 0.5) * N) % N;
      const raw = evalRaw(term, src, free);
      for (const useMatrix of [true, false]) {
        const a = analyze(term, src, useMatrix);
        if (useMatrix) {
          nTraces += a.traces.length;
          if (a.traces.length || a.chains.some((c) => c.mats.length > 1)) nMatrix++;
          for (const c of [...a.chains.map((x) => x.mats), ...a.traces]) for (const m of c) modes[m.k + m.mode] = (modes[m.k + m.mode] || 0) + 1;
        }
        const st = evalStruct(a, free);
        const dev = Math.hypot(raw[0] - st[0], raw[1] - st[1]) / Math.max(1e-12, Math.hypot(raw[0], raw[1]));
        worst = Math.max(worst, dev);
        if (!(dev < 1e-9)) { nBad++; if (nBad < 5) console.log('MISMATCH', key, L, JSON.stringify(term), raw, st); }
      }
      if (termMask(term) < 0) nBad++;
    }
    for (const useMatrix of [true, false]) {
      const groups = groupEntry(terms, src, nFree, opTeX, useMatrix);
      const strs = groups.map((g) => groupTeX(g, '\\big[', '\\big]'));
      strs.push(entryLaTeX(groups, +L));
      for (const s of strs) {
        nTex++;
        try { katex.renderToString(s, { throwOnError: true, strict: 'error', maxExpand: 1e6, displayMode: true }); } catch (e) { nTexBad++; if (nTexBad < 5) console.log('KATEX', key, L, e.message, '\n', s.slice(0, 300)); }
      }
      if (groups.reduce((s, g) => s + g.items.length, 0) !== terms.length) { nBad++; console.log('term count', key, L); }
    }
    if (entryMathematica(terms, src, +L).includes('undefined')) { nBad++; console.log('mathematica string', key, L); }
  }
}
for (const o of data.ops) for (const s of [o.tex, o.otex, o.def]) {
  nTex++;
  try { katex.renderToString(s, { throwOnError: true, strict: 'error', maxExpand: 1e6, displayMode: true }); } catch (e) { nTexBad++; console.log('KATEX op', o.id, e.message); }
}
for (const c of data.classes) { try { katex.renderToString(c.tex, { throwOnError: true }); } catch (e) { nTexBad++; console.log('KATEX class', c.id); } }
for (const r of data.unverified) for (const s of [r.from, r.to]) { try { katex.renderToString(s, { throwOnError: true }); } catch (e) { nTexBad++; console.log('KATEX rule', r.id); } }

console.log(`${nTerms} terms: ${nBad} mismatches, worst relative deviation ${worst.toExponential(2)}`);
console.log(`${nMatrix} terms use matrix products or traces (${nTraces} traces); orientations:`, modes);
console.log(`${nTex} LaTeX strings: ${nTexBad} KaTeX errors   (${((Date.now() - t0) / 1000).toFixed(1)} s)`);
if (nBad || nTexBad) { console.log('FAIL'); process.exit(1); }
console.log('PASS');
