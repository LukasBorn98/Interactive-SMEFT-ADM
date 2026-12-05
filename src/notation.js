// Notation layer: from the compact term representation to LaTeX and Mathematica (Matchete) strings.
//
// A term is  [coef, [bar, ...sourceIndices], factors]
//   coef    = [num, den] or [num, den, imNum, imDen]
//   factors = [name, power, bar, ...indices]   with name in gY, gL, gs, lam, Yu, Yd, Ye, delta
// Free indices of the target are 1..n (n = number of flavour indices of the target operator);
// every other index is summed and occurs exactly twice.
//
// "Matrix notation": Yukawa matrices and two-index Wilson coefficients whose indices are contracted
// with each other are combined into matrix products and traces,
//     Y[a,b] = (Y)_ab,   conj(Y[a,b]) = (Y^dagger)_ba,
// choosing the reading direction of every chain that needs the fewest transposes / conjugates.
// tests/check_notation.mjs verifies numerically that the result equals the original contraction.

export const SCALARS = ['gY', 'gL', 'gs', 'lam'];
export const COUPLING_BITS = { gY: 1, gL: 2, gs: 4, lam: 8, Yu: 16, Yd: 32, Ye: 64 };
const FREE = ['p', 'r', 's', 't'];
const DUMMY = ['u', 'v', 'w', 'x', 'y', 'z', 'a', 'b', 'c', 'd'];
const SCALAR_TEX = { gY: 'g_Y', gL: 'g_L', gs: 'g_s', lam: '\\lambda' };
const YUK_TEX = { Yu: 'Y_u', Yd: 'Y_d', Ye: 'Y_e' };
const M_NAME = { gY: 'gY', gL: 'gL', gs: 'gs', lam: '\\[Lambda]', Yu: 'Yu', Yd: 'Yd', Ye: 'Ye' };

export function termMask(term) {
  let m = 0;
  for (const f of term[2]) m |= COUPLING_BITS[f[0]] || 0;
  return m;
}

// ---------------------------------------------------------------------------------------------
// structure analysis
// ---------------------------------------------------------------------------------------------
// oriented matrix: { k: 'Y' | 'C', name, mode: '' | 'dag' | 'T' | 'conj' }
const MODE = [['', 'conj'], ['T', 'dag']]; // [backward][bar]
const modeCost = (m) => (m.mode === '' || m.mode === 'dag' ? 0 : 1);

function orient(el, backward) {
  return { k: el.k, name: el.name, mode: MODE[backward ? 1 : 0][el.bar ? 1 : 0] };
}
const matKey = (m) => m.k + m.name + ':' + m.mode;

/**
 * Analyse a term.
 * @returns {{coef:number[], sc:Object, traces:Array, chains:Array, deltas:Array, wc:Object|null}}
 *   chains: {mats:[oriented], a, b}  = (M1 M2 ...)_{ab}
 *   wc:     the source coefficient if it is not part of a chain: {bar, idx}
 */
export function analyze(term, src, useMatrix = true) {
  const [coef, w, facs] = term;
  const sc = { gY: 0, gL: 0, gs: 0, lam: 0 };
  const els = []; // matrix elements with two ports
  const deltas = [];
  for (const f of facs) {
    const name = f[0];
    if (name in sc) sc[name] += f[1];
    else if (name === 'delta') deltas.push([f[3], f[4]]);
    else els.push({ k: 'Y', name, bar: !!f[2], idx: [f[3], f[4]] });
  }
  const wbar = !!w[0];
  const widx = w.slice(1);
  let wc = null;
  if (widx.length === 2) els.push({ k: 'C', name: src, bar: wbar, idx: widx });
  else wc = { bar: wbar, idx: widx };

  const traces = [];
  const chains = [];
  if (!useMatrix) {
    for (const el of els) {
      if (el.k === 'C') wc = { bar: el.bar, idx: el.idx };
      else chains.push({ mats: [orient(el, false)], a: el.idx[0], b: el.idx[1], raw: true });
    }
    return { coef, sc, traces, chains, deltas, wc, src };
  }

  // index -> ports on matrix elements
  const ports = new Map();
  els.forEach((el, e) => el.idx.forEach((ix, p) => {
    if (!ports.has(ix)) ports.set(ix, []);
    ports.get(ix).push([e, p]);
  }));
  const outside = new Set();
  if (wc) wc.idx.forEach((i) => outside.add(i));
  deltas.forEach((d) => d.forEach((i) => outside.add(i)));
  const linked = (ix) => ports.get(ix).length === 2 && !outside.has(ix);
  const partner = (ix, e, p) => {
    const ps = ports.get(ix);
    return ps[0][0] === e && ps[0][1] === p ? ps[1] : ps[0];
  };

  const visited = new Array(els.length).fill(false);
  const walk = (e0, p0) => {
    // enter element e0 through port p0, follow links
    const seq = [];
    let e = e0, p = p0;
    for (;;) {
      visited[e] = true;
      seq.push([e, p === 1]);
      const out = els[e].idx[1 - p];
      if (!linked(out)) return { seq, end: out, closed: false };
      const [e2, p2] = partner(out, e, 1 - p);
      if (e2 === e0 && p2 === p0) return { seq, end: out, closed: true };
      e = e2; p = p2;
    }
  };

  // open chains: start at a port whose index is not a link
  for (let e = 0; e < els.length; e++) {
    if (visited[e]) continue;
    for (let p = 0; p < 2; p++) {
      if (visited[e]) break;
      const ix = els[e].idx[p];
      if (linked(ix)) continue;
      const { seq, end } = walk(e, p);
      let mats = seq.map(([i, back]) => orient(els[i], back));
      let a = ix, b = end;
      const cost = mats.reduce((s, m) => s + modeCost(m), 0);
      const flip = cost * 2 > mats.length || (cost * 2 === mats.length && b < a);
      if (flip) {
        mats = seq.slice().reverse().map(([i, back]) => orient(els[i], !back));
        [a, b] = [b, a];
      }
      chains.push({ mats, a, b });
    }
  }
  // closed loops
  for (let e = 0; e < els.length; e++) {
    if (visited[e]) continue;
    const { seq } = walk(e, 0);
    const fwd = seq.map(([i, back]) => orient(els[i], back));
    const bwd = seq.slice().reverse().map(([i, back]) => orient(els[i], !back));
    let best = null;
    for (const cand of [fwd, bwd]) {
      for (let r = 0; r < cand.length; r++) {
        const rot = cand.slice(r).concat(cand.slice(0, r));
        const cost = rot.reduce((s, m) => s + modeCost(m), 0);
        // prefer: cheapest; a Wilson coefficient first; then alphabetical
        const key = String(cost).padStart(2, '0') + (rot[0].k === 'C' ? '0' : '1') + rot.map(matKey).join('|');
        if (!best || key < best.key) best = { key, mats: rot };
      }
    }
    traces.push(best.mats);
  }
  return { coef, sc, traces, chains, deltas, wc, src };
}

// ---------------------------------------------------------------------------------------------
// LaTeX
// ---------------------------------------------------------------------------------------------
function coefParts(c) {
  // -> { sign, tex, one }  (tex without sign; one = magnitude is exactly 1)
  const [n, d] = c;
  if (c.length === 2) {
    const a = Math.abs(n);
    return { sign: n < 0 ? -1 : 1, one: a === 1 && d === 1, tex: d === 1 ? String(a) : `\\tfrac{${a}}{${d}}` };
  }
  const [, , im, id] = c;
  if (n === 0) {
    const a = Math.abs(im);
    const tex = id === 1 ? (a === 1 ? 'i' : `${a}\\,i`) : `\\tfrac{${a === 1 ? '' : a}\\,i}{${id}}`;
    return { sign: im < 0 ? -1 : 1, one: false, tex };
  }
  const fr = (x, y) => (y === 1 ? String(Math.abs(x)) : `\\tfrac{${Math.abs(x)}}{${y}}`);
  const sign = n < 0 ? -1 : 1;
  const imSign = (im < 0 ? -1 : 1) * sign;
  const imTex = Math.abs(im) === 1 && id === 1 ? 'i' : fr(im, id) + '\\,i';
  return { sign, one: false, tex: `{\\left(${fr(n, d)}${imSign < 0 ? '-' : '+'}${imTex}\\right)}` };
}

export function scalarTeX(sc) {
  let s = '';
  for (const k of SCALARS) if (sc[k]) s += SCALAR_TEX[k] + (sc[k] > 1 ? `^{${sc[k]}}` : '') + '\\,';
  return s.replace(/\\,$/, '');
}

function matTeX(m, opTeX) {
  if (m.k === 'Y') {
    const b = YUK_TEX[m.name];
    return m.mode === '' ? b : m.mode === 'dag' ? b + '^\\dagger' : m.mode === 'T' ? b + '^{T}' : b + '^{*}';
  }
  const b = opTeX(m.name);
  if (m.mode === '') return b;
  const sup = m.mode === 'dag' ? '\\dagger' : m.mode === 'T' ? 'T' : '*';
  return /\^\{[^}]*\}$/.test(b) ? b.replace(/\}$/, `\\,${sup}}`) : `${b}^{${sup}}`;
}

function elemTeX(m, a, b, nm, opTeX) {
  // single matrix element; write conjugates as Y^{* ab} with the original index order
  const base = m.k === 'Y' ? YUK_TEX[m.name] : opTeX(m.name);
  let idx, star = '';
  if (m.mode === '') idx = nm(a) + nm(b);
  else if (m.mode === 'dag') { idx = nm(b) + nm(a); star = '*\\,'; }
  else if (m.mode === 'conj') { idx = nm(a) + nm(b); star = '*\\,'; }
  else idx = nm(b) + nm(a);
  return /\^\{[^}]*\}$/.test(base) ? base.replace(/\}$/, `\\,${star}${idx}}`) : `${base}^{${star}${idx}}`;
}

/**
 * LaTeX of one analysed term.
 * @param {object} a       result of analyze()
 * @param {number} nFree   number of free (target) indices
 * @param {function} opTeX operator id -> LaTeX of its coefficient, e.g. C_{Hq}^{(\parallel)}
 * @param {object} opt     { scalars: include g/lambda powers, coef: include |coefficient| }
 * @returns {{sign:number, tex:string}}
 */
export function termTeX(a, nFree, opTeX, opt = {}) {
  const { scalars = true } = opt;
  const names = new Map();
  let nd = 0;
  const nm = (i) => {
    if (i <= nFree) return FREE[i - 1];
    if (!names.has(i)) names.set(i, DUMMY[nd++] || `k_{${nd}}`);
    return names.get(i);
  };
  const cp = coefParts(a.coef);
  const parts = [];
  if (scalars) { const s = scalarTeX(a.sc); if (s) parts.push(s); }
  for (const tr of a.traces) parts.push(`\\mathrm{Tr}{\\left(${tr.map((m) => matTeX(m, opTeX)).join('\\,')}\\right)}`);
  for (const d of a.deltas) parts.push(`\\delta^{${nm(d[0])}${nm(d[1])}}`);
  const withC = (ch) => ch.mats.some((m) => m.k === 'C');
  const chains = a.chains.filter((c) => !withC(c)).concat(a.chains.filter(withC));
  for (const ch of chains) {
    if (ch.mats.length === 1) parts.push(elemTeX(ch.mats[0], ch.a, ch.b, nm, opTeX));
    else parts.push(`{\\left(${ch.mats.map((m) => matTeX(m, opTeX)).join('\\,')}\\right)}^{${nm(ch.a)}${nm(ch.b)}}`);
  }
  if (a.wc) {
    const base = opTeX(a.src);
    const idx = (a.wc.bar ? '*\\,' : '') + a.wc.idx.map(nm).join('');
    if (!idx) parts.push(base);
    else parts.push(/\^\{[^}]*\}$/.test(base) ? base.replace(/\}$/, `\\,${idx}}`) : `${base}^{${idx}}`);
  }
  const body = parts.join('\\,');
  const coef = cp.one ? '' : cp.tex;
  const tex = coef && body ? coef + '\\,' + body : coef || body || '1';
  return { sign: cp.sign, coef, body, tex };
}

export function loopFactorTeX(L) {
  return L === 1 ? '\\frac{1}{16\\pi^2}' : `\\frac{1}{(16\\pi^2)^{${L}}}`;
}

/**
 * Group the terms of an entry by their gauge/quartic monomial.
 * @returns {Array<{sc, mono:string, sign:number, items:Array<{sign,tex}>}>}
 *   the entry is  sum_groups  sign * mono * [ sum_items sign*tex ]
 */
export function groupEntry(terms, src, nFree, opTeX, useMatrix = true) {
  const groups = new Map();
  for (const t of terms) {
    const a = analyze(t, src, useMatrix);
    const key = SCALARS.map((k) => a.sc[k]).join(',');
    if (!groups.has(key)) groups.set(key, { sc: a.sc, mono: scalarTeX(a.sc), items: [], order: [] });
    const g = groups.get(key);
    const nY = a.traces.reduce((s, m) => s + m.length, 0) + a.chains.reduce((s, c) => s + c.mats.length, 0);
    g.items.push({ ...termTeX(a, nFree, opTeX, { scalars: false }), nY });
  }
  const list = [...groups.values()];
  const deg = (g) => g.sc.gY + g.sc.gL + g.sc.gs;
  list.sort((x, y) => deg(y) - deg(x) || y.sc.gs - x.sc.gs || y.sc.gL - x.sc.gL || y.sc.gY - x.sc.gY || x.sc.lam - y.sc.lam);
  for (const g of list) {
    g.items.sort((x, y) => x.nY - y.nY || y.sign - x.sign || (x.tex < y.tex ? -1 : 1));
    g.sign = g.items.every((i) => i.sign < 0) ? -1 : 1;
    if (g.sign < 0) g.items.forEach((i) => { i.sign = 1; });
  }
  return list;
}

/** LaTeX of one coupling group:  [sign] mono [ ... ]  (sign handled by the caller). */
export function groupTeX(g, open = '\\left[', close = '\\right]', alone = false) {
  const inner = g.items.map((it, i) => (it.sign < 0 ? '-\\,' : i ? '+\\,' : '') + it.tex).join('\\,');
  if (g.items.length === 1) {
    const it = g.items[0];
    const s = [it.coef, g.mono, it.body].filter(Boolean).join('\\,') || '1';
    return (it.sign < 0 ? '-\\,' : '') + s;
  }
  if (!g.mono) return alone ? inner : `${open}\\,${inner}\\,${close}`;
  return `${g.mono}\\,${open}\\,${inner}\\,${close}`;
}

/** One self-contained LaTeX expression for copy & paste (uses the aligned environment of amsmath). */
export function entryLaTeX(groups, L) {
  const lines = groups.map((g, gi) => {
    let body = groupTeX(g, '\\left[', '\\right]', groups.length === 1);
    let neg = g.sign < 0;
    if (body.startsWith('-\\,')) { neg = !neg; body = body.slice(3); }
    return (neg ? '- ' : gi ? '+ ' : '') + body;
  });
  if (lines.length === 1) return `${loopFactorTeX(L)} \\left( ${lines[0]} \\right)`;
  return `\\begin{aligned}\n${loopFactorTeX(L)} \\Big( & ${lines.join(' \\\\\n & ')} \\Big)\n\\end{aligned}`;
}

// ---------------------------------------------------------------------------------------------
// Mathematica (Matchete notation), identical in content to the input file
// ---------------------------------------------------------------------------------------------
const mIdx = (ix) => `{${ix.map((i) => `Index[d$$${i}, Flavor]`).join(', ')}}`;

function mCoef(c) {
  const fr = (n, d) => (d === 1 ? String(n) : `${n}/${d}`);
  if (c.length === 2) return fr(c[0], c[1]);
  if (c[0] === 0) return `(${fr(c[2], c[3])})*I`;
  return `(${fr(c[0], c[1])} + (${fr(c[2], c[3])})*I)`;
}

export function termMathematica(term, src, L) {
  const [coef, w, facs] = term;
  const parts = [mCoef(coef), L === 1 ? 'hbar' : `hbar^${L}`];
  for (const f of facs) {
    if (f[0] === 'delta') { parts.push(`Delta[Index[d$$${f[3]}, Flavor], Index[d$$${f[4]}, Flavor]]`); continue; }
    let s = `Coupling[${M_NAME[f[0]]}, ${mIdx(f.slice(3))}, 0]`;
    if (f[2]) s = `Bar[${s}]`;
    if (f[1] !== 1) s += `^${f[1]}`;
    parts.push(s);
  }
  let s = `Coupling[${src}, ${mIdx(w.slice(1))}, 0]`;
  if (w[0]) s = `Bar[${s}]`;
  parts.push(s);
  return parts.join('*');
}

export function entryMathematica(terms, src, L) {
  return terms.map((t) => termMathematica(t, src, L)).join(' +\n ').replace(/\+\n -/g, '-\n ');
}
