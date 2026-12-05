// Data model: operators, entries, the coupling lens and everything derived from them.
import { termMask, COUPLING_BITS } from './notation.js';

export const ALL_COUPLINGS = 127;

// class colours (dark surface), in class order: a colour wheel from the bosonic to the four-fermion classes
const CLASS_COLORS = {
  X3: '#ff6f6f', H6: '#ff9a4a', H4D2: '#f5c84b', X2H2: '#b6dc5a', psi2H3: '#58d68a', psi2XH: '#2fd3c0',
  psi2H2D: '#45bdf5', LLLL: '#6f9dff', RRRR: '#9f8cff', LLRR: '#cf7df6', LRRL: '#ff7ab8',
};

export async function decodeEmbedded(el) {
  const text = el.textContent.trim();
  if (el.dataset.encoding !== 'gzip-base64') return JSON.parse(text);
  if (typeof DecompressionStream === 'undefined') {
    throw new Error('This browser is too old to unpack the embedded data (no DecompressionStream). Please use a current Firefox, Chrome, Edge or Safari.');
  }
  const bin = atob(text);
  const bytes = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
  const stream = new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'));
  return JSON.parse(await new Response(stream).text());
}

export class Model {
  constructor(raw) {
    this.raw = raw;
    this.meta = raw.meta;
    this.ref = raw.reference_point;
    this.classes = raw.classes.map((c, i) => ({ ...c, index: i, color: CLASS_COLORS[c.id] || '#cccccc', ops: [] }));
    const cls = Object.fromEntries(this.classes.map((c) => [c.id, c]));
    // operators in class order
    this.ops = [];
    for (const c of this.classes) {
      for (const o of raw.ops) if (o.cls === c.id) { const op = { ...o, index: this.ops.length, cls: c, color: c.color }; this.ops.push(op); c.ops.push(op); }
    }
    this.N = this.ops.length;
    this.op = Object.fromEntries(this.ops.map((o) => [o.id, o]));
    const N = this.N;

    // entries, indexed [src * N + tgt]
    this.E = new Array(N * N).fill(null);
    for (const [key, rec] of Object.entries(raw.entries)) {
      const [s, t] = key.split('>');
      const src = this.op[s], tgt = this.op[t];
      const e = { src, tgt, key, t: [null, rec['1'] || null, rec['2'] || null], m: [null, null, null], s: [0, 0, 0], unv: [] };
      for (const L of [1, 2]) if (e.t[L]) e.m[L] = Uint8Array.from(e.t[L], termMask);
      this.E[src.index * N + tgt.index] = e;
    }
    // sizes: largest flavour element at the reference point
    this.hasSizes = !!raw.sizes;
    this.sizeSet = 'FullUp';
    if (this.hasSizes) this._applySizes();
    // two-loop entries that are not cross-checked
    this.rules = raw.unverified;
    for (const r of this.rules) {
      r.count = 0;
      for (const s of r.sources) for (const t of r.targets) {
        const e = this.entry(this.op[s].index, this.op[t].index);
        if (e && e.t[2]) { e.unv.push(r); r.count++; }
      }
    }
    // slot angle of every operator on the compass (class sectors with small gaps)
    const gap = 0.55; // in units of one operator slot
    const total = N + gap * this.classes.length;
    let x = gap / 2;
    for (const c of this.classes) {
      c.a0 = (x / total) * Math.PI * 2;
      for (const o of c.ops) { o.slot = ((x + 0.5) / total) * Math.PI * 2; x += 1; }
      c.a1 = (x / total) * Math.PI * 2;
      x += gap;
    }
    this.lens = ALL_COUPLINGS;
    this.threshold = 0; // hide entries whose size is below this (0 = show all)
    this.A = [null, new Uint16Array(N * N), new Uint16Array(N * N)]; // surviving term counts
    this.setLens(ALL_COUPLINGS);
  }

  _applySizes() {
    const sz = this.raw.sizes[this.sizeSet];
    for (const e of this.E) if (e) { const v = sz[e.key]; e.s = [0, v ? v[0] : 0, v ? v[1] : 0]; }
  }

  entry(i, j) { return this.E[i * this.N + j]; }

  setLens(mask) {
    this.lens = mask;
    const off = ~mask & ALL_COUPLINGS;
    const N = this.N;
    for (let k = 0; k < N * N; k++) {
      const e = this.E[k];
      for (const L of [1, 2]) {
        let n = 0;
        if (e && e.m[L]) { const m = e.m[L]; if (!off) n = m.length; else for (let i = 0; i < m.length; i++) if (!(m[i] & off)) n++; }
        this.A[L][k] = n;
      }
    }
    this._chain = null;
  }

  /** surviving terms of an entry under the current lens */
  terms(e, L) {
    if (!e || !e.t[L]) return [];
    const off = ~this.lens & ALL_COUPLINGS;
    if (!off) return e.t[L];
    return e.t[L].filter((_, i) => !(e.m[L][i] & off));
  }

  /** size used for thresholds and encodings: loop 1, 2 or 0 (= larger of the two) */
  size(e, L = 0) { return !e ? 0 : L ? e.s[L] : Math.max(e.s[1], e.s[2]); }

  passes(i, j, L) {
    // is the L-loop entry i -> j present (lens) and above the threshold?
    const k = i * this.N + j;
    if (!this.A[L][k]) return false;
    if (this.threshold > 0 && this.hasSizes && this.E[k].s[L] < this.threshold) return false;
    return true;
  }

  /** '1' = present at one loop, '2' = first at two loops, null = absent */
  kind(i, j) {
    if (this.passes(i, j, 1)) return '1';
    if (this.passes(i, j, 2)) return '2';
    return null;
  }

  /** intermediate operators k of the two-step one-loop chains i -> k -> j */
  via(i, j) {
    const out = [];
    for (let k = 0; k < this.N; k++) if (k !== i && k !== j && this.passes(i, k, 1) && this.passes(k, j, 1)) out.push(k);
    return out;
  }

  neighbours(i) {
    // -> { out1, out2, in1, in2 }: operator indices
    const r = { out1: [], out2: [], in1: [], in2: [] };
    for (let j = 0; j < this.N; j++) {
      if (j === i) continue;
      const ko = this.kind(i, j), ki = this.kind(j, i);
      if (ko === '1') r.out1.push(j); else if (ko === '2') r.out2.push(j);
      if (ki === '1') r.in1.push(j); else if (ki === '2') r.in2.push(j);
    }
    return r;
  }

  lensList() { return Object.keys(COUPLING_BITS).filter((k) => this.lens & COUPLING_BITS[k]); }
}
