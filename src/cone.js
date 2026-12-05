// The light-cone view: one operator at the apex; below it the operators that generate it (its past),
// above it the operators it runs into (its future). Running flows upwards.
//   inner, steep cone  = mixing present at one loop
//   outer, flat cone   = mixing that first appears at two loops
//   chain mode         = second floor: operators reached by a second one-loop step
import { THREE, Ribbons, Glows, Labels } from './scene.js';

export const LOOP_COLORS = { 1: '#ffc24a', 2: '#5ab4ff', c: '#b990ff', warn: '#ff6d4a' };
const COL = { 1: new THREE.Color(LOOP_COLORS[1]), 2: new THREE.Color(LOOP_COLORS[2]), c: new THREE.Color(LOOP_COLORS.c) };
const PITCH = 2.6; // minimal arc length between neighbouring chips on a ring (world units)

const RINGS = {
  1: { u1: [13, 14.5] },
  12: { u1: [10.5, 17], u2: [20, 12.5] },
  chain: { u1: [9, 8.5], uc: [19, 17.5] },
};

function relax(angles, minSep) {
  const n = angles.length;
  if (n < 2) return angles.slice();
  const a = angles.slice();
  for (let it = 0; it < 200; it++) {
    let moved = false;
    for (let i = 0; i < n; i++) {
      const j = (i + 1) % n;
      let gap = a[j] - a[i];
      if (j === 0) gap += Math.PI * 2;
      if (gap < minSep - 1e-4) { const d = (minSep - gap) / 2; a[i] -= d; a[j] += d; moved = true; }
    }
    if (!moved) break;
  }
  return a;
}

export class ConeView {
  constructor(stage, model, labelRoot, app) {
    this.stage = stage; this.model = model; this.app = app;
    this.group = new THREE.Group();
    stage.scene.add(this.group);
    this.ribbons = new Ribbons(stage, 1400);
    this.glows = new Glows(stage, 400);
    this.group.add(this.ribbons.mesh, this.glows.points);
    this.labels = new Labels(stage, labelRoot);
    this.nodes = new Map();
    this.edges = [];
    this.center = -1;
    this.mode = '12';
    this.hover = null;      // node key
    this.sel = null;        // [srcIndex, tgtIndex]
    this.visible = true;
    this.fade = 1;
    this.dirty = true;
    this.decor = new THREE.Group();
    this.group.add(this.decor);
    this.ringLines = new THREE.Group();
    this.group.add(this.ringLines);
    this._buildDecor();
    this._bindEvents(labelRoot);
  }

  /** camera position from which the whole double cone fits into the free area */
  home() {
    const el = (26 * Math.PI) / 180, az = (32 * Math.PI) / 180;
    const chain = this.mode === 'chain';
    const d = this.stage.fitDistance(25.5, chain ? 31 : 26);
    this.labels.refDist = d;
    const ty = chain ? -1.6 : -0.8;
    return { pos: new THREE.Vector3(d * Math.cos(el) * Math.sin(az), ty + d * Math.sin(el), d * Math.cos(el) * Math.cos(az)), target: new THREE.Vector3(0, ty, 0) };
  }

  // ---------------------------------------------------------------------------------------------
  _buildDecor() {
    const m = this.model;
    const R = 24;
    // compass: one arc per operator class in the plane of the apex
    const pos = [], col = [];
    for (const c of m.classes) {
      const color = new THREE.Color(c.color);
      const n = Math.max(4, Math.round((c.a1 - c.a0) * 30));
      for (let i = 0; i < n; i++) {
        const a = c.a0 + ((c.a1 - c.a0) * i) / n, b = c.a0 + ((c.a1 - c.a0) * (i + 1)) / n;
        pos.push(R * Math.cos(a), 0, R * Math.sin(a), R * Math.cos(b), 0, R * Math.sin(b));
        col.push(color.r, color.g, color.b, color.r, color.g, color.b);
      }
    }
    const g = new THREE.BufferGeometry();
    g.setAttribute('position', new THREE.Float32BufferAttribute(pos, 3));
    g.setAttribute('color', new THREE.Float32BufferAttribute(col, 3));
    this.compass = new THREE.LineSegments(g, new THREE.LineBasicMaterial({ vertexColors: true, transparent: true, opacity: 0.75, depthWrite: false }));
    this.decor.add(this.compass);
    // faint disc of the present
    const disc = new THREE.Mesh(new THREE.RingGeometry(0.01, R, 96, 1), new THREE.ShaderMaterial({
      uniforms: { uFade: { value: 1 } },
      vertexShader: 'varying vec2 vP; void main(){ vP = position.xy; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0); }',
      fragmentShader: `varying vec2 vP; uniform float uFade; void main(){ float r = length(vP) / ${R.toFixed(1)};
        float a = 0.05 * smoothstep(1.0, 0.2, r) + 0.03 * smoothstep(0.03, 0.0, abs(r - 0.999)); gl_FragColor = vec4(0.55, 0.68, 1.0, a * uFade); }`,
      transparent: true, depthWrite: false, side: THREE.DoubleSide, blending: THREE.AdditiveBlending,
    }));
    disc.rotation.x = -Math.PI / 2;
    this.disc = disc;
    this.decor.add(disc);
    // axis of the flow
    const ax = new THREE.BufferGeometry();
    ax.setAttribute('position', new THREE.Float32BufferAttribute([0, -25.5, 0, 0, 25.5, 0], 3));
    this.axis = new THREE.Line(ax, new THREE.LineDashedMaterial({ color: 0x8fa6d8, transparent: true, opacity: 0.28, dashSize: 0.5, gapSize: 0.7, depthWrite: false }));
    this.axis.computeLineDistances();
    this.decor.add(this.axis);
    // self-running halos around the apex
    const circle = (r) => {
      const p = [];
      for (let i = 0; i <= 64; i++) p.push(r * Math.cos((i / 64) * 2 * Math.PI), 0, r * Math.sin((i / 64) * 2 * Math.PI));
      const gg = new THREE.BufferGeometry();
      gg.setAttribute('position', new THREE.Float32BufferAttribute(p, 3));
      return gg;
    };
    this.halo1 = new THREE.Line(circle(2.5), new THREE.LineBasicMaterial({ color: COL[1], transparent: true, opacity: 0.8, depthWrite: false, blending: THREE.AdditiveBlending }));
    this.halo2 = new THREE.Line(circle(3.1), new THREE.LineBasicMaterial({ color: COL[2], transparent: true, opacity: 0.7, depthWrite: false, blending: THREE.AdditiveBlending }));
    this.decor.add(this.halo1, this.halo2);
  }

  _bindEvents(root) {
    const keyOf = (ev) => { const el = ev.target.closest('.chip'); return el ? el.dataset.key : null; };
    root.addEventListener('mouseover', (ev) => { const k = keyOf(ev); if (k !== this.hover) this._setHover(k, ev); });
    root.addEventListener('mouseout', (ev) => { if (!ev.relatedTarget || !ev.relatedTarget.closest || !ev.relatedTarget.closest('.chip')) this._setHover(null); });
    root.addEventListener('click', (ev) => {
      const k = keyOf(ev);
      if (!k) return;
      const n = this.nodes.get(k);
      if (!n) return;
      if (n.ring === 'c') this.app.selectEdge(null);
      else if (ev.shiftKey || ev.detail >= 2) this.app.setCenter(n.op);
      else this.app.selectEdge(this._pairOf(n));
    });
  }

  _pairOf(n) { return n.ring[0] === 'u' ? [this.center, n.op] : [n.op, this.center]; }

  _setHover(k, ev) {
    this.hover = k;
    this.dirty = true;
    const n = k && this.nodes.get(k);
    if (n && n.ring !== 'c') {
      const [s, t] = this._pairOf(n);
      this.app.showPairTip(s, t, n.label.el, n.ring[1] === 'c' ? 'chain' : null);
    } else if (n) this.app.showOpTip(n.op, n.label.el);
    else this.app.hideTip();
    this.app.onHoverOp(n ? n.op : -1);
  }

  // ---------------------------------------------------------------------------------------------
  setCenter(i) { if (i !== this.center) { this.center = i; this.layout(); } }
  setMode(mode) { if (mode !== this.mode) { this.mode = mode; this.layout(); } }
  setSelection(pair) { this.sel = pair; this.dirty = true; }
  refresh() { this.layout(); }

  layout() {
    const m = this.model, c = this.center;
    if (c < 0) return;
    const nb = m.neighbours(c);
    const spec = RINGS[this.mode];
    const rings = [];   // {id, ops, R, y}
    const want = new Map();
    const edges = [];
    const add = (id, ops, sgn) => {
      const base = spec[id.replace('d', 'u')];
      rings.push({ id, ops, R0: base[0], y: sgn * base[1] });
    };
    const two = this.mode === '12';
    add('u1', nb.out1, 1); add('d1', nb.in1, -1);
    if (two) { add('u2', nb.out2, 1); add('d2', nb.in2, -1); }
    if (this.mode === 'chain') {
      const upC = new Set(), dnC = new Set();
      for (const k of nb.out1) for (let j = 0; j < m.N; j++) if (j !== c && j !== k && m.passes(k, j, 1)) upC.add(j);
      for (const k of nb.in1) for (let j = 0; j < m.N; j++) if (j !== c && j !== k && m.passes(j, k, 1)) dnC.add(j);
      add('uc', [...upC].sort((a, b) => a - b), 1); add('dc', [...dnC].sort((a, b) => a - b), -1);
    }
    // radii: grow with the number of chips; an outer ring stays outside the inner one
    const Rof = {};
    for (const r of rings) {
      r.R = Math.max(r.R0, (r.ops.length * PITCH) / (2 * Math.PI));
      Rof[r.id] = r.R;
    }
    for (const r of rings) if (r.id[1] !== '1') r.R = Math.max(r.R, (Rof[r.id[0] + '1'] || 0) + 7);
    this.rings = rings;

    want.set('c:' + c, { ring: 'c', op: c, target: new THREE.Vector3(0, 0, 0) });
    for (const r of rings) {
      const ops = r.ops.slice().sort((a, b) => m.ops[a].slot - m.ops[b].slot);
      const ang = relax(ops.map((o) => m.ops[o].slot), Math.min(PITCH / r.R, ((2 * Math.PI) / Math.max(1, ops.length)) * 0.985));
      ops.forEach((o, i) => {
        want.set(r.id + ':' + o, { ring: r.id, op: o, target: new THREE.Vector3(r.R * Math.cos(ang[i]), r.y, r.R * Math.sin(ang[i])) });
      });
    }
    // edges
    for (const r of rings) {
      const up = r.id[0] === 'u';
      if (r.id[1] === 'c') {
        const first = up ? nb.out1 : nb.in1;
        for (const k of first) for (const o of r.ops) {
          if (o === k) continue;
          if (up ? m.passes(k, o, 1) : m.passes(o, k, 1)) {
            const e = up ? m.entry(k, o) : m.entry(o, k);
            edges.push(up ? { a: 'u1:' + k, b: 'uc:' + o, kind: 'c', e, L: 1 } : { a: 'dc:' + o, b: 'd1:' + k, kind: 'c', e, L: 1 });
          }
        }
        continue;
      }
      const L = +r.id[1];
      for (const o of r.ops) {
        const e = up ? m.entry(c, o) : m.entry(o, c);
        edges.push(up ? { a: 'c:' + c, b: r.id + ':' + o, kind: String(L), e, L } : { a: r.id + ':' + o, b: 'c:' + c, kind: String(L), e, L });
      }
    }

    // reconcile with the existing nodes
    const byOp = new Map();
    for (const n of this.nodes.values()) if (!n.dying && (n.ring === 'c' || !byOp.has(n.op))) byOp.set(n.op, n);
    for (const [key, w] of want) {
      let n = this.nodes.get(key);
      if (n) { n.target.copy(w.target); n.aT = 1; n.dying = false; continue; }
      const prev = byOp.get(w.op);
      const start = prev ? prev.cur.clone() : w.target.clone().multiplyScalar(0.25);
      n = { key, ring: w.ring, op: w.op, target: w.target, cur: start, a: prev ? 0.6 : 0, aT: 1, dying: false };
      const op = m.ops[w.op];
      const cls = 'chip ring-' + w.ring + (w.ring === 'c' ? ' center' : w.ring[1] === '1' ? ' l1' : w.ring[1] === '2' ? ' l2' : ' lc');
      n.label = this.labels.add(key, `<span class="chip-in">${this.app.opHTML(op)}</span>`, cls);
      n.label.el.style.setProperty('--c', op.color);
      n.label.w = n.label.el.offsetWidth; n.label.h = n.label.el.offsetHeight;
      n.label.persp = 0.7; n.label.minScale = 0.74; n.label.maxScale = 1.22;
      n.label.pos.copy(n.cur);
      n.label.alpha = n.a;
      if (w.ring === 'c') { n.label.maxScale = 1.4; n.label.minScale = 0.9; n.label.zBoost = 100000; }
      this.nodes.set(key, n);
    }
    for (const [key, n] of this.nodes) {
      if (!want.has(key)) {
        n.dying = true; n.aT = 0;
        // a node that reappears elsewhere should vanish immediately
        if (byOp.get(n.op) === n && [...want.values()].some((w) => w.op === n.op)) { n.a = Math.min(n.a, 0.0); }
      }
    }
    // chip decorations that depend on the entries
    for (const n of this.nodes.values()) {
      if (n.dying || n.ring === 'c') continue;
      const [s, t] = this._pairOf(n);
      const e = m.entry(s, t);
      const warn = !!(e && e.unv.length && m.A[2][s * m.N + t] && this.mode !== '1' && n.ring[1] !== 'c');
      n.label.el.classList.toggle('warn', warn);
      if (n.ring[1] === 'c') {
        // second-step operators: is there no direct one-loop entry (new at one-loop squared)?
        n.label.el.classList.toggle('new', !m.passes(s, t, 1));
      }
    }
    this.edges = edges;
    this._drawRings();
    const ce = m.entry(c, c);
    this.halo1.visible = !!(ce && m.A[1][c * m.N + c]);
    this.halo2.visible = !!(ce && m.A[2][c * m.N + c]) && this.mode !== '1';
    this.halo1.material.color.set(LOOP_COLORS[1]);
    this.dirty = true;
    this.animating = 2.5;
  }

  _drawRings() {
    for (const ch of [...this.ringLines.children]) { ch.geometry.dispose(); ch.material.dispose(); this.ringLines.remove(ch); }
    for (const r of this.rings) {
      if (!r.ops.length) continue;
      const p = [];
      for (let i = 0; i <= 128; i++) { const a = (i / 128) * 2 * Math.PI; p.push(r.R * Math.cos(a), r.y, r.R * Math.sin(a)); }
      const g = new THREE.BufferGeometry();
      g.setAttribute('position', new THREE.Float32BufferAttribute(p, 3));
      const col = r.id[1] === '1' ? COL[1] : r.id[1] === '2' ? COL[2] : COL.c;
      this.ringLines.add(new THREE.Line(g, new THREE.LineBasicMaterial({ color: col, transparent: true, opacity: 0.2, depthWrite: false, blending: THREE.AdditiveBlending })));
    }
  }

  // ---------------------------------------------------------------------------------------------
  show(v) {
    this.visible = v;
    if (v) { this.group.visible = true; this.labels.root.style.display = ''; this.dirty = true; }
  }

  _weight(e, L) {
    const m = this.model;
    if (!m.hasSizes || !e) return L === 1 ? 0.7 : 0.4;
    const s = e.s[L];
    if (!(s > 0)) return 0.1;
    return Math.min(1, Math.max(0, (Math.log10(s) + 6.5) / 6));
  }

  frame(dt, time) {
    // fade in/out
    const fT = this.visible ? 1 : 0;
    if (this.fade !== fT) {
      this.fade += Math.sign(fT - this.fade) * Math.min(Math.abs(fT - this.fade), dt * 3.5);
      this.labels.root.style.opacity = this.fade;
      this.ribbons.material.uniforms.uFade.value = this.fade;
      this.glows.material.uniforms.uFade.value = this.fade;
      this.compass.material.opacity = 0.75 * this.fade;
      this.disc.material.uniforms.uFade.value = this.fade;
      this.axis.material.opacity = 0.28 * this.fade;
      for (const l of this.ringLines.children) l.material.opacity = 0.2 * this.fade;
      this.halo1.material.opacity = 0.8 * this.fade; this.halo2.material.opacity = 0.7 * this.fade;
      if (this.fade <= 0 && !this.visible) { this.group.visible = false; this.labels.root.style.display = 'none'; }
    }
    if (!this.group.visible) return;
    this.ribbons.material.uniforms.uTime.value = time;
    this.halo1.rotation.set(0.5 + 0.2 * Math.sin(time * 0.31), time * 0.4, 0.35);
    this.halo2.rotation.set(-0.6, -time * 0.27, 0.5 + 0.2 * Math.cos(time * 0.23));

    const k = 1 - Math.exp(-dt * 5.5);
    if (this.animating > 0) {
      this.animating -= dt;
      for (const [key, n] of this.nodes) {
        n.cur.lerp(n.target, k);
        n.a += (n.aT - n.a) * Math.min(1, dt * (n.dying ? 9 : 4.5));
        if (n.dying && n.a < 0.03) { this.labels.remove(key); this.nodes.delete(key); }
      }
      this.dirty = true;
    }
    if (this.dirty) this._write();
    this.labels.update();
    this._declutter();
  }

  /** chips that are largely covered by more important chips shrink to a dot (they open again on hover) */
  _declutter() {
    const list = [];
    for (const n of this.nodes.values()) {
      const it = n.label;
      if (!it.shown || n.dying) continue;
      let pr = n.ring === 'c' ? 1e6 : n.ring[1] === '1' ? 300 : n.ring[1] === '2' ? 200 : 100;
      if (it.zBoost) pr += 1e5;
      if (n.key === this.hover) pr += 2e5;
      pr -= it.z0 * 80; // nearer chips first
      list.push({ it, pr });
    }
    list.sort((a, b) => b.pr - a.pr);
    const kept = [];
    for (const { it } of list) {
      const w = it.w * it.ss, h = it.h * it.ss;
      const x0 = it.sx - w / 2, y0 = it.sy - h / 2, x1 = x0 + w, y1 = y0 + h;
      let cover = 0;
      for (const k of kept) {
        const ox = Math.min(x1, k[2]) - Math.max(x0, k[0]), oy = Math.min(y1, k[3]) - Math.max(y0, k[1]);
        if (ox > 0 && oy > 0) cover = Math.max(cover, (ox * oy) / (w * h));
      }
      const mini = it.mini ? cover > 0.16 : cover > 0.34;
      if (mini !== !!it.mini) { it.mini = mini; it.el.classList.toggle('mini', mini); }
      if (!mini) kept.push([x0, y0, x1, y1]);
    }
  }

  _write() {
    this.dirty = false;
    const m = this.model, nodes = this.nodes;
    const hov = this.hover && nodes.get(this.hover);
    const sel = this.sel;
    // which nodes / edges are emphasised?
    const hotNodes = new Set(), hotEdges = new Set();
    if (hov && hov.ring !== 'c') {
      hotNodes.add(hov.key);
      this.edges.forEach((ed, i) => { if (ed.a === hov.key || ed.b === hov.key) { hotEdges.add(i); hotNodes.add(ed.a); hotNodes.add(ed.b); } });
      if (hov.ring[1] === 'c') {
        // complete the paths apex <-> first ring <-> hovered operator
        this.edges.forEach((ed, i) => { if (ed.kind !== 'c' && (hotNodes.has(ed.a) || hotNodes.has(ed.b)) && (ed.a[1] === '1' || ed.b[1] === '1')) hotEdges.add(i); });
      }
      hotNodes.add('c:' + this.center);
    }
    const focus = hotEdges.size > 0;
    const isSel = (ed) => sel && ed.e && ed.e.src.index === sel[0] && ed.e.tgt.index === sel[1] && ed.kind !== 'c';
    const p1 = new THREE.Vector3();
    let ne = 0;
    this.edges.forEach((ed, i) => {
      const A = nodes.get(ed.a), B = nodes.get(ed.b);
      if (!A || !B) return;
      const a = Math.min(A.a, B.a);
      if (a < 0.02) return;
      const w = this._weight(ed.e, ed.L);
      let width, alpha, dash = 0, pulses = 1.4, white = 0.3;
      const len = A.cur.distanceTo(B.cur);
      if (ed.kind === '1') { width = 1.0 + 2.3 * w; alpha = 0.5 + 0.45 * w; pulses = Math.max(1, len / 13); }
      else if (ed.kind === '2') { width = 0.75 + 1.9 * w; alpha = 0.42 + 0.5 * w; dash = Math.max(4, Math.round(len / 1.25)); }
      else { width = 0.7 + 1.2 * w; alpha = 0.2 + 0.2 * w; pulses = Math.max(1, len / 10); }
      const s = isSel(ed);
      if (focus) {
        if (hotEdges.has(i)) { alpha = Math.min(1.25, alpha * 1.6 + 0.3); width *= 1.3; white = 0.6; }
        else if (!s) alpha *= ed.kind === 'c' ? 0.25 : 0.22;
      }
      if (s) { alpha = Math.min(1.3, alpha * 1.5 + 0.35); width = width * 1.35 + 0.5; white = 0.75; }
      // control point: leave the apex along the axis, then bend outwards
      if (ed.kind === 'c') {
        p1.set((A.cur.x + B.cur.x) * 0.5 * 0.9, A.cur.y * 0.3 + B.cur.y * 0.7, (A.cur.z + B.cur.z) * 0.5 * 0.9);
        if (A.ring[0] === 'd') p1.y = A.cur.y * 0.7 + B.cur.y * 0.3;
      } else {
        const O = A.ring === 'c' ? B : A, C = A.ring === 'c' ? A : B;
        p1.set(C.cur.x + (O.cur.x - C.cur.x) * 0.13, C.cur.y + (O.cur.y - C.cur.y) * 0.74, C.cur.z + (O.cur.z - C.cur.z) * 0.13);
      }
      this.ribbons.set(ne++, A.cur, p1, B.cur, COL[ed.kind], width, alpha * a, dash, (i * 0.618) % 1, pulses, white);
    });
    this.ribbons.commit(ne);

    // chips and their glow
    let ng = 0;
    for (const n of nodes.values()) {
      const lab = n.label;
      lab.pos.copy(n.cur);
      let alpha = n.a;
      const isHot = hotNodes.has(n.key);
      if (focus && !isHot) alpha *= 0.32;
      lab.alpha = alpha;
      const pairSel = sel && n.ring !== 'c' && (() => { const [s, t] = this._pairOf(n); return s === sel[0] && t === sel[1]; })();
      lab.el.classList.toggle('sel', !!pairSel);
      lab.el.classList.toggle('hot', !!(focus && isHot && n.ring !== 'c'));
      lab.zBoost = n.ring === 'c' ? 100000 : isHot || pairSel ? 60000 : 0;
      const col = this._c || (this._c = new THREE.Color());
      col.set(m.ops[n.op].color);
      if (n.ring === 'c') this.glows.set(ng++, n.cur, col, 0.9 * n.a, 16);
      else this.glows.set(ng++, n.cur, col, (n.ring[1] === '1' ? 0.5 : 0.32) * alpha, n.ring[1] === '1' ? 5.5 : 4.2);
    }
    this.glows.commit(ng);
  }
}
