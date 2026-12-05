// The matrix view: the full anomalous-dimension matrix as a skyline.
// Column = source operator, row = target operator; one tower per non-vanishing entry.
import { THREE, Labels } from './scene.js';
import { LOOP_COLORS } from './cone.js';

const GAP = 0.9;       // extra space between operator classes
const BOX = 0.8;
// the tower shader writes its colours straight to the screen, so keep the hex values as they are (no linearisation)
const raw = (hex) => new THREE.Color().setStyle(hex, THREE.LinearSRGBColorSpace);
const C1 = raw('#ffb22e'), C2 = raw('#3d9dff'), CC = raw('#a877ff');
const C1DIM = raw('#a58a55'), C2DIM = raw('#2f6fb0');
const WARN = new THREE.Color(LOOP_COLORS.warn);

export const LAYERS = [
  { id: 'both', label: 'leading order', title: 'Every entry at the loop order where it first appears: gold (one-loop size) where the mixing is present at one loop, blue (two-loop size) where it first appears at two loops' },
  { id: '1', label: 'γ⁽¹⁾', title: 'One-loop anomalous dimension matrix' },
  { id: '2', label: 'γ⁽²⁾', title: 'Two-loop anomalous dimension matrix' },
  { id: 'sq', label: '(γ⁽¹⁾)²', title: 'Two consecutive one-loop steps: violet = reached only through a chain; flat blue tiles = two-loop entries without a one-loop-squared counterpart' },
];

export class MatrixView {
  constructor(stage, model, labelRoot, app) {
    this.stage = stage; this.model = model; this.app = app;
    const N = (this.N = model.N);
    this.group = new THREE.Group();
    this.group.visible = false;
    stage.scene.add(this.group);
    this.labels = new Labels(stage, labelRoot);
    this.labels.refDist = 95;
    labelRoot.style.display = 'none';
    this.layer = 'both';
    this.heightMode = model.hasSizes ? 'size' : 'flat';
    this.visible = false;
    this.fade = 0;
    this.center = -1;
    this.sel = null;
    this.hover = null; // [src, tgt]
    // coordinates
    this.X = new Float32Array(N);
    const span = N + GAP * (model.classes.length - 1);
    for (const o of model.ops) this.X[o.index] = o.index + GAP * o.cls.index - (span - 1) / 2;
    this.half = (span - 1) / 2 + 0.5;

    this._buildTowers();
    this._buildFloor();
    this._buildLabels();
    this._bindEvents();
    this.refresh(true);
  }

  home(top = false) {
    const H = this.half, target = new THREE.Vector3(-5.5, 0, 4.5);
    if (top) {
      const d = this.stage.fitDistance(H + 10, H + 10);
      return { pos: new THREE.Vector3(target.x, d, target.z + 0.02), target };
    }
    const el = (50 * Math.PI) / 180;
    const d = this.stage.fitDistance(H + 14.5, (H + 8) * Math.sin(el) + 4);
    this.labels.refDist = d;
    return { pos: new THREE.Vector3(target.x, d * Math.sin(el), target.z + d * Math.cos(el)), target };
  }

  // ---------------------------------------------------------------------------------------------
  _buildTowers() {
    const N = this.N, n = N * N;
    const geo = new THREE.BoxGeometry(BOX, 1, BOX);
    geo.translate(0, 0.5, 0);
    this.aColor = new THREE.InstancedBufferAttribute(new Float32Array(n * 3), 3).setUsage(THREE.DynamicDrawUsage);
    this.aFx = new THREE.InstancedBufferAttribute(new Float32Array(n * 2), 2).setUsage(THREE.DynamicDrawUsage); // glow, cap fraction
    geo.setAttribute('aColor', this.aColor);
    geo.setAttribute('aFx', this.aFx);
    this.mat = new THREE.ShaderMaterial({
      uniforms: { uFade: { value: 0 }, uWarn: { value: WARN } },
      vertexShader: `
        attribute vec3 aColor; attribute vec2 aFx;
        varying vec3 vColor; varying vec3 vN; varying float vH; varying vec2 vFx; varying float vDist; varying float vWorldH;
        void main(){
          vColor = aColor; vN = normal; vH = position.y; vFx = aFx;
          vec4 wp = modelMatrix * instanceMatrix * vec4(position, 1.0);
          vWorldH = wp.y;
          vec4 mv = viewMatrix * wp;
          vDist = -mv.z;
          gl_Position = projectionMatrix * mv;
        }`,
      fragmentShader: `
        uniform float uFade; uniform vec3 uWarn;
        varying vec3 vColor; varying vec3 vN; varying float vH; varying vec2 vFx; varying float vDist; varying float vWorldH;
        void main(){
          float top = step(0.5, vN.y);
          float shade = top > 0.5 ? 1.12 : (abs(vN.x) > 0.5 ? 0.6 : 0.82);
          shade *= mix(0.5, 1.0, smoothstep(0.0, 1.0, vH));
          vec3 col = vColor * shade;
          float cap = vFx.y > 0.0 ? max(top, step(1.0 - vFx.y, vH)) : 0.0;
          col = mix(col, uWarn * (top > 0.5 ? 1.1 : 0.78), cap);
          col += vFx.x * (0.35 + 0.4 * top) * vec3(1.0);
          col = mix(col, vec3(0.03, 0.045, 0.09), smoothstep(90.0, 260.0, vDist) * 0.55);
          gl_FragColor = vec4(col, uFade);
        }`,
      transparent: true,
    });
    this.mesh = new THREE.InstancedMesh(geo, this.mat, n);
    this.mesh.instanceMatrix.setUsage(THREE.DynamicDrawUsage);
    this.mesh.frustumCulled = false;
    this.group.add(this.mesh);
    this.h = new Float32Array(n); this.hT = new Float32Array(n);
    this.col = new Float32Array(n * 3); this.colT = new Float32Array(n * 3);
    this.cap = new Float32Array(n);
    this._m4 = new THREE.Matrix4();
    for (let k = 0; k < n; k++) { this._setMatrix(k, 0); }
    this.mesh.instanceMatrix.needsUpdate = true;
  }

  _setMatrix(k, h) {
    const N = this.N, s = (k / N) | 0, t = k % N;
    const w = h > 0.004 ? 1 : 0;
    this._m4.makeScale(w, Math.max(h, 1e-4), w);
    this._m4.setPosition(this.X[s], 0, this.X[t]);
    this.mesh.setMatrixAt(k, this._m4);
  }

  _quad(x0, z0, x1, z1, y, color, opacity, additive = true) {
    const g = new THREE.BufferGeometry();
    g.setAttribute('position', new THREE.Float32BufferAttribute([x0, y, z0, x1, y, z0, x1, y, z1, x0, y, z1], 3));
    g.setIndex([0, 2, 1, 0, 3, 2]);
    const m = new THREE.MeshBasicMaterial({ color, transparent: true, opacity, depthWrite: false, side: THREE.DoubleSide, blending: additive ? THREE.AdditiveBlending : THREE.NormalBlending });
    const mesh = new THREE.Mesh(g, m);
    mesh.userData.op = opacity;
    return mesh;
  }

  _buildFloor() {
    const m = this.model, H = this.half, X = this.X;
    this.fadeMats = [];
    const reg = (obj) => { this.fadeMats.push(obj.material); obj.material.userData.op = obj.material.opacity; this.group.add(obj); return obj; };
    reg(this._quad(-H - 0.6, -H - 0.6, H + 0.6, H + 0.6, -0.03, 0x0a1022, 0.86, false));
    // class blocks and cell grid
    const blk = [], cell = [];
    for (const a of m.classes) {
      const a0 = X[a.ops[0].index] - 0.5, a1 = X[a.ops[a.ops.length - 1].index] + 0.5;
      for (const b of m.classes) {
        const b0 = X[b.ops[0].index] - 0.5, b1 = X[b.ops[b.ops.length - 1].index] + 0.5;
        blk.push(a0, 0, b0, a1, 0, b0, a1, 0, b0, a1, 0, b1, a1, 0, b1, a0, 0, b1, a0, 0, b1, a0, 0, b0);
        for (let i = 1; i < a.ops.length; i++) cell.push(a0 + i, 0, b0, a0 + i, 0, b1);
        for (let j = 1; j < b.ops.length; j++) cell.push(a0, 0, b0 + j, a1, 0, b0 + j);
      }
    }
    const lines = (arr, color, op) => {
      const g = new THREE.BufferGeometry();
      g.setAttribute('position', new THREE.Float32BufferAttribute(arr, 3));
      return reg(new THREE.LineSegments(g, new THREE.LineBasicMaterial({ color, transparent: true, opacity: op, depthWrite: false })));
    };
    lines(cell, 0x6f86c0, 0.07);
    lines(blk, 0x8fa6e0, 0.26);
    // diagonal marker
    const diag = [];
    for (const o of m.ops) { const x = X[o.index]; diag.push(x - 0.5, 0.005, x - 0.5, x + 0.5, 0.005, x + 0.5); }
    lines(diag, 0xffffff, 0.12);
    // class colour bars: front edge (sources) and left edge (targets)
    for (const c of m.classes) {
      const a0 = X[c.ops[0].index] - 0.5, a1 = X[c.ops[c.ops.length - 1].index] + 0.5;
      reg(this._quad(a0, H + 0.75, a1, H + 1.15, 0, new THREE.Color(c.color), 0.95, false));
      reg(this._quad(-H - 1.15, a0, -H - 0.75, a1, 0, new THREE.Color(c.color), 0.95, false));
    }
    // hover guides and the bands of the selected operator
    this.rowGuide = reg(this._quad(-H, -0.5, H, 0.5, 0.01, 0xffffff, 0.085));
    this.colGuide = reg(this._quad(-0.5, -H, 0.5, H, 0.01, 0xffffff, 0.085));
    this.rowBand = reg(this._quad(-H, -0.5, H, 0.5, 0.008, 0xffffff, 0.11));
    this.colBand = reg(this._quad(-0.5, -H, 0.5, H, 0.008, 0xffffff, 0.11));
    this.rowGuide.visible = this.colGuide.visible = this.rowBand.visible = this.colBand.visible = false;
    // selected cell
    const sq = new THREE.BufferGeometry();
    const r = 0.5;
    sq.setAttribute('position', new THREE.Float32BufferAttribute([-r, 0.02, -r, r, 0.02, -r, r, 0.02, r, -r, 0.02, r], 3));
    this.selBox = reg(new THREE.LineLoop(sq, new THREE.LineBasicMaterial({ color: 0xffffff, transparent: true, opacity: 0.95, depthWrite: false })));
    this.selBox.visible = false;
  }

  _buildLabels() {
    const m = this.model, H = this.half, X = this.X;
    for (const o of m.ops) {
      const col = this.labels.add('col:' + o.index, this.app.opHTML(o), 'mx-label mx-col');
      col.pos.set(X[o.index], 0, H + 1.6); col.anchor = 'r'; col.rot = -58; col.minScale = 0.55; col.maxScale = 1.3;
      col.el.style.setProperty('--c', o.color);
      const row = this.labels.add('row:' + o.index, this.app.opHTML(o), 'mx-label mx-row');
      row.pos.set(-H - 1.6, 0, X[o.index]); row.anchor = 'r'; row.rot = 0; row.minScale = 0.55; row.maxScale = 1.3;
      row.el.style.setProperty('--c', o.color);
    }
    this.clsCol = []; this.clsRow = [];
    m.classes.forEach((c, i) => {
      const mid = (X[c.ops[0].index] + X[c.ops[c.ops.length - 1].index]) / 2;
      const tex = c.id === 'LRRL' ? '(\\bar LR)(\\bar RL),\\ldots' : c.tex;
      const a = this.labels.add('ccol:' + c.id, this.app.tex(tex), 'cls-label mx-cls');
      a.far = H + 6.6 + (i % 2) * 2.6;
      a.pos.set(mid, 0, a.far); a.el.style.setProperty('--c', c.color); a.minScale = 0.6; a.maxScale = 1.15;
      const b = this.labels.add('crow:' + c.id, this.app.tex(tex), 'cls-label mx-cls');
      b.far = -H - 5.8;
      b.pos.set(b.far, 0, mid); b.el.style.setProperty('--c', c.color); b.minScale = 0.6; b.maxScale = 1.15; b.anchor = 'r';
      this.clsCol.push(a); this.clsRow.push(b);
    });
    const t1 = this.labels.add('title:col', 'source <b>C<sub>j</sub></b> &nbsp;→', 'mx-title');
    t1.pos.set(0, 0, H + 13.5);
    const t2 = this.labels.add('title:row', 'target <b>C<sub>i</sub></b>', 'mx-title');
    t2.pos.set(-H - 1.2, 0, -H - 2.6); t2.anchor = 'r';
    this.rowLabels = m.ops.map((o) => this.labels.items.get('row:' + o.index));
    this.colLabels = m.ops.map((o) => this.labels.items.get('col:' + o.index));
  }

  _bindEvents() {
    const cv = this.stage.canvas;
    const ray = new THREE.Raycaster(), ndc = new THREE.Vector2(), plane = new THREE.Plane(new THREE.Vector3(0, 1, 0), 0), hit = new THREE.Vector3();
    let down = null;
    const pick = (ev) => {
      const r = cv.getBoundingClientRect();
      ndc.set(((ev.clientX - r.left) / r.width) * 2 - 1, -((ev.clientY - r.top) / r.height) * 2 + 1);
      ray.setFromCamera(ndc, this.stage.camera);
      const hits = ray.intersectObject(this.mesh, false);
      if (hits.length) { const k = hits[0].instanceId; return [(k / this.N) | 0, k % this.N]; }
      if (ray.ray.intersectPlane(plane, hit)) {
        const s = this._nearest(hit.x), t = this._nearest(hit.z);
        if (s >= 0 && t >= 0) return [s, t];
      }
      return null;
    };
    cv.addEventListener('pointermove', (ev) => {
      if (!this.visible || ev.buttons) return;
      const p = pick(ev);
      const same = (p && this.hover && p[0] === this.hover[0] && p[1] === this.hover[1]) || (!p && !this.hover);
      if (!same) { this.hover = p; this._applyHover(); }
      if (p) this.app.showPairTipAt(p[0], p[1], ev.clientX, ev.clientY, this.layer); else this.app.hideTip();
      cv.style.cursor = p && this.model.entry(p[0], p[1]) ? 'pointer' : '';
    });
    cv.addEventListener('pointerleave', () => { if (this.hover) { this.hover = null; this._applyHover(); this.app.hideTip(); } });
    cv.addEventListener('pointerdown', (ev) => { down = [ev.clientX, ev.clientY]; });
    cv.addEventListener('pointerup', (ev) => {
      if (!this.visible || !down) return;
      const moved = Math.hypot(ev.clientX - down[0], ev.clientY - down[1]);
      down = null;
      if (moved > 5) return;
      const p = pick(ev);
      if (p && (this.model.entry(p[0], p[1]) || this.model.via(p[0], p[1]).length)) this.app.selectEdge(p);
    });
    cv.addEventListener('dblclick', (ev) => {
      if (!this.visible) return;
      const p = pick(ev);
      if (p) { this.app.setCenter(p[0]); this.app.setView('cone'); }
    });
  }

  _nearest(x) {
    let best = -1, bd = 0.62;
    for (let i = 0; i < this.N; i++) { const d = Math.abs(this.X[i] - x); if (d < bd) { bd = d; best = i; } }
    return best;
  }

  // ---------------------------------------------------------------------------------------------
  heightOf(size, flat) {
    if (this.heightMode === 'flat' || !this.model.hasSizes) return flat;
    if (!(size > 0)) return 0.3;
    return 0.3 + 5.4 * Math.min(1, Math.max(0, (Math.log10(size) + 7) / 6.5));
  }

  /** estimate of the size of the one-loop-squared entry: sum_k max|g1(s->k)| max|g1(k->t)| */
  sqEstimate(s, t) {
    const m = this.model, N = this.N;
    let est = 0, any = false, viaOther = false;
    for (let k = 0; k < N; k++) {
      if (m.passes(s, k, 1) && m.passes(k, t, 1)) { any = true; if (k !== s && k !== t) viaOther = true; est += m.E[s * N + k].s[1] * m.E[k * N + t].s[1]; }
    }
    return { any, viaOther, est };
  }

  refresh(instant = false) {
    const m = this.model, N = this.N, L = this.layer;
    for (let s = 0; s < N; s++) for (let t = 0; t < N; t++) {
      const k = s * N + t, e = m.E[k];
      let h = 0, c = C1, cap = 0;
      const p1 = m.passes(s, t, 1), p2 = m.passes(s, t, 2);
      if (L === 'both') {
        if (p1) { h = this.heightOf(e.s[1], 1.8); c = C1; } else if (p2) { h = this.heightOf(e.s[2], 0.8); c = C2; }
        if (h && p2 && e.unv.length) cap = 1;
      } else if (L === '1') { if (p1) { h = this.heightOf(e.s[1], 1.8); c = C1; } }
      else if (L === '2') { if (p2) { h = this.heightOf(e.s[2], 1.2); c = C2; if (e.unv.length) cap = 1; } }
      else {
        const q = this.sqEstimate(s, t);
        if (q.any) {
          if (p1) { h = this.heightOf(q.est, 0.7); c = C1DIM; }
          else { h = this.heightOf(q.est, 1.8); c = CC; }
        } else if (p2 && s !== t) { h = 0.14; c = C2DIM; }
      }
      this.hT[k] = h;
      this.colT.set([c.r, c.g, c.b], k * 3);
      this.cap[k] = cap && h > 0 ? Math.min(0.5, 0.22 / h) : 0;
    }
    if (instant) { this.h.set(this.hT); this.col.set(this.colT); }
    this.animating = 1.6;
    this._applyHover();
  }

  setLayer(l) { this.layer = l; this.refresh(); }
  setHeightMode(h) { this.heightMode = h; this.refresh(); }
  setCenter(i) { this.center = i; this._applyBands(); }
  setSelection(pair) { this.sel = pair; this._applyBands(); }

  _applyBands() {
    const X = this.X, c = this.center;
    if (c >= 0) {
      const col = new THREE.Color(this.model.ops[c].color);
      this.rowBand.visible = this.colBand.visible = true;
      this.rowBand.position.z = X[c]; this.colBand.position.x = X[c];
      this.rowBand.material.color.copy(col); this.colBand.material.color.copy(col);
    }
    this.selBox.visible = !!this.sel;
    if (this.sel) this.selBox.position.set(X[this.sel[0]], 0, X[this.sel[1]]);
    this._applyHover();
  }

  _applyHover() {
    const N = this.N, fx = this.aFx.array;
    for (let k = 0; k < N * N; k++) { fx[k * 2] = 0; fx[k * 2 + 1] = this.cap[k]; }
    const h = this.hover;
    this.rowGuide.visible = this.colGuide.visible = !!h;
    if (h) {
      fx[(h[0] * N + h[1]) * 2] = 1;
      this.colGuide.position.x = this.X[h[0]]; this.rowGuide.position.z = this.X[h[1]];
    }
    if (this.sel) fx[(this.sel[0] * N + this.sel[1]) * 2] = Math.max(fx[(this.sel[0] * N + this.sel[1]) * 2], 0.6);
    this.aFx.needsUpdate = true;
    this._labelState();
    this.app.onHoverOp(h ? h[0] : -1, h ? h[1] : -1);
  }

  _labelState() {
    const h = this.hover, s = this.sel, c = this.center;
    this.model.ops.forEach((o, i) => {
      const colOn = (h && h[0] === i) || (s && s[0] === i), rowOn = (h && h[1] === i) || (s && s[1] === i);
      this.colLabels[i].el.classList.toggle('on', !!colOn); this.rowLabels[i].el.classList.toggle('on', !!rowOn);
      this.colLabels[i].el.classList.toggle('ctr', c === i); this.rowLabels[i].el.classList.toggle('ctr', c === i);
      this.colLabels[i].force = colOn || c === i; this.rowLabels[i].force = rowOn || c === i;
    });
  }

  show(v) {
    this.visible = v;
    if (v) { this.group.visible = true; this.labels.root.style.display = ''; }
    else { this.hover = null; }
  }

  frame(dt) {
    const fT = this.visible ? 1 : 0;
    if (this.fade !== fT) {
      this.fade += Math.sign(fT - this.fade) * Math.min(Math.abs(fT - this.fade), dt * 3.5);
      this.mat.uniforms.uFade.value = this.fade;
      this.mat.transparent = this.fade < 1;
      this.mat.depthWrite = this.fade > 0.5;
      for (const mt of this.fadeMats) mt.opacity = mt.userData.op * this.fade;
      this.labels.root.style.opacity = this.fade;
      if (this.fade <= 0 && !this.visible) { this.group.visible = false; this.labels.root.style.display = 'none'; }
    }
    if (!this.group.visible) return;
    if (this.animating > 0) {
      this.animating -= dt;
      const k = this.animating <= 0 ? 1 : 1 - Math.exp(-dt * 7);
      const n = this.N * this.N, h = this.h, hT = this.hT, c = this.col, cT = this.colT, ca = this.aColor.array;
      for (let i = 0; i < n; i++) {
        h[i] += (hT[i] - h[i]) * k;
        this._setMatrix(i, h[i]);
      }
      for (let i = 0; i < n * 3; i++) { c[i] += (cT[i] - c[i]) * k; ca[i] = c[i]; }
      this.mesh.instanceMatrix.needsUpdate = true;
      this.aColor.needsUpdate = true;
      this.mesh.computeBoundingSphere();
    }
    // semantic zoom: operator labels only when the rows are far enough apart on screen
    const st = this.stage, a = { x: 0, y: 0, z: 0 }, b = { x: 0, y: 0, z: 0 };
    const mid = this.N >> 1;
    let rowPitch = 0, colPitch = 0;
    if (st.project(this.rowLabels[mid].pos, a) && st.project(this.rowLabels[mid + 1].pos, b)) rowPitch = Math.hypot(a.x - b.x, a.y - b.y);
    if (st.project(this.colLabels[mid].pos, a) && st.project(this.colLabels[mid + 1].pos, b)) colPitch = Math.hypot(a.x - b.x, a.y - b.y);
    const rowAll = rowPitch > 13.5, colAll = colPitch > 15;
    for (let i = 0; i < this.N; i++) {
      this.rowLabels[i].hidden = !(rowAll || this.rowLabels[i].force);
      this.colLabels[i].hidden = !(colAll || this.colLabels[i].force);
      this.rowLabels[i].scale = rowAll ? 1 : 1.05; this.colLabels[i].scale = colAll ? 1 : 1.05;
    }
    this.labels.update();
  }
}
