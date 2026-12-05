// SMEFT ADM Atlas: application shell (state, controls, tooltips, routing).
import katex from 'katex';
import { Model, decodeEmbedded, ALL_COUPLINGS } from './data.js';
import { COUPLING_BITS } from './notation.js';
import { Stage, THREE } from './scene.js';
import { ConeView, LOOP_COLORS } from './cone.js';
import { MatrixView, LAYERS } from './matrix.js';
import { Panel, fmtSize, WARN_SVG } from './panel.js';
import { helpHTML } from './help.js';

const $ = (s, r = document) => r.querySelector(s);
const el = (tag, cls, html) => { const e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; return e; };

const CONE_MODES = [
  { id: '1', label: 'One loop', title: 'Only mixing that is present at one loop' },
  { id: '12', label: 'Leading order', title: 'Every mixing at the loop order where it first appears. Inner cone: present at one loop (its two-loop part is in the entry). Outer cone: first appears at two loops' },
  { id: 'chain', label: 'One-loop chains', title: 'Two consecutive one-loop steps: what is reached at order (γ⁽¹⁾)²' },
];
const LENS = [
  { id: 'gY', tex: 'g_Y' }, { id: 'gL', tex: 'g_L' }, { id: 'gs', tex: 'g_s' }, { id: 'lam', tex: '\\lambda' },
  { id: 'Yu', tex: 'Y_u' }, { id: 'Yd', tex: 'Y_d' }, { id: 'Ye', tex: 'Y_e' },
];
const LENS_PRESETS = [
  { label: 'all', mask: ALL_COUPLINGS }, { label: 'gauge', mask: 7 }, { label: 'QCD', mask: 4 }, { label: 'Yukawa', mask: 112 }, { label: 'no Yukawa', mask: 15 },
];

class App {
  constructor(model) {
    this.model = model;
    this.texCache = new Map();
    this.state = { view: 'cone', center: model.op.cH.index, edge: null, mode: '12', layer: 'both' };
    this.stage = new Stage($('#gl'));
    this.cone = new ConeView(this.stage, model, $('#labels-cone'), this);
    this.matrix = new MatrixView(this.stage, model, $('#labels-matrix'), this);
    this.panel = new Panel($('#panel'), model, this);
    this.stage.onFrame((dt, t) => { this.cone.frame(dt, t); this.matrix.frame(dt, t); });
    this._buildTop(); this._buildLeft(); this._buildModebar(); this._buildHelp(); this._bindGlobal();
    this._layout();
    window.addEventListener('resize', () => this._layout());
    const fromHash = this._readHash();
    this.cone.mode = this.state.mode;
    this.cam = { cone: this.cone.home(), matrix: this.matrix.home() };
    this.stage.camera.position.copy(this.cam[this.state.view].pos);
    this.stage.controls.target.copy(this.cam[this.state.view].target);
    this.apply(true);
    if (!fromHash) this.stage.controls.autoRotate = true;
    this.stage.start();
    document.body.classList.add('ready');
  }

  // ---------------------------------------------------------------------------------------------
  tex(src, big = false) {
    const key = (big ? 'B' : 'I') + src;
    let h = this.texCache.get(key);
    if (h === undefined) {
      try { h = katex.renderToString(src, { throwOnError: false, output: 'html', maxExpand: 1e6, strict: 'ignore' }); }
      catch (e) { h = `<code>${src}</code>`; }
      this.texCache.set(key, h);
    }
    return h;
  }

  opHTML(op) { return this.tex(op.tex); }

  // ---------------------------------------------------------------------------------------------
  // state changes
  setCenter(i, push = true) {
    if (i === this.state.center) return;
    this.state.center = i;
    if (this.state.edge && this.state.edge[0] !== i && this.state.edge[1] !== i) this.state.edge = null;
    this.apply(false, push);
  }

  selectEdge(pair, push = true) {
    this.state.edge = pair;
    if (pair && this.state.view === 'matrix' && pair[0] !== this.state.center && pair[1] !== this.state.center) this.state.center = pair[0];
    this.apply(false, push);
    if (pair) document.body.classList.remove('right-closed'), this._layout();
  }

  setView(v) {
    if (v === this.state.view) return;
    const st = this.stage;
    this.cam[this.state.view] = { pos: st.camera.position.clone(), target: st.controls.target.clone() };
    this.state.view = v;
    st.controls.autoRotate = false;
    st.flyTo(this.cam[v].pos, this.cam[v].target, 1.1);
    this.apply(false, true);
  }

  resetView() {
    const h = this[this.state.view].home();
    this.stage.controls.autoRotate = false;
    this.stage.flyTo(h.pos, h.target, 0.9);
  }

  setMode(m) {
    const refit = (m === 'chain') !== (this.state.mode === 'chain');
    this.state.mode = m; this.apply(false, true);
    if (refit && this.state.view === 'cone') this.resetView();   // the second floor needs a wider frame
  }
  setLayer(l) { this.state.layer = l; this.apply(false, true); }

  apply(initial = false, push = false) {
    const s = this.state, m = this.model;
    this.hideTip();
    document.body.dataset.view = s.view;
    this.cone.show(s.view === 'cone'); this.matrix.show(s.view === 'matrix');
    this.stage.controls.maxPolarAngle = s.view === 'matrix' ? Math.PI * 0.47 : Math.PI;
    this.cone.setMode(s.mode);
    this.cone.setCenter(s.center);
    this.cone.setSelection(s.edge);
    if (this.matrix.layer !== s.layer) this.matrix.setLayer(s.layer);
    this.matrix.setCenter(s.center);
    this.matrix.setSelection(s.edge);
    this.panel.render();
    // controls
    document.querySelectorAll('#tabs button').forEach((b) => b.classList.toggle('on', b.dataset.view === s.view));
    document.querySelectorAll('#palette .op').forEach((b) => b.classList.toggle('on', +b.dataset.op === s.center));
    document.querySelectorAll('#mode-cone button').forEach((b) => b.classList.toggle('on', b.dataset.mode === s.mode));
    document.querySelectorAll('#mode-matrix button[data-layer]').forEach((b) => b.classList.toggle('on', b.dataset.layer === s.layer));
    $('#hint').innerHTML = s.view === 'cone'
      ? '<b>drag</b> rotate · <b>scroll</b> zoom · <b>click</b> an operator for its entry · <b>double-click</b> to recentre'
      : '<b>drag</b> rotate · <b>scroll</b> zoom · <b>click</b> a tower for its entry · <b>double-click</b> opens its source in the light cone';
    document.title = `${this._plain(m.ops[s.center])} · SMEFT ADM Atlas`;
    this._writeHash(push && !initial);
  }

  _plain(op) { return op.id.replace(/^c/, 'C_'); }

  refreshData() {
    // after a change of the coupling lens or the threshold
    this.cone.refresh(); this.matrix.refresh(); this.panel.render();
    this._syncLens();
    this._writeHash(false);
  }

  // ---------------------------------------------------------------------------------------------
  // URL hash:  #cone/cuH/cHG>cuH?mode=chain&layer=2&lens=127&thr=-5
  _writeHash(push) {
    const s = this.state, m = this.model;
    let h = `#${s.view}/${m.ops[s.center].id}`;
    if (s.edge) h += `/${m.ops[s.edge[0]].id}>${m.ops[s.edge[1]].id}`;
    const q = [];
    if (s.mode !== '12') q.push('mode=' + s.mode);
    if (s.layer !== 'both') q.push('layer=' + s.layer);
    if (m.lens !== ALL_COUPLINGS) q.push('lens=' + m.lens);
    if (m.threshold > 0) q.push('thr=' + Math.log10(m.threshold).toFixed(2));
    if (q.length) h += '?' + q.join('&');
    if (h === this._hash) return;
    this._hash = h;
    try { if (push) history.pushState(null, '', h); else history.replaceState(null, '', h); } catch (e) { /* file:// in some browsers */ }
  }

  _readHash() {
    const raw = decodeURIComponent(location.hash || '');
    if (raw.length < 2) return false;
    const [path, query] = raw.slice(1).split('?');
    const parts = path.split('/');
    const s = this.state, m = this.model;
    if (parts[0] === 'cone' || parts[0] === 'matrix') s.view = parts[0];
    if (parts[1] && m.op[parts[1]]) s.center = m.op[parts[1]].index;
    s.edge = null;
    if (parts[2]) { const [a, b] = parts[2].split('>'); if (m.op[a] && m.op[b]) s.edge = [m.op[a].index, m.op[b].index]; }
    const q = Object.fromEntries((query || '').split('&').filter(Boolean).map((kv) => kv.split('=')));
    s.mode = CONE_MODES.some((x) => x.id === q.mode) ? q.mode : '12';
    s.layer = LAYERS.some((x) => x.id === q.layer) ? q.layer : 'both';
    const lens = q.lens ? (+q.lens & ALL_COUPLINGS) : ALL_COUPLINGS;
    const thr = q.thr ? Math.pow(10, +q.thr) : 0;
    if (lens !== m.lens || thr !== m.threshold) { m.threshold = thr; m.setLens(lens); this.cone.refresh(); this.matrix.refresh(); this._syncLens(); }
    this._hash = location.hash;
    return true;
  }

  // ---------------------------------------------------------------------------------------------
  _buildTop() {
    const tabs = $('#tabs');
    tabs.innerHTML = `<button data-view="cone" title="One operator, its sources and its targets (key 1)"><svg viewBox="0 0 20 20"><path d="M3 3h14L10 10 17 17H3l7-7L3 3Z" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"/></svg>Light cone</button>
      <button data-view="matrix" title="The whole anomalous dimension matrix (key 2)"><svg viewBox="0 0 20 20"><path d="M3 17V9h3v8M8.5 17V4h3v13M14 17v-6h3v6" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"/></svg>Matrix</button>`;
    tabs.addEventListener('click', (ev) => { const b = ev.target.closest('button'); if (b) this.setView(b.dataset.view); });
    // search
    const inp = $('#search'), box = $('#search-results');
    const keys = this.model.ops.map((o) => {
      const plain = o.tex.replace(/\\tilde\s*\{?([A-Z])\}?/g, '$1~').replace(/\\ell/g, 'l').replace(/\\parallel/g, '1').replace(/\\times/g, '2').replace(/[\\{}_^()\s]/g, '').replace(/^C/, '').toLowerCase();
      return { o, keys: [o.id.toLowerCase(), o.id.slice(1).toLowerCase(), plain, plain.replace(/~/g, 't'), o.cls.name.toLowerCase(), o.cls.long] };
    });
    let cur = [], active = 0;
    const show = () => {
      const q = inp.value.trim().toLowerCase().replace(/^c_?/, (x) => (inp.value.trim().length > x.length ? '' : x));
      if (!q) { box.hidden = true; return; }
      cur = keys.map((k) => {
        let sc = 0;
        k.keys.forEach((s, i) => { if (s === q) sc = Math.max(sc, 100 - i); else if (s.startsWith(q)) sc = Math.max(sc, 60 - i); else if (s.includes(q)) sc = Math.max(sc, 25 - i); });
        return { o: k.o, sc };
      }).filter((x) => x.sc > 0).sort((a, b) => b.sc - a.sc || a.o.index - b.o.index).slice(0, 9);
      active = 0;
      box.innerHTML = cur.length ? cur.map((x, i) => `<button class="sr ${i === 0 ? 'act' : ''}" data-op="${x.o.index}" style="--c:${x.o.color}"><span class="sr-l">${this.opHTML(x.o)}</span><span class="sr-id">${x.o.id}</span><span class="sr-c">${this.tex(x.o.cls.tex)}</span></button>`).join('') : '<div class="sr-none">no operator matches</div>';
      box.hidden = false;
    };
    const choose = (i) => { if (i == null) return; this.setCenter(i); this.selectEdge(null); inp.value = ''; box.hidden = true; inp.blur(); };
    inp.addEventListener('input', show);
    inp.addEventListener('focus', show);
    inp.addEventListener('blur', () => setTimeout(() => { box.hidden = true; }, 150));
    inp.addEventListener('keydown', (ev) => {
      if (ev.key === 'Enter' && cur.length) choose(cur[active].o.index);
      else if (ev.key === 'ArrowDown' || ev.key === 'ArrowUp') {
        ev.preventDefault();
        if (!cur.length) return;
        active = (active + (ev.key === 'ArrowDown' ? 1 : cur.length - 1)) % cur.length;
        box.querySelectorAll('.sr').forEach((b, i) => b.classList.toggle('act', i === active));
      } else if (ev.key === 'Escape') { inp.value = ''; box.hidden = true; inp.blur(); }
      ev.stopPropagation();
    });
    box.addEventListener('mousedown', (ev) => { const b = ev.target.closest('.sr'); if (b) { ev.preventDefault(); choose(+b.dataset.op); } });
    $('#btn-help').addEventListener('click', () => this.openHelp());
    $('#btn-left').addEventListener('click', () => { document.body.classList.toggle('left-closed'); this._layout(); });
    $('#btn-right').addEventListener('click', () => { document.body.classList.toggle('right-closed'); this._layout(); });
  }

  _buildLeft() {
    const m = this.model;
    // operator palette
    const pal = $('#palette');
    pal.innerHTML = m.classes.map((c) => `<div class="pal-class" style="--c:${c.color}">
        <div class="pal-title"><span class="swatch"></span>${this.tex(c.tex)}<span class="muted">${c.long}</span></div>
        <div class="pal-ops">${c.ops.map((o) => `<button class="op" data-op="${o.index}" title="${o.id}">${this.opHTML(o)}</button>`).join('')}</div>
      </div>`).join('');
    pal.addEventListener('click', (ev) => { const b = ev.target.closest('.op'); if (b) { this.setCenter(+b.dataset.op); this.selectEdge(null); } });
    pal.addEventListener('mouseover', (ev) => { const b = ev.target.closest('.op'); if (b) this.showOpTip(+b.dataset.op, b, 'right'); });
    pal.addEventListener('mouseout', () => this.hideTip());
    // coupling lens
    const lens = $('#lens');
    lens.innerHTML = `<div class="lens-row">${LENS.map((l) => `<button class="lens-b on" data-id="${l.id}" title="Switch ${l.id} on or off">${this.tex(l.tex)}</button>`).join('')}</div>
      <div class="presets">${LENS_PRESETS.map((p) => `<button class="preset" data-mask="${p.mask}">${p.label}</button>`).join('')}</div>
      <div class="muted small" id="lens-note"></div>`;
    lens.addEventListener('click', (ev) => {
      const b = ev.target.closest('button');
      if (!b) return;
      let mask = m.lens;
      if (b.dataset.mask) mask = +b.dataset.mask; else mask ^= COUPLING_BITS[b.dataset.id];
      m.setLens(mask);
      this.refreshData();
    });
    // threshold
    const thr = $('#thr');
    if (!m.hasSizes) $('#thr-box').hidden = true;
    thr.addEventListener('input', () => {
      const v = +thr.value;
      m.threshold = v <= +thr.min ? 0 : Math.pow(10, v);
      m.setLens(m.lens);
      this.refreshData();
    });
    this._syncLens();
    $('#legend').innerHTML = `
      <div class="lg"><span class="ln l1"></span>mixing present at one loop</div>
      <div class="lg"><span class="ln l2"></span>first appears at two loops</div>
      <div class="lg"><span class="ln lc"></span>second one-loop step (chains)</div>
      <div class="lg"><span class="wi">${WARN_SVG}</span>two-loop part not cross-checked</div>
      <div class="lg muted">Pulses run from the source to the target${m.hasSizes ? '; width and height follow the largest flavour element at μ = M<sub>t</sub>' : ''}.</div>`;
  }

  _syncLens() {
    const m = this.model;
    document.querySelectorAll('.lens-b').forEach((b) => b.classList.toggle('on', !!(m.lens & COUPLING_BITS[b.dataset.id])));
    document.querySelectorAll('.preset').forEach((b) => b.classList.toggle('on', +b.dataset.mask === m.lens));
    const off = LENS.filter((l) => !(m.lens & COUPLING_BITS[l.id]));
    $('#lens-note').innerHTML = off.length ? `${off.map((l) => this.tex(l.tex)).join(', ')} set to zero: terms containing ${off.length > 1 ? 'them' : 'it'} are dropped.` : 'Switch couplings off to see which mixing survives.';
    document.body.classList.toggle('lens-active', m.lens !== ALL_COUPLINGS);
    const thr = $('#thr');
    thr.value = m.threshold > 0 ? Math.log10(m.threshold) : thr.min;
    $('#thr-val').innerHTML = m.threshold > 0 ? '&lt; ' + fmtSize(m.threshold) : 'off';
  }

  _buildModebar() {
    const mc = $('#mode-cone'), mm = $('#mode-matrix');
    mc.innerHTML = CONE_MODES.map((x) => `<button data-mode="${x.id}" title="${x.title}">${x.label}</button>`).join('');
    $('#btn-fit').addEventListener('click', () => this.resetView());
    mc.addEventListener('click', (ev) => { const b = ev.target.closest('button'); if (b) this.setMode(b.dataset.mode); });
    mm.innerHTML = `<span class="seg">${LAYERS.map((x) => `<button data-layer="${x.id}" title="${x.title}">${x.label}</button>`).join('')}</span>
      ${this.model.hasSizes ? '<span class="seg"><button data-h="size" class="on" title="Tower height: largest flavour element at μ = M_t (logarithmic)">height: size</button><button data-h="flat" title="Uniform heights: structure only">flat</button></span>' : ''}
      <span class="seg"><button data-cam="top" title="Look straight down">top view</button><button data-cam="persp" title="Perspective view">3D</button></span>`;
    mm.addEventListener('click', (ev) => {
      const b = ev.target.closest('button');
      if (!b) return;
      if (b.dataset.layer) this.setLayer(b.dataset.layer);
      else if (b.dataset.h) { this.matrix.setHeightMode(b.dataset.h); mm.querySelectorAll('[data-h]').forEach((x) => x.classList.toggle('on', x === b)); }
      else { const h = this.matrix.home(b.dataset.cam === 'top'); this.stage.flyTo(h.pos, h.target, 1.0); }
    });
  }

  _buildHelp() {
    const h = $('#help');
    h.innerHTML = helpHTML(this);
    h.addEventListener('click', (ev) => { if (ev.target === h || ev.target.closest('[data-close]')) h.hidden = true; });
  }

  openHelp(sec) {
    const h = $('#help');
    h.hidden = false;
    const t = sec && $('#help-' + sec);
    if (t) t.scrollIntoView(); else $('.modal-body', h).scrollTop = 0;
  }

  _bindGlobal() {
    window.addEventListener('keydown', (ev) => {
      if (ev.target.tagName === 'INPUT' || ev.metaKey || ev.ctrlKey || ev.altKey) return;
      const k = ev.key;
      if (k === '/') { ev.preventDefault(); $('#search').focus(); }
      else if (k === 'Escape') { if (!$('#help').hidden) $('#help').hidden = true; else if (this.state.edge) this.selectEdge(null); }
      else if (k === '1') this.setView('cone');
      else if (k === '2') this.setView('matrix');
      else if (k === '?') this.openHelp();
      else if (k === 'r' || k === 'R') this.stage.controls.autoRotate = !this.stage.controls.autoRotate;
      else if (k === '0' || k === 'f' || k === 'F') this.resetView();
      else if (k === 'm' || k === 'M') {
        if (this.state.view === 'cone') { const i = CONE_MODES.findIndex((x) => x.id === this.state.mode); this.setMode(CONE_MODES[(i + 1) % CONE_MODES.length].id); }
        else { const i = LAYERS.findIndex((x) => x.id === this.state.layer); this.setLayer(LAYERS[(i + 1) % LAYERS.length].id); }
      }
    });
    window.addEventListener('popstate', () => { if (this._readHash()) this.apply(true); });
    window.addEventListener('hashchange', () => { if (location.hash !== this._hash && this._readHash()) this.apply(true); });
    const stop = () => { this.stage.controls.autoRotate = false; };
    this.stage.canvas.addEventListener('pointerdown', stop);
    this.stage.canvas.addEventListener('wheel', stop, { passive: true });
    for (const id of ['#labels-cone', '#labels-matrix']) {
      const root = $(id);
      root.addEventListener('wheel', (ev) => { ev.preventDefault(); this.stage.canvas.dispatchEvent(new WheelEvent('wheel', ev)); }, { passive: false });
      root.addEventListener('pointerdown', stop);
    }
  }

  _layout() {
    const b = document.body;
    const w = window.innerWidth;
    b.classList.toggle('narrow', w < 1180);
    const left = b.classList.contains('left-closed') ? 0 : $('#left').offsetWidth + 16;
    const right = b.classList.contains('right-closed') ? 0 : $('#right').offsetWidth + 16;
    const pads = w < 900 ? { left: 0, right: 0, top: 56, bottom: 60 } : { left, right, top: 56, bottom: 56 };
    this.stage.setPads(pads);
    const mid = pads.left + (w - pads.left - pads.right) / 2;
    $('#modebar').style.left = mid + 'px';
    $('#hint').style.left = mid + 'px';
    $('#cap-up').style.left = mid + 'px'; $('#cap-dn').style.left = mid + 'px';
  }

  // ---------------------------------------------------------------------------------------------
  // tooltips
  _pairTipHTML(s, t, ctx) {
    const m = this.model, e = m.entry(s, t), S = m.ops[s], T = m.ops[t], N = m.N;
    const n1 = m.A[1][s * N + t], n2 = m.A[2][s * N + t];
    const rows = [];
    const sz = (L) => (m.hasSizes && e && e.s[L] > 0 ? `<span class="tip-sz">${fmtSize(e.s[L])}</span>` : '');
    if (n1) rows.push(`<div class="tip-row"><i class="d1"></i>one loop · ${n1} term${n1 > 1 ? 's' : ''}${sz(1)}</div>`);
    if (n2) rows.push(`<div class="tip-row"><i class="d2"></i>two loops · ${n2} term${n2 > 1 ? 's' : ''}${sz(2)}</div>`);
    if (!n1 && !n2) rows.push(`<div class="tip-row muted">${e ? 'vanishes with the couplings switched off' : 'no direct mixing up to two loops'}</div>`);
    if (s !== t && (ctx === 'chain' || ctx === 'sq' || (!n1 && !n2))) {
      const via = m.via(s, t);
      if (via.length) rows.push(`<div class="tip-row"><i class="dc"></i>two one-loop steps via ${via.length <= 4 ? via.map((k) => this.opHTML(m.ops[k])).join(', ') : via.length + ' operators'}</div>`);
    }
    if (e && e.unv.length && n2) rows.push(`<div class="tip-row warn">${WARN_SVG} two-loop part not cross-checked</div>`);
    return `<div class="tip-h">${s === t ? this.tex(S.tex) + ' <span class="muted">self-running</span>' : this.tex(S.tex + '\\;\\to\\;' + T.tex)}</div>${rows.join('')}`;
  }

  showPairTip(s, t, anchor, ctx) { this._tip(this._pairTipHTML(s, t, ctx), anchor.getBoundingClientRect()); }
  showPairTipAt(s, t, x, y, ctx) { this._tip(this._pairTipHTML(s, t, ctx), { left: x, right: x, top: y - 6, bottom: y + 14, width: 0 }); }

  showOpTip(i, anchor, side) {
    const o = this.model.ops[i];
    this._tip(`<div class="tip-h">${this.tex(o.otex + '\\;=\\;' + o.def)}</div><div class="tip-row muted">${this.tex(o.cls.tex)} · ${o.cls.long}</div>`, anchor.getBoundingClientRect(), side);
  }

  _tip(html, r, side) {
    const tip = $('#tip');
    tip.innerHTML = html;
    tip.hidden = false;
    const tw = tip.offsetWidth, th = tip.offsetHeight;
    let x, y;
    if (side === 'right') { x = r.right + 10; y = r.top + (r.bottom - r.top) / 2 - th / 2; }
    else { x = (r.left + r.right) / 2 - tw / 2; y = r.top - th - 10; if (y < 60) y = r.bottom + 12; }
    x = Math.max(8, Math.min(window.innerWidth - tw - 8, x));
    y = Math.max(8, Math.min(window.innerHeight - th - 8, y));
    tip.style.transform = `translate(${Math.round(x)}px,${Math.round(y)}px)`;
  }

  hideTip() { $('#tip').hidden = true; }

  onHoverOp(i, j = -1) {
    if (this._hl === i + ',' + j) return;
    this._hl = i + ',' + j;
    document.querySelectorAll('#palette .op').forEach((b) => b.classList.toggle('hl', +b.dataset.op === i || +b.dataset.op === j));
  }

  async copy(text, btn) {
    let ok = false;
    try { await navigator.clipboard.writeText(text); ok = true; } catch (e) {
      const ta = el('textarea'); ta.value = text; ta.style.position = 'fixed'; ta.style.opacity = '0';
      document.body.appendChild(ta); ta.select();
      try { ok = document.execCommand('copy'); } catch (e2) { ok = false; }
      ta.remove();
    }
    const toast = $('#toast');
    toast.textContent = ok ? 'Copied to the clipboard' : 'Copying is not permitted here';
    toast.classList.add('show');
    clearTimeout(this._tt);
    this._tt = setTimeout(() => toast.classList.remove('show'), 1600);
    if (btn && ok) { btn.classList.add('done'); setTimeout(() => btn.classList.remove('done'), 900); }
  }
}

async function boot() {
  const status = $('#boot-status');
  try {
    const raw = await decodeEmbedded($('#adm-data'));
    if (document.fonts && document.fonts.ready) await Promise.race([document.fonts.ready, new Promise((r) => setTimeout(r, 1500))]);
    window.atlas = new App(new Model(raw));
  } catch (e) {
    console.error(e);
    status.textContent = 'Could not start: ' + e.message;
    status.classList.add('err');
  }
}
boot();
