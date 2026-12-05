// Inspector panel: operator card and anomalous-dimension entries.
import { groupEntry, groupTeX, entryLaTeX, entryMathematica, loopFactorTeX } from './notation.js';

const TERM_BUDGET = 36; // terms shown before "show all"

export function fmtSize(v) {
  if (!(v > 0)) return '0';
  const e = Math.floor(Math.log10(v));
  const m = v / Math.pow(10, e);
  if (e >= -2 && e <= 1) return v.toPrecision(2).replace(/\.?0+$/, '');
  return `${m.toFixed(1)}·10<sup>${e < 0 ? '−' : ''}${Math.abs(e)}</sup>`;
}

const WARN_SVG = '<svg class="warn-ic" viewBox="0 0 16 16" aria-hidden="true"><path d="M8 1.6 15 14H1L8 1.6Z" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"/><path d="M8 6.2v4" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/><circle cx="8" cy="12" r=".9" fill="currentColor"/></svg>';
export { WARN_SVG };

/** attach the flavour indices p r (s t) of an operator with n indices to its symbol */
export function withIdx(tex, n) {
  if (!n) return tex;
  const idx = 'prst'.slice(0, n);
  return /\^\{[^}]*\}$/.test(tex) ? tex.replace(/\}$/, `\\,${idx}}`) : `${tex}^{${idx}}`;
}

export class Panel {
  constructor(root, model, app) {
    this.root = root; this.model = model; this.app = app;
    this.useMatrix = true;
    this.expanded = new Set();
    root.addEventListener('click', (ev) => this._click(ev));
  }

  _click(ev) {
    const b = ev.target.closest('[data-act]');
    if (!b) return;
    const act = b.dataset.act, app = this.app;
    if (act === 'edge') app.selectEdge([+b.dataset.s, +b.dataset.t]);
    else if (act === 'center') { app.setCenter(+b.dataset.op); if (b.dataset.keep !== '1') app.selectEdge(null); }
    else if (act === 'card') app.selectEdge(null);
    else if (act === 'view') app.setView(b.dataset.view);
    else if (act === 'notation') { this.useMatrix = b.dataset.v === 'matrix'; this.render(); }
    else if (act === 'expand') { this.expanded.add(b.dataset.k); this.render(); }
    else if (act === 'collapse') { this.expanded.delete(b.dataset.k); this.render(); }
    else if (act === 'copy') this._copy(b);
    else if (act === 'help') app.openHelp(b.dataset.sec);
  }

  _copy(b) {
    const [s, t] = this.pair;
    const m = this.model, e = m.entry(s, t), L = +b.dataset.l;
    const terms = m.terms(e, L);
    let text;
    if (b.dataset.fmt === 'tex') {
      const groups = groupEntry(terms, e.src.id, e.tgt.n, (id) => m.op[id].tex, this.useMatrix);
      text = entryLaTeX(groups, L);
    } else text = entryMathematica(terms, e.src.id, L);
    this.app.copy(text, b);
  }

  // ---------------------------------------------------------------------------------------------
  render() {
    const { center, edge } = this.app.state;
    this.pair = edge;
    const top = this.root.scrollTop;
    const sameView = this._lastKey === (edge ? edge.join('>') : 'op' + center);
    this.root.innerHTML = edge ? this._entry(edge[0], edge[1]) : this._card(center);
    this._lastKey = edge ? edge.join('>') : 'op' + center;
    this.root.scrollTop = sameView ? top : 0;
  }

  _opChip(i, s, t) {
    // chip for operator i that selects the entry s -> t
    const m = this.model, o = m.ops[i], e = m.entry(s, t);
    const k = m.kind(s, t);
    const warn = e && e.unv.length && m.A[2][s * m.N + t] ? WARN_SVG : '';
    return `<button class="pchip k${k}" data-act="edge" data-s="${s}" data-t="${t}" data-op="${i}" style="--c:${o.color}" title="click: show the entry">${this.app.opHTML(o)}${warn}</button>`;
  }

  _list(title, ids, pairOf, cls) {
    const m = this.model;
    if (!ids.length) return '';
    const sorted = ids.slice().sort((a, b) => {
      const ea = m.entry(...pairOf(a)), eb = m.entry(...pairOf(b));
      return m.size(eb) - m.size(ea) || a - b;
    });
    return `<div class="sub ${cls}"><span class="dot"></span>${title} <span class="count">${ids.length}</span></div>
      <div class="chips">${sorted.map((i) => this._opChip(i, ...pairOf(i))).join('')}</div>`;
  }

  _card(c) {
    const m = this.model, app = this.app, o = m.ops[c];
    const nb = m.neighbours(c);
    const self = m.entry(c, c);
    const n1 = self ? m.A[1][c * m.N + c] : 0, n2 = self ? m.A[2][c * m.N + c] : 0;
    const idx = o.n === 0 ? 'no flavour indices' : o.n === 2 ? 'flavour indices <i>p r</i>' : 'flavour indices <i>p r s t</i>';
    const selfWarn = self && self.unv.length && n2 ? `<span class="warn-inline">${WARN_SVG} two-loop part not cross-checked</span>` : '';
    return `
      <div class="p-head" style="--c:${o.color}">
        <div class="eyebrow"><span class="cls-pill">${app.tex(o.cls.tex)}</span><span class="muted">${o.cls.long}</span></div>
        <h2>${app.tex(o.tex, true)}</h2>
        <div class="opdef">${app.tex(withIdx(o.otex, o.n) + '\\;=\\;' + o.def)}</div>
        <div class="meta">${o.herm ? (o.n ? 'Hermitian coefficient' : 'real coefficient') : 'complex coefficient (+ h.c.)'} · ${idx}</div>
      </div>
      <div class="p-sec">
        <div class="sec-title">Self-running</div>
        ${self && (n1 || n2) ? `<button class="rowbtn" data-act="edge" data-s="${c}" data-t="${c}">
            <span>${app.tex(o.tex + '\\to ' + o.tex)}</span>
            <span class="muted">${n1 ? `<i class="d1"></i>${n1} one-loop` : ''}${n1 && n2 ? ' · ' : ''}${n2 ? `<i class="d2"></i>${n2} two-loop` : ''} terms</span>
            <span class="chev">›</span></button>${selfWarn}` : '<div class="muted">none with the current couplings</div>'}
      </div>
      <div class="p-sec">
        <div class="sec-title"><span class="arrow up">↑</span> Runs into <span class="muted">· ${nb.out1.length + nb.out2.length} operators</span></div>
        ${this._list('at one loop', nb.out1, (i) => [c, i], 'l1')}
        ${this._list('first at two loops', nb.out2, (i) => [c, i], 'l2')}
        ${nb.out1.length + nb.out2.length ? '' : '<div class="muted">nothing with the current couplings and threshold</div>'}
      </div>
      <div class="p-sec">
        <div class="sec-title"><span class="arrow dn">↑</span> Generated by <span class="muted">· ${nb.in1.length + nb.in2.length} operators</span></div>
        ${this._list('at one loop', nb.in1, (i) => [i, c], 'l1')}
        ${this._list('first at two loops', nb.in2, (i) => [i, c], 'l2')}
        ${nb.in1.length + nb.in2.length ? '' : '<div class="muted">nothing with the current couplings and threshold</div>'}
      </div>
      <div class="p-foot muted">Chips are ordered by size${m.hasSizes ? ' (largest flavour element at μ = M<sub>t</sub>)' : ''}. Click a chip for the entry.</div>`;
  }

  _formula(e, L, key) {
    const m = this.model, app = this.app;
    const all = e.t[L] ? e.t[L].length : 0;
    const terms = m.terms(e, L);
    if (!terms.length) return all ? `<div class="muted small">All ${all} terms vanish with the couplings that are switched off.</div>` : '';
    const opTeX = (id) => m.op[id].tex;
    const groups = groupEntry(terms, e.src.id, e.tgt.n, opTeX, this.useMatrix);
    const open = this.expanded.has(key);
    let budget = open ? Infinity : TERM_BUDGET, shown = 0;
    const lines = [];
    const single = groups.length === 1;
    groups.forEach((g, gi) => {
      if (budget <= 0) return;
      const sign = g.sign < 0 ? '-' : gi ? '+' : '';
      if (g.items.length === 1) {
        let body = groupTeX(g);
        let neg = g.sign < 0;
        if (body.startsWith('-\\,')) { neg = !neg; body = body.slice(3); }
        lines.push(`<div class="f-line"><span class="t">${app.tex((neg ? '-\\,' : gi ? '+\\,' : '') + body)}</span></div>`);
        budget--; shown++;
        return;
      }
      const bare = !g.mono && single;
      const parts = [];
      const head = sign + (sign ? '\\,' : '') + (g.mono ? g.mono + '\\,' : '') + (bare ? '' : '\\big[');
      const items = g.items.slice(0, Math.max(1, budget));
      items.forEach((it, i) => {
        const tex = (i === 0 ? head : '') + (it.sign < 0 ? '-\\,' : i ? '+\\,' : '') + it.tex + (i === g.items.length - 1 && !bare ? '\\,\\big]' : '');
        parts.push(`<span class="t">${app.tex(tex)}</span>`);
      });
      if (items.length < g.items.length) parts.push('<span class="t muted">+ …</span>');
      budget -= items.length; shown += items.length;
      lines.push(`<div class="f-line">${parts.join(' ')}</div>`);
    });
    const lhsTex = `\\dfrac{d${withIdx(e.tgt.tex, e.tgt.n)}}{d\\ln\\mu}`;
    const more = shown < terms.length
      ? `<button class="linkbtn" data-act="expand" data-k="${key}">Show all ${terms.length} terms</button>`
      : open && terms.length > TERM_BUDGET ? `<button class="linkbtn" data-act="collapse" data-k="${key}">Show fewer</button>` : '';
    const lensNote = terms.length < all ? `<div class="muted small">${terms.length} of ${all} terms survive the coupling lens.</div>` : '';
    return `<div class="formula">
        <div class="f-head">${app.tex(lhsTex + '\\;\\supset\\;' + loopFactorTeX(L).replace('\\frac', '\\dfrac') + '\\,\\Big(')}</div>
        <div class="f-body">${lines.join('')}</div>
        <div class="f-tail">${app.tex('\\Big)')}</div>
      </div>${lensNote}${more}`;
  }

  _unvBanner(e) {
    return `<div class="banner warn">
      <div class="b-title">${WARN_SVG} Two-loop part not cross-checked</div>
      <div class="b-text">This entry belongs to a class of diagrams whose γ<sub>5</sub> reading-point prescription could not be verified (Table 3 of the paper). It <em>may</em> contain an ambiguous contribution; the one-loop part is unaffected.</div>
      ${e.unv.map((r) => `<div class="b-rule"><b>${r.fig}</b> · ${this.app.tex(r.from + '\\to ' + r.to)} · Sec. ${r.sec}<br><span class="muted">${r.prescription}.</span> ${r.text}</div>`).join('')}
    </div>`;
  }

  _entry(s, t) {
    const m = this.model, app = this.app;
    const e = m.entry(s, t), S = m.ops[s], T = m.ops[t];
    const N = m.N, n1 = m.A[1][s * N + t], n2 = m.A[2][s * N + t];
    const c = app.state.center;
    const key = s + '>' + t;
    const via = s !== t ? m.via(s, t) : [];
    const sizes = m.hasSizes && e ? `<div class="sizes" title="Largest explicit-flavour element of this block of the anomalous dimension matrix at μ = M_t, including the loop factor">
        <span class="muted">largest flavour element at μ = M<sub>t</sub></span>
        ${e.t[1] ? `<span class="sz"><i class="d1"></i>${fmtSize(e.s[1])}</span>` : ''}${e.t[2] ? `<span class="sz"><i class="d2"></i>${fmtSize(e.s[2])}</span>` : ''}</div>` : '';
    const btn = (L, fmt, label) => `<button class="mini" data-act="copy" data-l="${L}" data-fmt="${fmt}" title="Copy the ${L === 1 ? 'one' : 'two'}-loop entry as ${fmt === 'tex' ? 'LaTeX' : 'Mathematica (Matchete notation)'}">${label}</button>`;
    const block = (L) => {
      const n = L === 1 ? n1 : n2, all = e && e.t[L] ? e.t[L].length : 0;
      if (!all) return L === 1 && e ? `<div class="p-sec loop l1"><div class="sec-title"><i class="d1"></i> One loop</div><div class="muted">No one-loop mixing: this entry first appears at two loops.</div></div>` : '';
      return `<div class="p-sec loop l${L}">
        <div class="sec-title"><i class="d${L}"></i> ${L === 1 ? 'One loop' : 'Two loops'} <span class="muted">· ${n}${n < all ? ' of ' + all : ''} term${all === 1 ? '' : 's'}</span>
          <span class="grow"></span>${n ? btn(L, 'tex', 'LaTeX') + btn(L, 'wl', 'Mathematica') : ''}</div>
        ${L === 2 && e.unv.length ? this._unvBanner(e) : ''}
        ${this._formula(e, L, key + ':' + L)}
      </div>`;
    };
    const viaHTML = via.length ? `<div class="p-sec">
        <div class="sec-title"><i class="dc"></i> Two one-loop steps <span class="muted">· via ${via.length} operator${via.length === 1 ? '' : 's'}</span></div>
        <div class="muted small">${app.tex(S.tex + '\\to X\\to ' + T.tex)}: chains that contribute at order ${app.tex('(\\gamma^{(1)})^2')}. Click an intermediate operator to see both legs.</div>
        <div class="chips">${via.map((k) => `<button class="pchip kc" data-act="center" data-op="${k}" style="--c:${m.ops[k].color}">${app.opHTML(m.ops[k])}</button>`).join('')}</div>
      </div>` : '';
    const self = s === t;
    return `
      <div class="p-head entry">
        <button class="back" data-act="card">‹ ${app.opHTML(m.ops[c])}</button>
        <h2 class="pair"><span style="--c:${S.color}" class="opname">${app.tex(S.tex, true)}</span><span class="to">→</span><span style="--c:${T.color}" class="opname">${app.tex(T.tex, true)}</span></h2>
        <div class="meta">${self ? 'self-running' : `how ${app.tex(S.tex)} feeds the running of ${app.tex(T.tex)}`}</div>
        <div class="opdefs">
          <div class="opdef small" style="--c:${S.color}">${app.tex(withIdx(S.otex, S.n) + '=' + S.def)}</div>
          ${self ? '' : `<div class="opdef small" style="--c:${T.color}">${app.tex(withIdx(T.otex, T.n) + '=' + T.def)}</div>`}
        </div>
        ${sizes}
        <div class="actions">
          ${s !== c ? `<button class="mini" data-act="center" data-keep="1" data-op="${s}">Center on ${app.opHTML(S)}</button>` : ''}
          ${t !== c && !self ? `<button class="mini" data-act="center" data-keep="1" data-op="${t}">Center on ${app.opHTML(T)}</button>` : ''}
          <span class="grow"></span>
          <span class="seg tiny" title="How flavour contractions are written">
            <button data-act="notation" data-v="matrix" class="${this.useMatrix ? 'on' : ''}">matrix</button><button data-act="notation" data-v="index" class="${this.useMatrix ? '' : 'on'}">indices</button>
          </span>
        </div>
      </div>
      ${e ? block(1) + block(2) : `<div class="p-sec"><div class="muted">No direct mixing up to two loops.</div></div>`}
      ${viaHTML}
      <div class="p-foot muted small">${app.tex('\\beta_C = dC/d\\ln\\mu')}. Flavour indices ${app.tex('p,r,s,t')} are those of the target; repeated indices are summed. <button class="linkbtn" data-act="help" data-sec="conv">Conventions</button></div>`;
  }
}
