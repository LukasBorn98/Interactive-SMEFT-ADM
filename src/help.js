// Text of the help / about dialog.
import { fmtSize } from './panel.js';

export function helpHTML(app) {
  const m = app.model, t = (s) => app.tex(s), st = m.meta.stats;
  const ref = m.ref;
  const rules = m.rules.map((r) => `<tr><td>${t(r.from + '\\to ' + r.to)}</td><td>${r.fig}</td><td>${r.count ? r.count + ' entries marked' : 'no entry in the data'}</td></tr>`).join('');
  const refRows = ref ? `
    <tr><td>${t('g_Y,\\; g_L,\\; g_s')}</td><td>${ref.gY}, ${ref.gL}, ${ref.gs}</td></tr>
    <tr><td>${t('\\lambda')}</td><td>${ref.lambda} &nbsp;<span class="muted">(${t('V\\supset\\tfrac{\\lambda}{2}(H^\\dagger H)^2')})</span></td></tr>
    <tr><td>${t('m_{u,c,t}')}</td><td>${ref.mUp.join(', ')} GeV</td></tr>
    <tr><td>${t('m_{d,s,b}')}</td><td>${ref.mDown.join(', ')} GeV</td></tr>
    <tr><td>${t('m_{e,\\mu,\\tau}')}</td><td>${ref.mLep.join(', ')} GeV</td></tr>
    <tr><td>CKM</td><td>Wolfenstein ${t('\\lambda, A, \\bar\\rho, \\bar\\eta')} = ${ref.Wolfenstein.join(', ')}; up basis</td></tr>` : '';
  return `<div class="modal-card">
    <div class="modal-head"><h2>SMEFT ADM Atlas</h2><button class="icon" data-close title="Close (Esc)">✕</button></div>
    <div class="modal-body">
      <p class="lead">An interactive map of how the ${m.N} dimension-six operators of the SMEFT mix under renormalization-group running, at one and two loops, in the Mainz basis.
      Data: L. Born, J. Fuentes-Martín, A. E. Thomsen, <a href="https://arxiv.org/abs/2601.19974" target="_blank" rel="noopener"><i>Next-to-Leading Order Running in the SMEFT</i>, arXiv:2601.19974</a>.</p>

      <h3 id="help-read">Two views of the same matrix</h3>
      <div class="cols">
        <div><h4>Light cone</h4>
          <p>One operator sits at the apex. <b>Below</b> it are the operators that generate it, <b>above</b> it the operators it runs into; the pulses on the lines travel upwards, from source to target.</p>
          <p>In the mode <i>Leading order</i>, every mixing is shown at the loop order where it first appears: the <span class="k1">inner, steep cone</span> holds the mixing that is present at one loop (its two-loop part is in the entry), the <span class="k2">outer, flat cone</span> the mixing that first appears at two loops. Every operator class keeps its compass direction, whichever operator is at the apex.</p>
          <p><i>One-loop chains</i> adds a second floor: the operators reached by a second one-loop step, i.e. the pattern of ${t('(\\gamma^{(1)})^2')}. A violet ring marks operators that are reached <em>only</em> through a chain.</p></div>
        <div><h4>Matrix</h4>
          <p>The full ${m.N}×${m.N} anomalous dimension matrix as a skyline: columns are sources, rows are targets, grouped by operator class. The layer <i>leading order</i> shows every entry at the loop order where it first appears, like the light cone; switch to ${t('\\gamma^{(1)}')}, ${t('\\gamma^{(2)}')} or the pattern of ${t('(\\gamma^{(1)})^2')} to see what two loops add.</p>
          <p>In the ${t('(\\gamma^{(1)})^2')} layer, violet towers are reached only through a chain of two one-loop steps, and flat blue tiles are two-loop entries that have <em>no</em> one-loop-squared counterpart.</p></div>
      </div>
      <table class="keys">
        <tr><td><b>click</b> an operator / a tower</td><td>the entry, typeset, with <i>copy as LaTeX</i> and <i>copy as Mathematica</i></td></tr>
        <tr><td><b>double-click</b> (or shift-click)</td><td>put that operator at the apex</td></tr>
        <tr><td><b>drag</b>, <b>scroll</b>, right-drag</td><td>rotate, zoom, pan</td></tr>
        <tr><td><kbd>/</kbd></td><td>search an operator (try <code>Hq</code>, <code>uG</code>, <code>HGt</code>, <code>dipoles</code>)</td></tr>
        <tr><td><kbd>1</kbd> <kbd>2</kbd> &nbsp; <kbd>M</kbd> &nbsp; <kbd>R</kbd> &nbsp; <kbd>Esc</kbd></td><td>switch view · cycle the mode or layer · auto-rotate · back to the operator card</td></tr>
        <tr><td>browser back / forward</td><td>previous operator; the address (after <code>#</code>) identifies the current view and can be shared</td></tr>
      </table>

      <h3>Coupling lens</h3>
      <p>Switching a coupling off sets it to zero everywhere: terms that contain it are dropped from the graph, the matrix and the displayed entries. Use it to see, for example, which mixing is pure QCD, or what survives without Yukawa couplings. Note that the gauge couplings are part of the operator definitions in the Mainz basis (below), so the lens refers to the Mainz-normalised coefficients.</p>

      <h3 id="help-size">Sizes</h3>
      ${m.hasSizes ? `<p>Line widths, tower heights and the ordering of lists follow one number per entry: the largest explicit-flavour element of that block of the anomalous dimension matrix at ${t('\\mu = M_t')}, i.e. the contribution of ${t('C_b')} to ${t('dC_a/d\\ln\\mu')} including the loop factor, ${t('\\gamma^{(1)}/16\\pi^2')} and ${t('\\gamma^{(2)}/(16\\pi^2)^2')}. It is meant as a rough indication of importance, not as a prediction: the scale is logarithmic and the Standard Model inputs are not run.</p>
      <table class="ref">${refRows}</table>
      <p class="muted small">${t('\\overline{\\text{MS}}')} couplings and running masses at ${t('\\mu=M_t=173.1')} GeV from Huang &amp; Zhou, arXiv:2009.04851 (${t('y_f=\\sqrt2\\,m_f/246\\,\\text{GeV}')}); CKM from PDG 2024, not run. Elements below ${fmtSize(1e-14)} are treated as zero. The height of the ${t('(\\gamma^{(1)})^2')} towers is the estimate ${t('\\sum_k \\max|\\gamma^{(1)}_{ik}|\\,\\max|\\gamma^{(1)}_{kj}|')}. The sizes do not react to the coupling lens.</p>` : '<p class="muted">No size information was built into this file.</p>'}

      <h3 id="help-conv">Conventions</h3>
      <ul>
        <li>${t('\\beta_C = dC/d\\ln\\mu')}. An entry ${t('C_j\\to C_i')} is the set of terms of ${t('\\beta_{C_i}')} that are linear in ${t('C_j')} or in its conjugate; the ${t('L')}-loop terms carry ${t('1/(16\\pi^2)^L')}.</li>
        <li><b>Mainz basis</b> (Tables 1 and 2 of the paper): ${t('(\\parallel)')} and ${t('(\\times)')} denote parallel and crossed index contractions, not singlet and triplet. ${t('O_{HD}^{(\\parallel)}')} replaces ${t('Q_{H\\Box}')}, ${t('O_{HD}^{(\\times)}')} is the Warsaw ${t('Q_{HD}')}, and ${t('O_{\\ell uqe}')} replaces ${t('Q_{\\ell equ}^{(3)}')}.</li>
        <li>One gauge coupling per field strength is part of every ${t('X^3')}, ${t('X^2H^2')} and ${t('\\psi^2XH')} operator, and SU(2) generators ${t('t^I')} replace the Pauli matrices. Hover an operator to see its definition.</li>
        <li>Flavour: ${t('p,r,s,t')} are the indices of the target coefficient, repeated indices are summed. In <i>matrix</i> notation, Yukawa matrices and two-index coefficients that are contracted with each other are written as matrix products and traces, e.g. ${t('(Y_u Y_u^\\dagger C_{uH})^{pr}')}; <i>indices</i> shows every contraction explicitly. Both forms are checked numerically against the input for every term.</li>
        <li>Not shown: terms quadratic in the Weinberg operator (${st.excluded.weinberg_squared} terms), the running of the Standard Model couplings and ${t('\\theta')}-terms, and baryon-number-violating operators.</li>
      </ul>

      <h3 id="help-unv">Two-loop entries that are not cross-checked</h3>
      <p>The calculation uses an anticommuting ${t('\\gamma_5')}. ${t('\\gamma_5')}-odd traces then depend on the reading point, which the paper fixes by a prescription (Sec. 3.2). The prescription was verified for most diagram classes, but not for those of Table 3. They only affect two-loop entries; these are marked with ${t('\\triangle')} and an orange-red cap. The paper names classes of operators, not individual terms, so a marked entry <em>may</em> contain an ambiguous contribution.</p>
      <table class="ref"><tr><th>class</th><th>diagrams</th><th></th></tr>${rules}</table>

      <h3>About this file</h3>
      <p>${st.edges_total} off-diagonal entries (${st.edges_one_loop} present at one loop, ${st.edges_two_loop_only} first at two loops), ${st.self_running} self-running entries, ${st.terms_kept.toLocaleString('en')} terms. Built ${m.meta.built} from <code>${m.meta.source}</code>.
      This is a single self-contained HTML file: it works offline and can be passed on as it is.</p>
      <p class="muted small">Rendering: three.js (MIT) and KaTeX (MIT); typeface Inter (SIL OFL). Source and build scripts: <a href="https://github.com/LukasBorn98/Interactive-SMEFT-ADM" target="_blank" rel="noopener">github.com/LukasBorn98/Interactive-SMEFT-ADM</a>.</p>
    </div>
  </div>`;
}
