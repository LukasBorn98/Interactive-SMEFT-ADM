# SMEFT ADM Atlas

**A 3D, interactive map of the one- and two-loop anomalous dimension matrix of the dimension-six SMEFT (Mainz basis), in one HTML file.**

Open [`dist/SMEFT-ADM-Atlas.html`](dist/SMEFT-ADM-Atlas.html) in a browser. That file is the whole thing: no installation, no server, no internet connection. Send it by e-mail or put it on a web page.

> The earlier Mathematica implementation (the *SMEFT ADM Explorer* notebook) lives on the branch [`mathematica`](../../tree/mathematica).

![Light cone of C_uH](screenshots/light-cone.png)

The data are the flavour-generic beta functions of Born, Fuentes-Martín and Thomsen, [Next-to-Leading Order Running in the SMEFT](https://arxiv.org/abs/2601.19974).

## Two views of the same matrix

**Light cone.** One operator sits at the apex. Below it are the operators that generate it, above it the operators it runs into; the pulses on the lines travel from source to target. In the mode *Leading order*, every mixing is shown at the loop order where it first appears: the inner, steep cone (gold) holds the mixing that is present at one loop (its two-loop part is in the entry), the outer, flat cone (blue, dashed) the mixing that first appears at two loops. Every operator class keeps its compass direction, whichever operator is at the apex. The mode *One-loop chains* adds a second floor with the operators reached by a second one-loop step; a violet ring marks those that are reached only through a chain.

**Matrix.** The full 59×59 matrix as a skyline: columns are sources, rows are targets, grouped by operator class. The layers show every entry at its leading order (as in the light cone), γ<sup>(1)</sup>, γ<sup>(2)</sup>, or the pattern of (γ<sup>(1)</sup>)<sup>2</sup>.

| Matrix | One-loop chains |
|---|---|
| ![](screenshots/matrix.png) | ![](screenshots/chains.png) |

## Using it

| Do this | To get this |
|---|---|
| Click an operator (cone) or a tower (matrix) | the entry C<sub>j</sub> → C<sub>i</sub>, typeset, with *copy as LaTeX* and *copy as Mathematica* |
| Double-click (or shift-click) an operator | put it at the apex |
| Drag, scroll, right-drag | rotate, zoom, pan |
| `/` | search an operator (`Hq`, `uG`, `HGt`, `dipoles`) |
| `1` `2` · `M` · `0` · `R` · `Esc` · `?` | switch view · cycle mode or layer · reset the camera · auto-rotate · back to the operator card · help |
| **Coupling lens** | set couplings to zero: terms that contain them disappear from the graph, the matrix and the entries (e.g. *QCD* or *no Yukawa*) |
| **Hide small mixing** | drop entries below a size threshold |
| Browser back / forward, the address after `#` | history; the address identifies the current view and can be shared |

Entries are written in matrix notation where possible (products and traces of Yukawa matrices); the toggle *indices* shows every flavour index explicitly.

**Sizes.** Line widths, tower heights and the order of lists follow one number per entry: the largest explicit-flavour element of that block at μ = M<sub>t</sub> (up basis), taken from the explicit-flavour data of the Mathematica explorer (branch `mathematica`). They are rough size estimates. The help dialog (`?`) lists the reference point.

**Entries that are not cross-checked.** The two-loop parts of the entries of Table 3 of the paper (γ<sub>5</sub> reading-point prescription not verified) carry an orange-red warning triangle in the cone, a cap of the same colour on their tower, and a warning box above the two-loop entry.

![Warning for C_uG → C_HG~](screenshots/unverified.png)

**Conventions.** β = dC/d ln μ. An entry C<sub>j</sub> → C<sub>i</sub> is the part of β<sub>C<sub>i</sub></sub> that is linear in C<sub>j</sub> or its conjugate. p, r, s, t are the free flavour indices of the target; repeated indices are summed. Terms quadratic in the Weinberg operator and the running of the SM couplings are not shown.

**Browsers.** Any current desktop browser with WebGL (Chrome, Edge, Firefox ≥ 113, Safari ≥ 16.4).

## Rebuilding

Needs Python 3 and Node.js (≥ 18); Mathematica is not needed.

```
python3 build_data.py     # Input files/SMEFT_beta_functions.m  ->  data/adm.json
npm install               # three.js, KaTeX, esbuild (once)
npm run build             # ->  dist/SMEFT-ADM-Atlas.html
npm test                  # notation check and end-to-end test in headless Chrome
```

| File | Purpose |
|---|---|
| `build_data.py`, `operators.py` | parse the beta functions (Mathematica InputForm) into entries; operator table and the classes of Table 3 |
| `Input files/SMEFT_beta_functions.m` | the flavour-generic one- and two-loop beta functions (input) |
| `data/adm.json` | the parsed entries; `data/flavour_pairmax.json`: the sizes, exported once from `FlavorADMData.wxf` (branch `mathematica`) |
| `src/` | the application: `data.js` (model), `notation.js` (typesetting), `cone.js`, `matrix.js`, `scene.js` (three.js), `panel.js`, `main.js` |
| `build.mjs` | bundles code, fonts and data into the single HTML file |
| `tests/check_notation.mjs` | every one of the 27,517 terms: the matrix notation is compared numerically with the index contraction, and every LaTeX string is rendered |
| `tests/smoke.mjs` | opens the built file offline in headless Chrome and clicks through it (set `CHROME` to the browser binary if it is not found) |
| `tests/export_mathematica.mjs`, `tests/roundtrip.wls` | optional, needs Mathematica: the sum of all *copy as Mathematica* outputs per target is compared numerically with the original beta functions (`npm run roundtrip`) |

The file bundles [three.js](https://threejs.org) (MIT), [KaTeX](https://katex.org) (MIT) and the [Inter](https://rsms.me/inter/) typeface (SIL Open Font License).
