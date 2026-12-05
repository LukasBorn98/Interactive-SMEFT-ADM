"""Operator table of the Mainz basis (Tables 1 and 2 of arXiv:2601.19974) and the list of
two-loop entries that are not cross-checked (Table 3, Sec. 3.2.8).

Everything here is transcribed by hand from the paper; nothing is computed.
"""

# class id, short name (plain text), TeX name
CLASSES = [
    {"id": "X3", "name": "X³", "tex": r"X^3", "long": "triple gauge"},
    {"id": "H6", "name": "H⁶", "tex": r"H^6", "long": "Higgs self-coupling"},
    {"id": "H4D2", "name": "H⁴D²", "tex": r"H^4D^2", "long": "Higgs kinetic"},
    {"id": "X2H2", "name": "X²H²", "tex": r"X^2H^2", "long": "Higgs-gauge"},
    {"id": "psi2H3", "name": "ψ²H³", "tex": r"\psi^2H^3", "long": "Yukawa-like"},
    {"id": "psi2XH", "name": "ψ²XH", "tex": r"\psi^2XH", "long": "dipoles"},
    {"id": "psi2H2D", "name": "ψ²H²D", "tex": r"\psi^2H^2D", "long": "Higgs-current"},
    {"id": "LLLL", "name": "(L̄L)(L̄L)", "tex": r"(\bar LL)(\bar LL)", "long": "four-fermion"},
    {"id": "RRRR", "name": "(R̄R)(R̄R)", "tex": r"(\bar RR)(\bar RR)", "long": "four-fermion"},
    {"id": "LLRR", "name": "(L̄L)(R̄R)", "tex": r"(\bar LL)(\bar RR)", "long": "four-fermion"},
    {"id": "LRRL", "name": "(L̄R)(R̄L), (L̄R)(L̄R)", "tex": r"(\bar LR)(\bar RL),\,(\bar LR)(\bar LR)", "long": "scalar four-fermion"},
]

PAR = r"(\parallel)"
CROSS = r"(\times)"
HH = r"(H^\dagger H)"
DLR = r"\overset{\leftrightarrow}{D}_{\!\mu}"


def _op(id_, cls, sub, sup, definition, nidx=0, herm=True):
    tex = "C_{" + sub + "}" + ("^{" + sup + "}" if sup else "")
    otex = "O_{" + sub + "}" + ("^{" + sup + "}" if sup else "")
    return {"id": id_, "cls": cls, "tex": tex, "otex": otex, "def": definition, "n": nidx, "herm": herm}


def _cur(f1, f2=None):
    f2 = f2 or f1
    return rf"(\bar {f1}^p\gamma_\mu {f2}^r)"


def _cur2(f1, f2=None):
    f2 = f2 or f1
    return rf"(\bar {f1}^s\gamma^\mu {f2}^t)"


L, Q, E, U, D = r"\ell", "q", "e", "u", "d"

OPERATORS = [
    # ---- X^3
    _op("cG", "X3", "G", "", r"g_s^3 f^{ABC}\, G_\mu^{A\nu} G_\nu^{B\rho} G_\rho^{C\mu}"),
    _op("cGt", "X3", r"\tilde G", "", r"g_s^3 f^{ABC}\, \tilde G_\mu^{A\nu} G_\nu^{B\rho} G_\rho^{C\mu}"),
    _op("cW", "X3", "W", "", r"g_L^3 f^{IJK}\, W_\mu^{I\nu} W_\nu^{J\rho} W_\rho^{K\mu}"),
    _op("cWt", "X3", r"\tilde W", "", r"g_L^3 f^{IJK}\, \tilde W_\mu^{I\nu} W_\nu^{J\rho} W_\rho^{K\mu}"),
    # ---- H^6
    _op("cH", "H6", "H", "", HH + "^3"),
    # ---- H^4 D^2
    _op("cHD1", "H4D2", "HD", PAR, HH + r"(D_\mu H^\dagger D^\mu H)"),
    _op("cHD2", "H4D2", "HD", CROSS, r"H_i^* H^j\, D_\mu H_j^*\, D^\mu H^i"),
    # ---- X^2 H^2
    _op("cHG", "X2H2", "HG", "", r"g_s^2 " + HH + r"\, G^{A\mu\nu} G^A_{\mu\nu}"),
    _op("cHGt", "X2H2", r"H\tilde G", "", r"g_s^2 " + HH + r"\, G^{A\mu\nu} \tilde G^A_{\mu\nu}"),
    _op("cHW", "X2H2", "HW", "", r"g_L^2 " + HH + r"\, W^{I\mu\nu} W^I_{\mu\nu}"),
    _op("cHWt", "X2H2", r"H\tilde W", "", r"g_L^2 " + HH + r"\, W^{I\mu\nu} \tilde W^I_{\mu\nu}"),
    _op("cHB", "X2H2", "HB", "", r"g_Y^2 " + HH + r"\, B^{\mu\nu} B_{\mu\nu}"),
    _op("cHBt", "X2H2", r"H\tilde B", "", r"g_Y^2 " + HH + r"\, B^{\mu\nu} \tilde B_{\mu\nu}"),
    _op("cHWB", "X2H2", "HWB", "", r"g_Y g_L (H^\dagger t^I H)\, B^{\mu\nu} W^I_{\mu\nu}"),
    _op("cHWtB", "X2H2", r"H\tilde WB", "", r"g_Y g_L (H^\dagger t^I H)\, B^{\mu\nu} \tilde W^I_{\mu\nu}"),
    # ---- psi^2 H^3
    _op("ceH", "psi2H3", "eH", "", HH + r"(\bar\ell^p e^r H)", 2, False),
    _op("cuH", "psi2H3", "uH", "", HH + r"(\bar q^p u^r \tilde H)", 2, False),
    _op("cdH", "psi2H3", "dH", "", HH + r"(\bar q^p d^r H)", 2, False),
    # ---- psi^2 X H
    _op("ceW", "psi2XH", "eW", "", r"g_L (\bar\ell^p \sigma^{\mu\nu} e^r\, t^I H)\, W^I_{\mu\nu}", 2, False),
    _op("ceB", "psi2XH", "eB", "", r"g_Y (\bar\ell^p \sigma^{\mu\nu} e^r H)\, B_{\mu\nu}", 2, False),
    _op("cuG", "psi2XH", "uG", "", r"g_s (\bar q^p \sigma^{\mu\nu} T^A u^r \tilde H)\, G^A_{\mu\nu}", 2, False),
    _op("cuW", "psi2XH", "uW", "", r"g_L (\bar q^p \sigma^{\mu\nu} u^r\, t^I \tilde H)\, W^I_{\mu\nu}", 2, False),
    _op("cuB", "psi2XH", "uB", "", r"g_Y (\bar q^p \sigma^{\mu\nu} u^r \tilde H)\, B_{\mu\nu}", 2, False),
    _op("cdG", "psi2XH", "dG", "", r"g_s (\bar q^p \sigma^{\mu\nu} T^A d^r H)\, G^A_{\mu\nu}", 2, False),
    _op("cdW", "psi2XH", "dW", "", r"g_L (\bar q^p \sigma^{\mu\nu} d^r\, t^I H)\, W^I_{\mu\nu}", 2, False),
    _op("cdB", "psi2XH", "dB", "", r"g_Y (\bar q^p \sigma^{\mu\nu} d^r H)\, B_{\mu\nu}", 2, False),
    # ---- psi^2 H^2 D
    _op("cHl1", "psi2H2D", r"H\ell", PAR, rf"i(H^\dagger {DLR} H)(\bar\ell^p\gamma^\mu\ell^r)", 2),
    _op("cHl2", "psi2H2D", r"H\ell", CROSS, rf"i(H_i^* {DLR} H^j)(\bar\ell_j^p\gamma^\mu\ell^{{ir}})", 2),
    _op("cHe", "psi2H2D", "He", "", rf"i(H^\dagger {DLR} H)(\bar e^p\gamma^\mu e^r)", 2),
    _op("cHq1", "psi2H2D", "Hq", PAR, rf"i(H^\dagger {DLR} H)(\bar q^p\gamma^\mu q^r)", 2),
    _op("cHq2", "psi2H2D", "Hq", CROSS, rf"i(H_i^* {DLR} H^j)(\bar q_j^p\gamma^\mu q^{{ir}})", 2),
    _op("cHu", "psi2H2D", "Hu", "", rf"i(H^\dagger {DLR} H)(\bar u^p\gamma^\mu u^r)", 2),
    _op("cHd", "psi2H2D", "Hd", "", rf"i(H^\dagger {DLR} H)(\bar d^p\gamma^\mu d^r)", 2),
    _op("cHud", "psi2H2D", "Hud", "", r"i(\tilde H^\dagger D_\mu H)(\bar u^p\gamma^\mu d^r)", 2, False),
    # ---- (LL)(LL)
    _op("cll", "LLLL", r"\ell\ell", "", _cur(L) + _cur2(L), 4),
    _op("cqq1", "LLLL", "qq", PAR, _cur(Q) + _cur2(Q), 4),
    _op("cqq2", "LLLL", "qq", CROSS, r"(\bar q_i^p\gamma_\mu q^{jr})(\bar q_j^s\gamma^\mu q^{it})", 4),
    _op("clq1", "LLLL", r"\ell q", PAR, _cur(L) + _cur2(Q), 4),
    _op("clq2", "LLLL", r"\ell q", CROSS, r"(\bar\ell_i^p\gamma_\mu \ell^{jr})(\bar q_j^s\gamma^\mu q^{it})", 4),
    # ---- (RR)(RR)
    _op("cee", "RRRR", "ee", "", _cur(E) + _cur2(E), 4),
    _op("cuu", "RRRR", "uu", "", _cur(U) + _cur2(U), 4),
    _op("cdd", "RRRR", "dd", "", _cur(D) + _cur2(D), 4),
    _op("ceu", "RRRR", "eu", "", _cur(E) + _cur2(U), 4),
    _op("ced", "RRRR", "ed", "", _cur(E) + _cur2(D), 4),
    _op("cud1", "RRRR", "ud", PAR, _cur(U) + _cur2(D), 4),
    _op("cud2", "RRRR", "ud", CROSS, r"(\bar u_a^p\gamma_\mu u^{br})(\bar d_b^s\gamma^\mu d^{at})", 4),
    # ---- (LL)(RR)
    _op("cle", "LLRR", r"\ell e", "", _cur(L) + _cur2(E), 4),
    _op("clu", "LLRR", r"\ell u", "", _cur(L) + _cur2(U), 4),
    _op("cld", "LLRR", r"\ell d", "", _cur(L) + _cur2(D), 4),
    _op("cqe", "LLRR", "qe", "", _cur(Q) + _cur2(E), 4),
    _op("cqu1", "LLRR", "qu", PAR, _cur(Q) + _cur2(U), 4),
    _op("cqu2", "LLRR", "qu", CROSS, r"(\bar q_a^p\gamma_\mu q^{br})(\bar u_b^s\gamma^\mu u^{at})", 4),
    _op("cqd1", "LLRR", "qd", PAR, _cur(Q) + _cur2(D), 4),
    _op("cqd2", "LLRR", "qd", CROSS, r"(\bar q_a^p\gamma_\mu q^{br})(\bar d_b^s\gamma^\mu d^{at})", 4),
    # ---- (LR)(RL) and (LR)(LR)
    _op("cledq", "LRRL", r"\ell edq", "", r"(\bar\ell_j^p e^r)(\bar d^s q_j^t)", 4, False),
    _op("cquqd1", "LRRL", "quqd", PAR, r"(\bar q_i^p u^r)\,\varepsilon^{ij}(\bar q_j^s d^t)", 4, False),
    _op("cquqd2", "LRRL", "quqd", CROSS, r"(\bar q_{ai}^p u^{br})\,\varepsilon^{ij}(\bar q_{bj}^s d^{at})", 4, False),
    _op("clequ", "LRRL", r"\ell equ", "", r"(\bar\ell_i^p e^r)\,\varepsilon^{ij}(\bar q_j^s u^t)", 4, False),
    _op("cluqe", "LRRL", r"\ell uqe", "", r"(\bar\ell_i^p u^r)\,\varepsilon^{ij}(\bar q_j^s e^t)", 4, False),
]

assert len(OPERATORS) == 59 and len({o["id"] for o in OPERATORS}) == 59

# ------------------------------------------------------------------------------------------------
# Two-loop entries that are not cross-checked (Table 3 / Sec. 3.2.8 of the paper).
# The paper names operator classes, not pairs or terms: every existing two-loop entry of a class is
# flagged ("may contain an ambiguous contribution"). One-loop entries are unaffected.
# ------------------------------------------------------------------------------------------------
_DIPOLES = [o["id"] for o in OPERATORS if o["cls"] == "psi2XH"]
_YUKAWAS = [o["id"] for o in OPERATORS if o["cls"] == "psi2H3"]
_ODD_X2H2 = ["cHGt", "cHWt", "cHBt", "cHWtB"]
_ODD_X3 = ["cGt", "cWt"]
_SCALAR_3B = ["cquqd1", "cquqd2", "cluqe"]

AT_VERTEX = "reading point at the dimension-six vertex"
AVERAGED = "average over the reading points of the two three-point vertices"

UNVERIFIED_RULES = [
    {"id": "Fig5", "fig": "Fig. 5", "sec": "3.2.4", "from": r"\psi^2H^3", "to": r"\text{CP-odd }X^2H^2",
     "prescription": AT_VERTEX, "sources": _YUKAWAS, "targets": _ODD_X2H2,
     "text": "Dimension-six Yukawa operator in a fermion loop. The prescription could not be checked by a change of basis, and no check in the literature exists; the paper calls for additional scrutiny."},
    {"id": "Fig6a", "fig": "Fig. 6a", "sec": "3.2.5", "from": r"\psi^2XH", "to": r"\psi^2XH",
     "prescription": AT_VERTEX, "sources": _DIPOLES, "targets": _DIPOLES,
     "text": "Dipole running into a dipole through a fermion loop, with the dipole inserted on the γ5-odd trace. The consistency of the prescription could not be verified for any dipole diagram; the dipole coefficients are generic complex 3×3 matrices, so imposing reality does not remove the ambiguity."},
    {"id": "Fig6b-j", "fig": "Figs. 6b–6j", "sec": "3.2.5", "from": r"\psi^2XH", "to": r"\text{CP-odd }X^2H^2",
     "prescription": AT_VERTEX, "sources": _DIPOLES, "targets": _ODD_X2H2,
     "text": "Dipole inserted on a γ5-odd trace in a fermion loop, generating a CP-odd X²H² operator. Not verified; reality of the Lagrangian cannot cure it."},
    {"id": "Fig6k", "fig": "Fig. 6k", "sec": "3.2.5", "from": r"\psi^2XH", "to": r"\text{CP-odd }X^3",
     "prescription": AT_VERTEX, "sources": _DIPOLES, "targets": _ODD_X3,
     "text": "Dipole inserted on a γ5-odd trace in a fermion loop, generating a CP-odd X³ operator. Not verified; reality of the Lagrangian cannot cure it."},
    {"id": "Fig3b", "fig": "Fig. 3b", "sec": "3.2.2, 5.2.2", "from": r"\text{scalar }\psi^4", "to": r"\text{CP-odd }X^2H^2",
     "prescription": AVERAGED, "sources": _SCALAR_3B, "targets": _ODD_X2H2,
     "text": "Figure-8 diagram with a scalar four-fermion operator. With the prescription it gives a pure double pole and no contribution; but no unambiguous result can be ascribed to this diagram (its open-basis version is ambiguous itself)."},
    {"id": "Fig7", "fig": "Fig. 7", "sec": "3.2.5", "from": r"\psi^2XH", "to": r"\psi^2XH",
     "prescription": AVERAGED, "sources": _DIPOLES, "targets": _DIPOLES,
     "text": "Dipole into dipole where the dipole is not part of the γ5-odd trace. The traces read from the two three-point vertices are averaged. This class could not be cross-checked either."},
    {"id": "Fig8e", "fig": "Fig. 8e", "sec": "3.2.6", "from": r"\text{CP-odd }X^2H^2", "to": r"\psi^2H^3",
     "prescription": AVERAGED, "sources": _ODD_X2H2, "targets": _YUKAWAS,
     "text": "A CP-odd X²H² operator in a γ5-odd trace with SM interactions. The ambiguity cannot be removed by imposing reality. It sits in the counterterm of the off-shell operator i H†H (H†D²H − D²H†H) and, after the field redefinition of the Higgs, is shifted to C_eH, C_dH, C_uH."},
]
