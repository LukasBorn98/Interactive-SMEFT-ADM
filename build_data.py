#!/usr/bin/env python3
"""Extract the anomalous-dimension matrix from the Matchete beta functions.

Reads   Input files/SMEFT_beta_functions.m   (Mathematica InputForm, Matchete notation)
Writes  data/adm.json                           (compact term-level representation, exact rationals)

Pure Python, standard library only. No Mathematica needed.

Conventions (see the paper, arXiv:2601.19974):
    beta = dC/dln(mu),  hbar = 1/(16 pi^2),  one loop = hbar^1, two loops = hbar^2.
    An entry  source -> target  is the set of terms of beta_target that are linear in C_source
    (or its conjugate).  Terms quadratic in the Weinberg operator are excluded and counted.
"""
from __future__ import annotations

import hashlib
import json
import re
import sys
import time
from fractions import Fraction
from pathlib import Path

HERE = Path(__file__).resolve().parent
DEFAULT_INPUT = HERE / "Input files" / "SMEFT_beta_functions.m"
DEFAULT_OUTPUT = HERE / "data" / "adm.json"

sys.path.insert(0, str(HERE))
from operators import CLASSES, OPERATORS, UNVERIFIED_RULES  # noqa: E402

OP_IDS = [o["id"] for o in OPERATORS]
OP_SET = set(OP_IDS)
WEINBERG = "cllHH"

# name in the file -> name in the JSON
NAME_MAP = {"\\[Lambda]": "lam", "\\[Mu]2": "mu2", "\\[Theta]G": "thG", "\\[Theta]W": "thW", "\\[Theta]B": "thB"}
SM_ORDER = ["gY", "gL", "gs", "lam", "Yu", "Yd", "Ye"]

# ------------------------------------------------------------------------------------------------
# Tokenizer
# ------------------------------------------------------------------------------------------------
_SYM = r"(?:\\\[[A-Za-z]+\]|[A-Za-z$])(?:\\\[[A-Za-z]+\]|[A-Za-z0-9$])*"
_TOKEN = re.compile(r"\s*(?:(\d+)|(" + _SYM + r")|(<\||\|>|->|[\[\]{}(),+\-*/^]))")


def tokenize(text: str):
    # strip the leading Mathematica comment
    text = re.sub(r"\(\*.*?\*\)", "", text, flags=re.S)
    toks = []
    pos, n = 0, len(text)
    match = _TOKEN.match
    while pos < n:
        m = match(text, pos)
        if not m:
            if text[pos:].strip() == "":
                break
            raise SyntaxError(f"cannot tokenize at {pos}: {text[pos:pos + 40]!r}")
        if m.group(1) is not None:
            toks.append(int(m.group(1)))
        elif m.group(2) is not None:
            toks.append(("s", m.group(2)))
        else:
            toks.append(m.group(3))
        pos = m.end()
    return toks


# ------------------------------------------------------------------------------------------------
# Exact complex rationals and polynomials in atoms
# ------------------------------------------------------------------------------------------------
ZERO = Fraction(0)


def cmul(a, b):
    return (a[0] * b[0] - a[1] * b[1], a[0] * b[1] + a[1] * b[0])


class Poly:
    """Sum of monomials: {frozen monomial: (re, im)};  monomial = tuple of sorted (atom, power)."""

    __slots__ = ("t",)

    def __init__(self, t=None):
        self.t = t if t is not None else {}

    @staticmethod
    def const(re_, im_=ZERO):
        return Poly({(): (Fraction(re_), Fraction(im_))})

    @staticmethod
    def atom(a):
        return Poly({((a, 1),): (Fraction(1), ZERO)})

    def add(self, other, sign=1):
        t = dict(self.t)
        for m, c in other.t.items():
            old = t.get(m)
            new = (c[0] * sign, c[1] * sign) if old is None else (old[0] + sign * c[0], old[1] + sign * c[1])
            if new[0] == 0 and new[1] == 0:
                t.pop(m, None)
            else:
                t[m] = new
        return Poly(t)

    def iadd(self, other, sign=1):
        t = self.t
        for m, c in other.t.items():
            old = t.get(m)
            new = (c[0] * sign, c[1] * sign) if old is None else (old[0] + sign * c[0], old[1] + sign * c[1])
            if new[0] == 0 and new[1] == 0:
                t.pop(m, None)
            else:
                t[m] = new
        return self

    def mul(self, other):
        out = {}
        for m1, c1 in self.t.items():
            for m2, c2 in other.t.items():
                if not m1:
                    m = m2
                elif not m2:
                    m = m1
                else:
                    d = dict(m1)
                    for a, p in m2:
                        d[a] = d.get(a, 0) + p
                    m = tuple(sorted((kv for kv in d.items() if kv[1] != 0), key=repr))
                c = cmul(c1, c2)
                old = out.get(m)
                if old is not None:
                    c = (old[0] + c[0], old[1] + c[1])
                if c[0] == 0 and c[1] == 0:
                    out.pop(m, None)
                else:
                    out[m] = c
        return Poly(out)

    def neg(self):
        return Poly({m: (-c[0], -c[1]) for m, c in self.t.items()})

    def pow(self, n: int):
        if n < 0:
            c = self.as_const()
            d = c[0] * c[0] + c[1] * c[1]
            inv = Poly({(): (c[0] / d, -c[1] / d)})
            return inv.pow(-n)
        if len(self.t) == 1:
            (m, c), = self.t.items()
            cc = (Fraction(1), ZERO)
            for _ in range(n):
                cc = cmul(cc, c)
            return Poly({tuple((a, p * n) for a, p in m): cc})
        out = Poly.const(1)
        for _ in range(n):
            out = out.mul(self)
        return out

    def as_const(self):
        if len(self.t) != 1 or () not in self.t:
            raise ValueError("not a constant")
        return self.t[()]

    def conj(self):
        out = {}
        for m, c in self.t.items():
            mm = tuple(sorted(((bar_atom(a), p) for a, p in m), key=repr))
            out[mm] = (c[0], -c[1])
        return Poly(out)


def bar_atom(a):
    if a[0] == "C":
        return ("C", a[1], a[2], not a[3])
    return a  # hbar, Delta are real


class Sym(str):
    pass


# ------------------------------------------------------------------------------------------------
# Recursive-descent parser for the subset of InputForm that occurs in the file
# ------------------------------------------------------------------------------------------------
class Parser:
    def __init__(self, toks):
        self.toks = toks
        self.i = 0

    def peek(self):
        return self.toks[self.i] if self.i < len(self.toks) else None

    def eat(self, tok=None):
        t = self.toks[self.i]
        if tok is not None and t != tok:
            raise SyntaxError(f"expected {tok!r}, got {t!r} at token {self.i}")
        self.i += 1
        return t

    @staticmethod
    def P(x):
        if isinstance(x, Poly):
            return x
        if isinstance(x, int):
            return Poly.const(x)
        if isinstance(x, Sym):
            if x == "I":
                return Poly.const(0, 1)
            if x == "hbar":
                return Poly.atom(("h",))
            raise ValueError(f"bare symbol {x} in arithmetic")
        raise ValueError(f"cannot use {x!r} in arithmetic")

    def association(self):
        self.eat("<|")
        out = []
        while True:
            key = self.expr()
            self.eat("->")
            val = self.expr()
            out.append((key, val))
            if self.peek() == ",":
                self.eat()
                continue
            break
        self.eat("|>")
        return out

    def expr(self):
        first = self.term()
        if self.peek() not in ("+", "-"):
            return first
        acc = Poly(dict(self.P(first).t))
        while self.peek() in ("+", "-"):
            sign = 1 if self.eat() == "+" else -1
            acc.iadd(self.P(self.term()), sign)
        return acc

    def term(self):
        x = self.unary()
        while self.peek() in ("*", "/"):
            op = self.eat()
            y = self.P(self.unary())
            x = self.P(x).mul(y if op == "*" else y.pow(-1))
        return x

    def unary(self):
        if self.peek() == "-":
            self.eat()
            return self.P(self.unary()).neg()
        return self.power()

    def power(self):
        base = self.primary()
        if self.peek() == "^":
            self.eat()
            e = self.unary()
            e = e if isinstance(e, int) else int(self.P(e).as_const()[0])
            return self.P(base).pow(e)
        return base

    def args(self, close):
        out = []
        if self.peek() == close:
            self.eat()
            return out
        while True:
            out.append(self.expr())
            if self.peek() == ",":
                self.eat()
                continue
            self.eat(close)
            return out

    def primary(self):
        t = self.eat()
        if isinstance(t, int):
            return t
        if t == "(":
            x = self.expr()
            self.eat(")")
            return x
        if t == "{":
            return self.args("}")
        if isinstance(t, tuple):
            name = t[1]
            if self.peek() == "[":
                self.eat()
                return self.apply(name, self.args("]"))
            return Sym(name)
        raise SyntaxError(f"unexpected token {t!r} at {self.i}")

    @staticmethod
    def apply(head, a):
        if head == "Index":
            m = re.fullmatch(r"d\$\$(\d+)", a[0])
            if not m or a[1] != "Flavor":
                raise ValueError(f"unexpected index {a}")
            return int(m.group(1))
        if head == "Coupling":
            name = NAME_MAP.get(str(a[0]), str(a[0]))
            return Poly.atom(("C", name, tuple(a[1]), False))
        if head == "Bar":
            return a[0].conj()
        if head == "Delta":
            i, j = sorted(a)
            return Poly.atom(("D", i, j))
        raise ValueError(f"unknown head {head}")


# ------------------------------------------------------------------------------------------------
# From polynomials to the JSON representation
# ------------------------------------------------------------------------------------------------
def key_of(poly: Poly):
    (mono, c), = poly.t.items()
    assert c == (1, 0)
    (atom, p), = mono
    return atom, p


def frac_json(c):
    """[num, den] for real coefficients, [num, den, inum, iden] for complex ones."""
    re_, im_ = c
    for v in (re_.numerator, re_.denominator, im_.numerator, im_.denominator):
        assert abs(v) < 2**53, "coefficient does not fit a double"
    if im_ == 0:
        return [re_.numerator, re_.denominator]
    return [re_.numerator, re_.denominator, im_.numerator, im_.denominator]


def factor_sort_key(f):
    name = f[0]
    if name in SM_ORDER:
        return (0, SM_ORDER.index(name), f[2], f[3:])
    if name == "delta":
        return (1, 0, 0, f[3:])
    return (2, 0, 0, f[3:])


def build(input_file: Path, verbose=True):
    t0 = time.time()
    text = input_file.read_text()
    src_hash = hashlib.md5(text.encode()).hexdigest()
    toks = tokenize(text)
    if verbose:
        print(f"tokenized {len(toks):,} tokens in {time.time() - t0:.1f} s")
    assoc = Parser(toks).association()
    if verbose:
        print(f"parsed {len(assoc)} keys in {time.time() - t0:.1f} s")

    betas = {}
    other_keys = []
    for key, val in assoc:
        atom, p = key_of(key)
        if atom[0] == "C" and atom[1] in OP_SET and not atom[3] and p == 1:
            betas[atom[1]] = (atom, Parser.P(val))
        else:
            other_keys.append((atom[1] if atom[0] == "C" else str(atom), bool(atom[0] == "C" and atom[3]), p))
    missing = OP_SET - set(betas)
    assert not missing, f"missing betas: {missing}"

    entries = {}          # (src, tgt) -> {1: [...], 2: [...]}
    excluded = {"weinberg_squared": 0, "no_wc": 0}
    n_terms_total = 0
    max_idx = 0
    for tgt in OP_IDS:
        atom, poly = betas[tgt]
        k = len(atom[2])
        assert atom[2] == tuple(range(1, k + 1)), f"free indices of {tgt}: {atom[2]}"
        for mono, c in poly.t.items():
            n_terms_total += 1
            loop = 0
            wcs = []
            facs = []
            for a, p in mono:
                if a[0] == "h":
                    loop = p
                elif a[0] == "D":
                    assert p == 1
                    facs.append(["delta", 1, 0, a[1], a[2]])
                    max_idx = max(max_idx, a[2])
                else:
                    _, name, idx, bar = a
                    if idx:
                        max_idx = max(max_idx, max(idx))
                    if name in OP_SET or name == WEINBERG:
                        wcs.append((name, idx, bar, p))
                    else:
                        assert name in SM_ORDER, f"unexpected coupling {name} in beta of {tgt}"
                        if idx:
                            assert p == 1 or True
                        facs.append([name, p, 1 if bar else 0, *idx])
            if sum(w[3] for w in wcs) == 2 and all(w[0] == WEINBERG for w in wcs):
                excluded["weinberg_squared"] += 1
                continue
            if not wcs:
                excluded["no_wc"] += 1
                continue
            assert len(wcs) == 1 and wcs[0][3] == 1, f"non-linear term in beta of {tgt}: {wcs}"
            assert wcs[0][0] != WEINBERG, "linear Weinberg term in a dimension-six beta"
            assert loop in (1, 2), f"loop order {loop} in beta of {tgt}"
            src, sidx, sbar, _ = wcs[0]
            facs.sort(key=factor_sort_key)
            # Yukawas and deltas with indices: a power > 1 with indices would need care
            for f in facs:
                assert not (len(f) > 3 and f[1] != 1), f"indexed factor with power: {f}"
            term = [frac_json(c), [1 if sbar else 0, *sidx], facs]
            entries.setdefault((src, tgt), {1: [], 2: []})[loop].append(term)

    # deterministic order of the terms: by SM-coupling content, then by text
    def term_key(t):
        return json.dumps(t[2]), json.dumps(t[1]), t[0]

    out_entries = {}
    for (src, tgt), by_loop in entries.items():
        rec = {}
        for L in (1, 2):
            if by_loop[L]:
                rec[str(L)] = sorted(by_loop[L], key=term_key)
        out_entries[f"{src}>{tgt}"] = rec

    n1 = sum(1 for (s, t), v in entries.items() if s != t and v[1])
    n12 = sum(1 for (s, t) in entries if s != t)
    n2only = sum(1 for (s, t), v in entries.items() if s != t and not v[1])
    n1only = sum(1 for (s, t), v in entries.items() if s != t and v[1] and not v[2])
    nself = sum(1 for (s, t) in entries if s == t)
    kept = sum(len(v[1]) + len(v[2]) for v in entries.values())
    stats = {
        "terms_in_file": n_terms_total, "terms_kept": kept, "excluded": excluded,
        "edges_one_loop": n1, "edges_total": n12, "edges_two_loop_only": n2only, "edges_one_loop_only": n1only,
        "self_running": nself, "max_index": max_idx,
    }
    assert kept + sum(excluded.values()) == n_terms_total

    pm_file = HERE / "data" / "flavour_pairmax.json"
    sizes = None
    ref = None
    if pm_file.exists():
        pm = json.loads(pm_file.read_text())
        ref = pm["inputs"]
        sizes = {}
        for combo, by_sel in pm["pairmax"].items():
            rec = {}
            for sel, rows in by_sel.items():
                for s, t, v in rows:
                    rec.setdefault(f"{s}>{t}", [0, 0])[0 if sel == "1L" else 1] = float(f"{v:.4g}")
            sizes[combo] = rec

    data = {
        "meta": {
            "source": input_file.name, "source_md5": src_hash, "built": time.strftime("%Y-%m-%d"),
            "paper": "L. Born, J. Fuentes-Martin, A. E. Thomsen, Next-to-Leading Order Running in the SMEFT, arXiv:2601.19974",
            "stats": stats, "other_keys": len(other_keys),
        },
        "classes": CLASSES,
        "ops": OPERATORS,
        "unverified": UNVERIFIED_RULES,
        "entries": out_entries,
        "sizes": sizes,
        "reference_point": ref,
    }
    if verbose:
        print(json.dumps(stats, indent=1))
        print(f"done in {time.time() - t0:.1f} s")
    return data


def main():
    inp = Path(sys.argv[1]) if len(sys.argv) > 1 else DEFAULT_INPUT
    out = Path(sys.argv[2]) if len(sys.argv) > 2 else DEFAULT_OUTPUT
    data = build(inp)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(data, separators=(",", ":"), ensure_ascii=False))
    print(f"wrote {out} ({out.stat().st_size / 1e6:.2f} MB)")


if __name__ == "__main__":
    main()
