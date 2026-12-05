#!/usr/bin/env wolframscript
(* Development check, part 2 (needs Mathematica; not part of the build).
   For every target coefficient, the sum of all entries the atlas exports must reproduce the original
   beta function, evaluated with random complex flavour tensors.  The dimension-five Weinberg coefficient
   is set to zero: its square is the only part of the file that is not an entry of the ADM.
     wolframscript -file tests/roundtrip.wls "<path to SMEFT_beta_functions.m>" "<export.m>"            *)
{betaFile, exportFile} = $ScriptCommandLine[[2 ;; 3]];
betas = Get[betaFile]; exported = Get[exportFile];
nf = 2; SeedRandom[20260119];
tens[cllHH, n_] := ConstantArray[0, Table[nf, {n}]];
tens[name_, 0] := tens[name, 0] = RandomReal[{-1, 1}];
tens[name_, n_] := tens[name, n] = RandomComplex[{-1 - I, 1 + I}, Table[nf, {n}]];
T[name_][] := tens[name, 0];
T[name_][i__Integer] := tens[name, Length[{i}]][[i]];
toT = {Coupling[name_, idx_List, _] :> T[name] @@ idx[[All, 1]], Delta[Index[a_, _], Index[b_, _]] :> KroneckerDelta[a, b], Bar -> Conjugate, hbar -> 0.37};
isIdx[s_Symbol] := StringStartsQ[SymbolName[s], "d$$"]; isIdx[_] := False;
evalTerm[t_, free_] := Module[{v = Complement[Union[Cases[t, _Symbol?isIdx, {0, Infinity}]], free[[All, 1]]]},
  If[v === {}, t /. free, Total[(t /. free /. Thread[v -> #]) & /@ Tuples[Range[nf], Length[v]]]]];
eval[expr_, free_] := Module[{e = Expand[expr /. toT]}, Total[evalTerm[#, free] & /@ If[Head[e] === Plus, List @@ e, {e}]]];
assignments = {{1, 2, 2, 1}, {2, 2, 1, 2}, {1, 1, 2, 2}};
worst = 0; bad = {}; count = 0;
Do[
  Module[{key = k, name, idx, rhs, mine, a, b, d},
    name = ToString[key[[1]]]; idx = key[[2, All, 1]];
    If[KeyExistsQ[exported, name],
      rhs = betas[key]; mine = exported[name]; count++;
      Do[
        a = eval[rhs, Thread[idx -> as[[;; Length[idx]]]]]; b = eval[mine, Thread[idx -> as[[;; Length[idx]]]]];
        d = Abs[a - b]/(Abs[a] + Abs[b] + 10.^-30); worst = Max[worst, d];
        If[d > 10.^-9, AppendTo[bad, {name, as, a, b}]],
        {as, If[idx === {}, assignments[[;; 1]], assignments]}]]],
  {k, Select[Keys[betas], Head[#] === Coupling &]}];
Print[count, " targets compared, worst relative deviation ", ToString[CForm[worst]]];
If[bad === {} && count == Length[exported], Print["PASS"], Print["FAIL: ", Length[bad], " mismatches ", Take[bad, UpTo[3]]]; Exit[1]];
