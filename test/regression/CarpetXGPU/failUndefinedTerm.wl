(* ::Package:: *)

(* failUndefinedTerm.wl *)
(* A run that must fail where an equation is set: its right-hand side holds a term that is not defined *)

(* (c) Liwei Ji, 11/2026 *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetPVerbose[False];

SetPrintDate[False];

SetGridPointIndex[""];

SetTempVariableType["vreal"];

DefManifold[M3, 3, IndexRange[a, z]];

DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];

DefMetric[1, euclid[-i, -j], CD];

MetricInBasis[euclid, -cart, DiagonalMatrix[{1, 1, 1}]];

MetricInBasis[euclid, cart, DiagonalMatrix[{1, 1, 1}]];

dtEvolVarlist = GridTensors[{rU[i], PrintAs -> "r"}];

EvolVarlist = GridTensors[{uU[i], PrintAs -> "u"}];

MoreInVarlist = GridTensors[{MDD[-i, -j], Symmetric[{-i, -j}], PrintAs -> "M"}];

TempVarlist = TempTensors[{vU[i], PrintAs -> "v"}];

(*
    v^i = kappa M^i_j u^j
    The right-hand side names kapa where the script declared kappa. SetEQN
    checks a right-hand side when it is set, so the run stops here, with the
    term that is not defined, before the program is handed to Generate.
*)

DefConstantSymbol[kappa];

SetEQN[vU[i_], kapa euclid[i, k] MDD[-k, -j] uU[j]];

SetEQN[rU[i_], vU[i]];

Generate["CarpetXGPU", "failUndefinedTerm.hxx", {
  "",
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "In"],
  Load[MoreInVarlist, "In"],
  "",
  Store[TempVarlist, "Temp"],
  "",
  Store[dtEvolVarlist, "Out"]
}];
