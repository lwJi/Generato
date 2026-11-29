(* ::Package:: *)

(* failNoValue.wl *)
(* A run that must fail while a right-hand side is evaluated: an equation reads a tensor defined outside Generato that has no values *)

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

(*
    MDD is defined with xAct's DefTensor, outside Generato, and nothing
    calls ComponentValue for it. Every node of the program names a bound
    variable and has an equation, and the equation names no variable that is
    declared and not bound, so the program passes its check. The equation of
    rU reads MDD, which has no C expression to stand for it: left alone, the
    file would hold MDD(List(1,-cart),List(1,-cart)) and the run would
    report success.
*)

DefTensor[MDD[-i, -j], M3, Symmetric[{-i, -j}], PrintAs -> "M"];

SetEQN[rU[i_], euclid[i, k] MDD[-k, -j] uU[j]];

Generate["CarpetXGPU", "failNoValue.hxx", {
  "",
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "In"],
  "",
  Store[dtEvolVarlist, "Out"]
}];
