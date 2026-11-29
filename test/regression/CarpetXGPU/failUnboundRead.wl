(* ::Package:: *)

(* failUnboundRead.wl *)
(* A run that must fail at the check of the program: an equation reads a variable that is declared and not bound *)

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
    MDD is declared, as a module declares its variables, and the script
    binds it to no storage. Every node of the program names a bound
    variable. The equation of rU names MDD, which has no C expression to
    stand for it: the check reads that off the equation, so the run stops
    before a right-hand side is evaluated.
*)

MoreInVarlist = DefTensors[{MDD[-i, -j], Symmetric[{-i, -j}], PrintAs -> "M"}];

SetEQN[rU[i_], euclid[i, k] MDD[-k, -j] uU[j]];

Generate["CarpetXGPU", "failUnboundRead.hxx", {
  "",
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "In"],
  "",
  Store[dtEvolVarlist, "Out"]
}];
