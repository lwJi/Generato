(* ::Package:: *)

(* failNameHasValue.wl *)
(* A run that must fail at a binding: the C name of a component has a value in Wolfram *)

(* (c) Liwei Ji, 12/2026 *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetVerbose[False];

SetPrintDate[False];

SetGridPointIndex["[[ijk]]"];

SetTempVariableType["auto"];

DefManifold[M3, 3, IndexRange[a, z]];

DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];

dtEvolVarlist = GridTensors[{rr[], PrintAs -> "rr"}];

(*
    The scalar I$Upt has the C name I, which Wolfram reads as the imaginary
    unit. An equation refers to a component by the symbol of its name, so a
    right-hand side that reads it would be written 2*Complex(0,1)[ijk]. The
    run stops where the variable is bound, and the message names the
    variable, the name and what Wolfram reads it as.
*)

EvolVarlist = GridTensors[{I$Upt[], PrintAs -> "I"}];

SetEQN[rr[], 2 I$Upt[]];

Generate["CarpetXGPU", "failNameHasValue.hxx", {
  "",
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "In"],
  "",
  Store[dtEvolVarlist, "Out"]
}];
