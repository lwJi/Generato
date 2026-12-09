(* ::Package:: *)

(* failValueMode.wl *)
(* A run that must fail at the check of the program: a load asks for a mode that has no key for a value storage *)

(* (c) Liwei Ji, 12/2026 *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetVerbose[False];

SetPrintDate[False];

SetGridPointIndex["[[ijk]]"];

SetTempVariableType["auto"];

DefManifold[M3, 3, IndexRange[a, z]];

DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];

dtEvolVarlist = GridTensors[{rU[i], PrintAs -> "r"}];

EvolVarlist = GridValues[{uU[i], PrintAs -> "u"}];

SetEQN[rU[i_], 2 uU[i]];

(*
    uU is bound to a value storage, whose loads are "Pointer" and "In". "Out"
    is the pointer copy of a grid function or a tile, and has no key for a
    value storage: the name it would declare is the name of the local. The
    check of the program finds it before a right-hand side is evaluated, and
    the message names the mode, the variable, its storage and the storages
    the mode is for.
*)

Generate["CarpetXGPU", "failValueMode.hxx", {
  "",
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "Out"],
  "",
  Store[dtEvolVarlist, "Out"]
}];
