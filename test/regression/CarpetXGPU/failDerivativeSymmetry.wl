(* ::Package:: *)

(* failDerivativeSymmetry.wl *)
(* A run that must fail before generation: a derivative states a symmetry its DerivativeOf does not give it *)

(* (c) Liwei Ji, 11/2026 *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetPVerbose[False];

SetPrintDate[False];

SetGridPointIndex["[[ijk]]"];

SetTilePointIndex["[[ijk5]]"];

SetTempVariableType["vreal"];

DefManifold[M3, 3, IndexRange[a, z]];

DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];

DefMetric[1, euclid[-i, -j], CD];

MetricInBasis[euclid, -cart, DiagonalMatrix[{1, 1, 1}]];

MetricInBasis[euclid, cart, DiagonalMatrix[{1, 1, 1}]];

EvolVarlist = GridTensors[{gamt[-i, -j], Symmetric[{-i, -j}], PrintAs -> "gamt"}];

(*
    dgamt pairs its derivative index with an index of gamt. The components of
    a derivative are its derivative indices times the components of its
    variable, which is what the index layout reads off a slot, and with this
    symmetry they would not be. The run stops at the declaration.
*)

dEvolVarlist =
  TileTensors[
    {dgamt[-k, -i, -j], Symmetric[{-k, -i}], DerivativeOf -> gamt, PrintAs -> "dgamt"}
  ];

SetOutputFile[FileNameJoin[{Directory[], "failDerivativeSymmetry.hxx"}]];

SetMainPrint[
  pr[];
  PrintInitializations[{Mode -> "MainIn"}, EvolVarlist];
  pr[];
  PrintInitializations[{Mode -> "Derivs", StorageType -> "Tile"}, dEvolVarlist];
];

Import[FileNameJoin[{Environment["GENERATO"], "codes/CarpetXGPU.wl"}]];
