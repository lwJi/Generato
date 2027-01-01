(* ::Package:: *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetGridPointIndex["[[ijk]]"];
DefManifold[M3, 3, IndexRange[a, z]];
DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];

(* Both loads read W at the point. Only the initial one declares W. *)
fields = GridValues[{W[]}];
stages = <|
  "initial" -> {Load[W[], "InAgain"]},
  "later" -> {Load[W[], "Again"]}
|>;
order = {"later", "initial"};

Generate["CarpetXGPUBlocks", "failReloadOrder.hxx", {
  Load[fields, "Pointer"],
  OrderedStages[stages, order]
}];
