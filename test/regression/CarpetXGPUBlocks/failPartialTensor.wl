(* ::Package:: *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetGridPointIndex["[[ijk]]"];
DefManifold[M3, 3, IndexRange[a, z]];
DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];

(* Only the first component of vtemp is stored. A contraction needs all three. *)
fields = GridValues[{uD[-i]}, {uU[i]}];
TempTensors[{vtemp[i]}, {total[]}];
SetEQN[vtemp[i_], uU[i]];

program = {
  Load[fields, "Pointer"],
  "first" -> {Store[vtemp[{1, cart}], "Temp"], Contribution[All]}
};
readable = StageTable["CarpetXGPUBlocks", program];
SetEQN[{Stages -> readable}, total[], vtemp[i] uD[-i]];

Generate["CarpetXGPUBlocks", "failPartialTensor.hxx", program];
