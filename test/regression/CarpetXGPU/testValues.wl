(* ::Package:: *)

(* testValues.wl *)
(* Integration test for GridValues and TileValues: a grid function or a tile whose value at the point is a local *)
(* Declarations follow SpacetimeX Z4cowGPU/wolfram/wl/Z4c_vars.wl, the program Z4cowGPU_set_rhs_GF3D5.wl *)

(* (c) Liwei Ji, 12/2026 *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetVerbose[False];

SetPrintDate[False];

SetGridPointIndex["[[ijk]]"];

SetTilePointIndex["[[ijk5]]"];

SetTempVariableType["auto"];

DefManifold[M3, 3, IndexRange[a, z]];

DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];

DefMetric[1, euclid[-i, -j], CD];

MetricInBasis[euclid, -cart, DiagonalMatrix[{1, 1, 1}]];

MetricInBasis[euclid, cart, DiagonalMatrix[{1, 1, 1}]];

(* The outputs are written through their pointers *)
dtEvolVarlist =
  GridTensors[
    {dtW[], PrintAs -> "dtW"},
    {dtbeta[i], PrintAs -> "dtbeta"}
  ];

(* The inputs are value storages: grid functions, and derivatives stored on a tile *)
EvolVarlist =
  GridValues[
    {W[], PrintAs -> "W"},
    {gamt[-i, -j], Symmetric[{-i, -j}], PrintAs -> "gamt"},
    {beta[i], PrintAs -> "beta"}
  ];

dEvolVarlist =
  TileValues[
    {dW[-k], DerivativeOf -> W, PrintAs -> "dW"},
    {dbeta[-k, i], DerivativeOf -> beta, PrintAs -> "dbeta"}
  ];

TempVarlist =
  TempTensors[
    {dlnW[-k], PrintAs -> "dlnW"},
    {divbeta[], PrintAs -> "divbeta"}
  ];

SetEQN[dlnW[i_], W[] ^ -1 dW[i]];

SetEQN[divbeta[], dbeta[-k, k]];

SetEQN[dtW[], W[] beta[k] dlnW[-k] - 1/3 W[] divbeta[]];

SetEQN[dtbeta[i_], beta[k] dbeta[-k, i]];

(*
    "Pointer" copies the pointer of a component under p_<name>, outside the
    loop. The value of a component is read through it, with "In", into a
    local of the bare name. The script writes that load for W; every other
    one is put before the first statement that reads the component: dW1
    before dlnW1, beta1 before dtW, after the temporaries, and dbeta21 after
    dtW is stored. gamt is read by no statement and is not loaded.

    A node names a variable by its head: W alone is one of the three
    variables of EvolVarlist, and {dlnW, divbeta} are the two temporaries in
    the order they are stored in.

    A right-hand side is written with the bare names, in the order it has
    when it reads the grid functions: 3*dlnW1*beta1 is 3*dlnW1*beta1[ijk]
    without the index, where the two bare symbols would be written
    3*beta1*dlnW1. Its lines are those of the text it is written with: the
    right-hand side of dtW is on one line, where its text with the indices
    is broken before W.
*)
Generate["CarpetXGPU", "testValues.hxx", {
  "",
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "Pointer"],
  "",
  Load[dEvolVarlist, "Pointer"],
  "",
  "grid.loop_int_device<0, 0, 0>(",
  "  grid.nghostzones, [=] ARITH_DEVICE(const PointDesc &p) ARITH_INLINE {",
  "const int ijk = layout2.linear(p.i, p.j, p.k);",
  "const int ijk5 = layout5.linear(p.i, p.j, p.k);",
  "",
  Load[W, "In"],
  "",
  Store[{dlnW, divbeta}, "Temp"],
  "",
  Store[dtEvolVarlist, "Out"],
  "",
  "});"
}];
