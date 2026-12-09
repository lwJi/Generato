(* ::Package:: *)

(* testRealCoefficients.wl *)
(* Integration test for SetRealCoefficients: a rational coefficient of a right-hand side is written as its machine real *)
(* Declarations follow SpacetimeX Z4cowGPU/wolfram/wl/Z4c_vars.wl, the program Z4cowGPU_set_rhs_GF3D5.wl *)

(* (c) Liwei Ji, 12/2026 *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetVerbose[False];

SetPrintDate[False];

SetGridPointIndex["[[ijk]]"];

SetTilePointIndex["[[ijk5]]"];

SetTempVariableType["auto"];

SetRealCoefficients[True];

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
    {beta[i], PrintAs -> "beta"}
  ];

dEvolVarlist =
  TileValues[
    {dW[-k], DerivativeOf -> W, PrintAs -> "dW"},
    {dbeta[-k, i], DerivativeOf -> beta, PrintAs -> "dbeta"}
  ];

TempVarlist =
  TempTensors[
    {invW[], PrintAs -> "1/W"},
    {dlnW[-k], PrintAs -> "dlnW"},
    {divbeta[], PrintAs -> "divbeta"},
    {mix[], PrintAs -> "mix"}
  ];

SetEQN[invW[], 1 / W[]];

SetEQN[dlnW[i_], invW[] dW[i]];

SetEQN[divbeta[], dbeta[-k, k]];

SetEQN[mix[], -1/3 divbeta[] + 1/6 W[] + 1/2 invW[] ^ 2];

SetEQN[dtW[], W[] beta[k] dlnW[-k] - 1/3 W[] divbeta[]];

SetEQN[dtbeta[i_], beta[k] dbeta[-k, i] - 2/3 beta[i] divbeta[] + 1/2 mix[] beta[i]];

(*
    With the key set, a rational that is a factor of a product is its
    machine real, so no right-hand side divides by a real: a third, two
    thirds, a sixth and a half are each a factor, whatever the sign of the
    coefficient and wherever its product stands, also inside a sum that
    is a factor. Without the key the same script divides by 6. in mix, by
    3. in dtW, and by 3. and by 2. in each dtbeta.

    What is no rational coefficient is written as before: the division by
    W, which is the equation's own, the square of invW, and the integer
    coefficients. The right-hand sides read value storages, and are written
    with their bare names.
*)
Generate["CarpetXGPU", "testRealCoefficients.hxx", {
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
  Store[TempVarlist, "Temp"],
  "",
  Store[dtEvolVarlist, "Out"],
  "",
  "});"
}];
