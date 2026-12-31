(* ::Package:: *)

(* failReloadRemoved.wl *)
(* A run that must fail after the right-hand sides are evaluated: the program keeps a value across a barrier that *)
(* the script does not state. It is testBlocks.wl without the load of W after the barrier of W *)

(* (c) Liwei Ji, 12/2026 *)

Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

SetVerbose[False];

SetPrintDate[False];

(* the file is the body of a loop that handwritten code has, and is pasted into it *)
SetHeaderGuard[False];

SetGridPointIndex["[[ijk]]"];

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
    {dtTheta[], PrintAs -> "dtTheta"}
  ];

(* The fields are value storages: the value of one at the point is a local *)
EvolVarlist =
  GridValues[
    {W[], PrintAs -> "W"},
    {Theta[], PrintAs -> "Theta"},
    {alpha[], PrintAs -> "alpha"}
  ];

(* The derivatives of a field are locals, read from its stencils. Theta has no second derivative: no equation reads one *)
dEvolVarlist =
  TempTensors[
    {dW[-k], DerivativeOf -> W, PrintAs -> "dW"},
    {ddW[-k, -l], DerivativeOf -> W, PrintAs -> "ddW"},
    {dTheta[-k], DerivativeOf -> Theta, PrintAs -> "dTheta"}
  ];

(* The dissipation of a field is a local too, read from the same stencils, and it declares which field it is of *)
DissVarlist =
  TempTensors[
    {dissW[], DissipationOf -> W, PrintAs -> "dissW"},
    {dissTheta[], DissipationOf -> Theta, PrintAs -> "dissTheta"}
  ];

(* The temporary dtTheta is summed in, and what the stages store for later ones *)
SumVarlist = TempTensors[{sumTheta[], PrintAs -> "sumTheta"}];

TempVarlist =
  TempTensors[
    {invW[], PrintAs -> "invW"},
    {lapW[], PrintAs -> "lapW"}
  ];

SetEQN[invW[], W[] ^ -1];

SetEQN[lapW[], euclid[k, l] ddW[-k, -l]];

(* dtW is stored whole, at the stage of its own field *)
SetEQN[dtW[], dissW[] + euclid[k, l] dW[-k] dW[-l] - alpha[] W[] Theta[]];

(*
    dtTheta is summed over the stages of the kernel, by hand:

      dtTheta = dissTheta + alpha dTheta_k dTheta_k - alpha Theta^2      the stage Theta
              + alpha Theta / W                                          the stage invW
              + alpha W lapW                                             the stage W

    A term is added at the first stage that has everything it reads, so
    that the derivatives of a field are read while they are there and not
    kept. The sum is declared with the terms of the first stage, the next
    stage adds its own, and the last writes its terms and the sum to the
    grid. Each part is an equation under the name of its stage.
*)
SetEQN[{SuffixName -> "Theta"}, sumTheta[], dissTheta[] + alpha[] euclid[k, l] dTheta[-k] dTheta[-l] - alpha[] Theta[] ^ 2];

SetEQN[{SuffixName -> "invW"}, sumTheta[], alpha[] invW[] Theta[]];

SetEQN[{SuffixName -> "W"}, dtTheta[], alpha[] W[] lapW[] + sumTheta[]];

(*
    The program of testBlocks.wl, and its table of what is kept, without
    one node: Load[W[], "Again"], which stood right after the stencils of W
    are taken. The statements after the barrier of W then read the value of
    W that was loaded before it, so W is kept across the barrier with alpha
    and Theta. The file would give the same numbers on a host, and Generate
    stops: the program keeps what the script does not state.
*)
Generate["CarpetXGPUBlocks", "failReloadRemoved.hxx", {
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "Pointer"],
  "",

  (* The stage Theta *)
  Field[Theta[], {Load[W[], "InAgain"], Load[alpha[], "In"]}],
  Store[sumTheta[], "Begin", SuffixName -> "Theta"],
  "",

  (* The stage invW, which takes no derivative *)
  Store[invW[], "Temp"],
  Store[sumTheta[], "AddTo", SuffixName -> "invW"],
  "",

  (* The stage W *)
  Field[W[]],
  Store[lapW[], "Temp"],
  Store[dtW[], "Out"],
  Store[dtTheta[], "Out", SuffixName -> "W"]
}, KeptAcrossBarriers -> <|W -> {alpha, Theta}|>];
