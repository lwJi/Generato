(* ::Package:: *)

(* failPartMoved.wl *)
(* A run that must fail before a right-hand side is evaluated: the program stores the parts of an equation out *)
(* of the order of its stages. It is testBlocks.wl with the part of dtTheta at the stage invW after the last one *)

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

(* The temporary dtTheta is summed in, which says so, and what the stages store for later ones *)
SumVarlist = TempTensors[{sumTheta[], SumOf -> dtTheta, PrintAs -> "sumTheta"}];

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
    The stages of the kernel, in its order, and what a statement can first
    read at each: the values at the point and the derivatives the stage
    takes, and what is stored in it. The metric is a number at every stage.
    The second derivatives of W are in no stage: they are contracted where
    the stencils of W are taken, and are not kept.
*)
readable = <|
  "Theta" -> {euclid, W, alpha, Theta, dTheta, dissTheta},
  "invW" -> {invW},
  "W" -> {dW, dissW, lapW}
|>;

(*
    dtTheta is stored in parts. A term is added at the first stage that has
    everything it reads, so that the derivatives of a field are read while
    they are there and not kept:

      dtTheta = dissTheta + alpha dTheta_k dTheta_k - alpha Theta^2      the stage Theta
              + alpha Theta / W                                          the stage invW
              + alpha W lapW                                             the stage W

    SetEQN puts each term at the last of the stages of what it reads. The
    equation is written with the second derivatives of W, and the equation
    of lapW, read from right to left, puts lapW where they are contracted.
    Without that rule the run would stop here: ddW is in no stage
    (failNoStage.wl).
*)
SetEQN[{Stages -> readable}, dtTheta[],
  dissTheta[] + alpha[] euclid[k, l] dTheta[-k] dTheta[-l] - alpha[] Theta[] ^ 2
  + alpha[] invW[] Theta[]
  + alpha[] W[] euclid[k, l] ddW[-k, -l] /. ContractionRule[lapW[]]
];

(*
    The program of testBlocks.wl with one node moved: Contribution[dtTheta,
    "invW"], which stood after the Store of invW, is the last node. Each
    part is there once. The file would compile: the last part of dtTheta
    writes the sum to the grid, and the term alpha Theta / W is added to
    the sum after that, where nothing reads it. Generate stops before it
    evaluates anything, and names the component, the stages of its
    equation and the stages the program stores.
*)
Generate["CarpetXGPUBlocks", "failPartMoved.hxx", {
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "Pointer"],
  "",

  (* The stage Theta *)
  Field[Theta[], {Load[W[], "InAgain"], Load[alpha[], "In"]}],
  Contribution[dtTheta, "Theta"],
  "",

  (* The stage invW, which takes no derivative *)
  Store[invW[], "Temp"],
  "",

  (* The stage W *)
  Field[W[], {Load[W[], "Again"]}],
  Store[lapW[], "Temp"],
  Store[dtW[], "Out"],
  Contribution[dtTheta, "W"],
  Contribution[dtTheta, "invW"]
}, KeptAcrossBarriers -> <|W -> {alpha, Theta}|>];
