(* ::Package:: *)

(* failOrderName.wl *)
(* A run that must fail where the program is built, before an equation is set in parts: the list order does not *)
(* name every stage once. It is testOrderA.wl with the stores of dtW in a stage of their own, "dtW", which order *)
(* misspells as "dTW" *)

(* (c) Liwei Ji, 01/2027 *)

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
    {lapW[], PrintAs -> "lapW"},
    {lapWinvW[], PrintAs -> "lapWinvW"}
  ];

SetEQN[invW[], W[] ^ -1];

SetEQN[lapW[], euclid[k, l] ddW[-k, -l]];

(* A temporary of the stage W that reads one of the stage invW: what holds the two stages in order *)
SetEQN[lapWinvW[], lapW[] invW[]];

(* dtW is stored whole, at the stage of its own field *)
SetEQN[dtW[], dissW[] + euclid[k, l] dW[-k] dW[-l] - alpha[] W[] Theta[] + lapWinvW[]];

(*
    A stage of the kernel is a block of nodes, kept here under its name,
    and each block is written so that it can be moved:

    - Contribution[All] stores every part at the stage of its block. Which
      terms of dtTheta are at a stage follows the order of the stages, and
      this node follows it, so no block names a part.
    - No node loads a value at the point: a Field node is handed no load,
      and Generate puts the load of W, of Theta and of alpha before the
      first statement that reads it, wherever that is in this order.

    The stage dtW stores lapWinvW, which reads lapW of the stage W and
    invW of the stage invW, and dtW reads it. So the two stand before dtW
    in every order that works, and Theta may stand anywhere.
*)
stages = <|
  "Theta" -> {
    Field[Theta[]],
    Contribution[All],
    ""
  },

  (* It takes no derivative *)
  "invW" -> {
    Store[invW[], "Temp"],
    Contribution[All],
    ""
  },

  "W" -> {
    Field[W[]],
    Store[lapW[], "Temp"],
    Contribution[All],
    ""
  },

  (* It stores no temporary that a part of dtTheta reads: without it the stage table and the parts are whole *)
  "dtW" -> {
    Store[lapWinvW[], "Temp"],
    Store[dtW[], "Out"],
    ""
  }
|>;

(*
    The order of the stages: the one line a trial changes, and here its last
    name is misspelt. Nothing reads what the stage dtW stores, so a program
    without the stage would generate: a file that never stores dtW, which
    is also what an order without the name would give. OrderedStages holds
    the order to the stages, and stops here: its one message has the name
    that no stage has and the stage that is left out.
*)
order = {"Theta", "invW", "W", "dTW"};

program = {
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "Pointer"],
  "",
  (* the stages in that order: OrderedStages stops unless order names every stage once (failOrderName.wl) *)
  OrderedStages[stages, order]
};

(*
    What a statement can first read at each stage, read from the blocks.
    No node loads W, Theta or alpha, so the three are there from the first
    stage of the order on, whichever it is. The second derivatives of W
    are dropped: they are contracted where the stencils of W are taken,
    and are not kept. The metric is a number at every stage, and no node
    brings it into scope, so the script adds it.
*)
readable = StageTable["CarpetXGPUBlocks", program, Dropped -> {ddW}];

AppendTo[readable[First[order]], euclid];

(*
    dtTheta is stored in parts. SetEQN puts each term at the last of the
    stages of what it reads, so the parts are those of the order above: a
    term is added at the first stage that has everything it reads. The
    equation is written with the second derivatives of W, and the equation
    of lapW, read from right to left, puts lapW where they are contracted.
*)
SetEQN[{Stages -> readable}, dtTheta[],
  dissTheta[] + alpha[] euclid[k, l] dTheta[-k] dTheta[-l] - alpha[] Theta[] ^ 2
  + alpha[] invW[] Theta[]
  + alpha[] W[] euclid[k, l] ddW[-k, -l] /. ContractionRule[lapW[]]
];

(*
    What is kept across the barrier of W changes with the order too, and a
    kernel that is not timed yet has nothing to state. With Automatic the
    file is written whatever the program keeps, and Generate prints what it
    keeps as the option, the line to put here once an order is timed.
*)
Generate["CarpetXGPUBlocks", "failOrderName.hxx", program, KeptAcrossBarriers -> Automatic];
