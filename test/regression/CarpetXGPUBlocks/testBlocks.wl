(* ::Package:: *)

(* testBlocks.wl *)
(* Integration test for CarpetXGPUBlocks: the body of a kernel that reads the derivatives of a field from its stencils *)
(* It is SpacetimeX Z4cowGPU/wolfram/Z4cowGPU_set_rhs_blocks.wl in small: two fields, one barrier, a value that is *)
(* loaded again and a time derivative whose equation is stored in three parts, one per stage, each stage a block of the program. *)
(* The order of the stages is one list, and the stage table the equation is split with is read from the blocks *)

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
    The body finds ijk, store and stencils where it is pasted
    (codes/CarpetXGPUBlocks.wl). A field is one Field node, of its one
    component: Generate finds its derivatives and its dissipation from
    their declarations and puts the loads there. The stencils are taken
    once, with "First", or with "Second" where a second derivative of the
    field is bound, as ddW is, and the derivatives and the dissipation are
    read from them. Right after the stencils stand the loads the node is
    handed: those of the values the statements up to the next field read.

    "Second" ends with a barrier. alpha and Theta are loaded before the
    barrier of W and read after it, so they are kept across it. W is not:
    it is loaded again after the barrier, with "Again", so its first load,
    with "InAgain", declares a local that is not const. The load of Theta
    is in no node: Generate puts it before the first statement that reads
    Theta, and puts no second load of W or alpha.

    A stage of the kernel is a block of nodes, kept here under its name.
    The stages are a list of rules, which keeps two stages of one name
    for OrderedStages to stop at. An association would keep one, and is
    not taken.
    A Contribution node in it stores one part of dtTheta, and names no
    stage and no mode: the stage is the block's, so a block that is
    renamed or moved changes no node in it. dtTheta is summed in sumTheta,
    which declares SumOf of it: the first part declares the sum, the next
    adds to it, and the last writes its terms and the sum to the grid.
*)
stages = {
  "Theta" -> {
    Field[Theta[], {Load[W[], "InAgain"], Load[alpha[], "In"]}],
    Contribution[dtTheta],
    ""
  },

  (* It takes no derivative *)
  "invW" -> {
    Store[invW[], "Temp"],
    Contribution[dtTheta],
    ""
  },

  "W" -> {
    Field[W[], {Load[W[], "Again"]}],
    Store[lapW[], "Temp"],
    Store[dtW[], "Out"],
    Contribution[dtTheta]
  }
};

(* The order of the stages, stated once: the program has the blocks in it, and the stage table follows the program *)
order = {"Theta", "invW", "W"};

program = {
  Load[dtEvolVarlist, "Out"],
  Load[EvolVarlist, "Pointer"],
  "",
  (* the stages in that order: OrderedStages stops unless order names every stage once (failOrderName.wl) *)
  OrderedStages[stages, order]
};

(*
    What a statement can first read at each stage: the values at the point
    and the derivatives the stage takes, and what is stored in it.
    StageTable reads it from the blocks, so it is written nowhere:

      "Theta" -> {Theta, W, alpha, dTheta, dissTheta}
      "invW"  -> {invW}
      "W"     -> {dW, dissW, lapW}

    Theta is loaded by no node, so it is there from the first stage on.
    The second derivatives of W are dropped: they are contracted where the
    stencils of W are taken, and are not kept. The metric is a number at
    every stage, and no node brings it into scope, so the script adds it.
*)
readable = StageTable["CarpetXGPUBlocks", program, Dropped -> {ddW}];

AppendTo[readable[First[order]], euclid];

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
    Generate stops unless each part is stored once, in the order of the
    stages (failPartLeftOut.wl, failPartRepeated.wl, failPartMoved.wl,
    whose programs have no block, name the stage on each Contribution and
    write their stage table by hand).

    What is kept across a barrier is in a register where the stencils are
    taken, and no build without a device can tell a kernel that keeps one
    value more or less from this one. So the call states it, after the
    program, and Generate stops at a program that keeps anything else
    (failReloadAdded.wl, failReloadRemoved.wl).
*)
Generate["CarpetXGPUBlocks", "testBlocks.hxx", program, KeptAcrossBarriers -> <|W -> {alpha, Theta}|>];
