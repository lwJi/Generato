(* ::Package:: *)

(* EquationTests.wl *)
(* Unit tests for Generato`Equation module: an equation is set for a tensor, under a suffix name or without one, *)
(* and its right-hand side is evaluated for one component *)
(* An equation is set in parts with a stage table, each term at the last of the stages of what it reads, and one *)
(* part is evaluated for one component with what it carries; an equation is read from right to left as a rule *)
(* The equations last as long as the kernel, like the xAct tensors, so each test uses heads of its own *)

If[Environment["QUIET"] =!= "1", Print["Loading EquationTests.wl..."]];

(* Load Generato which includes Equation *)
If[!MemberQ[$Packages, "Generato`Equation`"],
  Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]
];

(* ========================================= *)
(* Setup: bound variables on the test manifold of the unit tests *)
(* ========================================= *)

(* Reuse TestM3 manifold if it exists, otherwise define it *)
If[!MemberQ[$Manifolds, TestM3],
  DefManifold[TestM3, 3, IndexRange[a, z]];
  DefChart[testCart, TestM3, {1, 2, 3}, {TX[], TY[], TZ[]}, ChartColor -> Blue];
  DefMetric[1, testEuclid[-i, -j], testCD];
];

ResetContext[];
SetVerbose[False];
SetPrintDate[False];

(* Define test tensors *)
testVarlist = GridTensors[{testVec[i], PrintAs -> "tv"}];

eqnTestVarlist = GridTensors[{eqnTestU[i]}, {eqnTestR[i]}, {eqnTestNone[i]}, {eqnTestUJoined[i]}, {eqnTestTaken[i]}];

(* ========================================= *)
(* Test: SetEQN and RHSOf *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* SetEQN should set an equation without error *)
    SetEQN[testVec[i_], 2 testVec[i]];
    True,
    True,
    TestID -> "SetEQN-Basic-NoError"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* RHSOf returns the symbol that holds the rules of the equation, so it reads its right-hand side on any indices *)
    {Head[RHSOf[testVec]], Context[Evaluate[RHSOf[testVec]]], RHSOf[testVec][j] === 2 testVec[j]},
    {Symbol, "Generato`Equation`Rules`", True},
    TestID -> "RHSOf-ReturnsTheSymbolOfTheEquation"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an equation is found by its head and its suffix name: none is set for a head without one, or under another *)
    (* suffix name, asking sets none, and three arguments are not understood *)
    {
      EquationSetQ[testVec, ""],
      EquationSetQ[testVec, "noSuchSuffix"],
      RHSOf[testVec, "noSuchSuffix"],
      RHSOf[eqnTestNone],
      EquationSetQ[eqnTestNone, ""],
      Catch[RHSOf[testVec, "alt", "more"]; "NoThrow", GeneratoFailure]
    },
    {True, False, Missing["NoEquation", {testVec, "noSuchSuffix"}], Missing["NoEquation", {eqnTestNone, ""}], False, $Failed},
    {RHSOf::EArguments},
    TestID -> "EquationSetQ-ByHeadAndSuffixName"
  ]
];

(* ========================================= *)
(* Test: Suffix handling *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    SetEQN[{SuffixName -> "testSuffix"}, testVec[i_], 3 testVec[i]];
    True,
    True,
    TestID -> "SetEQN-WithSuffix-NoError"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* SuffixName is one symbol: the option SetEQN sets an equation under is the one a Store selects it by *)
    {Context[SuffixName], Names["Generato`*`SuffixName"], Names["Generato`*`Private`SuffixName"]},
    {"Generato`Equation`", {"SuffixName"}, {}},
    TestID -> "SuffixName-IsOneSymbol"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a head under a suffix name and the head those two spell are two equations: neither is the other's *)
    SetEQN[{SuffixName -> "Joined"}, eqnTestU[i_], 2 eqnTestR[i]];
    SetEQN[eqnTestUJoined[i_], 3 eqnTestR[i]];
    ResetContext[];
    {
      RHSOf[eqnTestU, "Joined"] === RHSOf[eqnTestUJoined],
      ToString[ComputeRHSValue[testCart, eqnTestU[{1, testCart}], "Joined", True], InputForm],
      ToString[ComputeRHSValue[testCart, eqnTestUJoined[{1, testCart}], "", True], InputForm]
    },
    {False, "2*eqnTestR1", "3*eqnTestR1"},
    TestID -> "SetEQN-SuffixNameAndHeadDoNotCollide"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an equation is found in whichever context it was set *)
    Begin["eqnTestElsewhere`"];
    SetEQN[{SuffixName -> "elsewhere"}, eqnTestU[i_], 5 eqnTestR[i]];
    End[];
    {EquationSetQ[eqnTestU, "elsewhere"], Names["eqnTestElsewhere`*"]},
    {True, {}},
    TestID -> "SetEQN-FoundInAnyContext"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a suffix name is a string: another one stops, and sets no equation *)
    {
      Catch[SetEQN[{SuffixName -> eqnTestSymbolSuffix}, eqnTestU[i_], eqnTestR[i]]; "NoThrow", GeneratoFailure],
      Catch[SetEQNDelayed[{SuffixName -> 2}, eqnTestU[i_], eqnTestR[i]]; "NoThrow", GeneratoFailure],
      EquationSetQ[eqnTestU, "eqnTestSymbolSuffix"]
    },
    {$Failed, $Failed, False},
    {SetEQN::ESuffix, SetEQNDelayed::ESuffix},
    TestID -> "SetEQN-SuffixNameIsAString"
  ]
];

(* ========================================= *)
(* Test: ComputeRHSValue *)
(* ========================================= *)

SetEQN[eqnTestR[i_], 2 eqnTestU[i]];

SetEQN[{SuffixName -> "alt"}, eqnTestR[i_], 3 eqnTestU[i]];

SetEQNDelayed[{SuffixName -> "delayed"}, eqnTestR[i_], If[i[[1]] == 1, 0, eqnTestU[i]]];

AppendTo[$AllTests,
  VerificationTest[
    (* the right-hand side of one component, as values: the suffix name selects the equation, *)
    (* and a delayed one is evaluated for the component *)
    ResetContext[];
    ToString[#, InputForm]& /@ {
      ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "", True],
      ComputeRHSValue[testCart, eqnTestR[{2, testCart}], "alt", True],
      ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "delayed", True],
      ComputeRHSValue[testCart, eqnTestR[{3, testCart}], "delayed", True]
    },
    {"2*eqnTestU1", "3*eqnTestU2", "0", "eqnTestU3"},
    TestID -> "ComputeRHSValue-OneComponent"
  ]
];

SetEQN[{CheckRHS -> False, SuffixName -> "trig"}, eqnTestR[i_], (Sin[eqnTestAngle]^2 + Cos[eqnTestAngle]^2) eqnTestU[i]];

SetEQN[{SuffixName -> "first"}, eqnTestR[{1, testCart}], eqnTestU[{1, testCart}]];

AppendTo[$AllTests,
  VerificationTest[
    (* whether the value is simplified is an argument; a component no rule of the equation matches and a *)
    (* variable no equation is set for are answers, and nothing is evaluated for them *)
    ResetContext[];
    {
      ToString[ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "trig", True], InputForm],
      FreeQ[ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "trig", False], Sin],
      ComputeRHSValue[testCart, eqnTestR[{2, testCart}], "first", True],
      ComputeRHSValue[testCart, eqnTestNone[{1, testCart}], "", True]
    },
    {"eqnTestU1", False, Missing["NoRule"], Missing["NoEquation", {eqnTestNone, ""}]},
    TestID -> "ComputeRHSValue-NoRuleAndNoEquationAreAnswers"
  ]
];

(* ========================================= *)
(* Test: an equation that cannot be set *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a right-hand side with a term that is not defined stops, unless it is not to be checked *)
    {
      Catch[SetEQN[eqnTestNone[i_], eqnTestUndefined[i] + eqnTestU[i]]; "NoThrow", GeneratoFailure],
      Catch[SetEQN[{CheckRHS -> False, SuffixName -> "unchecked"}, eqnTestNone[i_], eqnTestUndefined[i]]; "NoThrow", GeneratoFailure] =!= $Failed
    },
    {$Failed, True},
    {SetEQN::ETerm},
    TestID -> "SetEQN-UndefinedTerm-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the parts that are not defined are an answer, and a right-hand side that stopped set no equation *)
    {
      UndefinedParts[eqnTestUndefined[i] + 2 eqnTestU[i] + eqnTestTypo],
      UndefinedParts[2 eqnTestU[i] / 3 + Sqrt[eqnTestR[i]]],
      EquationSetQ[eqnTestNone, ""],
      EquationSetQ[eqnTestNone, "unchecked"]
    },
    {{eqnTestTypo, eqnTestUndefined[i]}, {}, False, True},
    TestID -> "UndefinedParts-AnAnswerAndNoMessage"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a left-hand side is a tensor with its indices: one that was given rules of its own is its value *)
    (* wherever it is written, and a number is none, for either setter *)
    IndexSet[eqnTestTaken[i_], 2 eqnTestU[i]];
    {
      Catch[SetEQN[eqnTestTaken[i_], eqnTestU[i]]; "NoThrow", GeneratoFailure],
      Catch[SetEQNDelayed[eqnTestTaken[i_], eqnTestU[i]]; "NoThrow", GeneratoFailure],
      Catch[SetEQN[{CheckRHS -> False}, 3, eqnTestU[i]]; "NoThrow", GeneratoFailure],
      EquationSetQ[eqnTestTaken, ""]
    },
    {$Failed, $Failed, $Failed, False},
    {SetEQN::EVar, SetEQNDelayed::EVar, SetEQN::EVar},
    TestID -> "SetEQN-LeftHandSideIsATensorWithItsIndices"
  ]
];

(* ========================================= *)
(* Test: Stages, an equation that is set in parts *)
(* ========================================= *)

(*
  What the equations of these tests read, with the stage each is first readable at: a vector and a scalar at the
  first stage, a vector and a scalar at the second, a scalar at the third, and a vector that is in no stage. Then
  the variables the equations are of, and a temporary for what a part carries
*)
eqnStageReadVarlist =
  GridTensors[
    {eqnStageFirstVector[i]}, {eqnStageFirstScalar[]},
    {eqnStageSecondVector[i]}, {eqnStageSecondScalar[]},
    {eqnStageThirdScalar[]},
    {eqnStageInNoStage[i]}
  ];

eqnStageOutVarlist = GridTensors[{eqnStageVectorOut[i]}, {eqnStageScalarOut[]}, {eqnStageAlsoSetWhole[i]}];

eqnStageCarriedVarlist = TempTensors[{eqnStageCarried[i]}];

eqnStageTable = <|
  "first" -> {eqnStageFirstVector, eqnStageFirstScalar},
  "second" -> {eqnStageSecondVector, eqnStageSecondScalar},
  "third" -> {eqnStageThirdScalar}
|>;

(*
  The parts last as long as the kernel, and Generate holds every program to every equation that is set in parts. So
  a test that sets one keeps the parts to itself: the store is empty where the test starts and is what it was
  after it, and a later test that generates a file is not asked for the parts of this one
*)
SetAttributes[eqnTestWithPartsOfItsOwn, HoldAll];

eqnTestWithPartsOfItsOwn[body_] :=
  Block[{Generato`Equation`Private`$Parts = <||>}, body];

(* The value of one part of the first component of a vector equation, not simplified, as text *)
eqnTestPartOfFirstComponent[head_Symbol, stage_String] :=
  ToString[ComputePartValue[testCart, head[{1, testCart}], "", stage, 0, False], InputForm];

AppendTo[$AllTests,
  VerificationTest[
    (* a term is at the last of the stages of the tensors it reads: the term of the first and the second scalar is *)
    (* at the second stage, and the term of the third scalar and the first vector at the third *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_],
        2 eqnStageFirstVector[i]
        + 3 eqnStageSecondVector[i] + eqnStageFirstScalar[] eqnStageSecondScalar[] eqnStageFirstVector[i]
        + 7 eqnStageThirdScalar[] eqnStageFirstVector[i]
      ];
      {
        EquationStages[eqnStageVectorOut, ""],
        eqnTestPartOfFirstComponent[eqnStageVectorOut, "first"],
        eqnTestPartOfFirstComponent[eqnStageVectorOut, "second"],
        eqnTestPartOfFirstComponent[eqnStageVectorOut, "third"]
      }
    ],
    {
      {"first", "second", "third"},
      "2*eqnStageFirstVector1",
      "eqnStageFirstScalar*eqnStageFirstVector1*eqnStageSecondScalar + 3*eqnStageSecondVector1",
      "7*eqnStageFirstVector1*eqnStageThirdScalar"
    },
    TestID -> "Stages-GivenTermsThatReadTensorsOfThreeStages-EachTermIsAtTheLastStageOfWhatItReads"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the right-hand side is expanded before its terms are sorted: the square of a sum of a first and a second scalar *)
    (* has one term at the first stage and two at the second. A term that reads no tensor is at the first stage *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageScalarOut[], 11 + (eqnStageFirstScalar[] + eqnStageSecondScalar[]) ^ 2];
      {
        EquationStages[eqnStageScalarOut, ""],
        ToString[ComputePartValue[testCart, eqnStageScalarOut[], "", "first", 0, False], InputForm],
        ToString[ComputePartValue[testCart, eqnStageScalarOut[], "", "second", 0, False], InputForm]
      }
    ],
    {
      {"first", "second"},
      "11 + eqnStageFirstScalar^2",
      "2*eqnStageFirstScalar*eqnStageSecondScalar + eqnStageSecondScalar^2"
    },
    TestID -> "Stages-GivenTheSquareOfASum-ItIsExpandedAndATermWithoutATensorIsAtTheFirstStage"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the stages of an equation are those that have a term, in the order of the table: an equation with no term at *)
    (* the second stage has no part there, and that is an answer *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageThirdScalar[] eqnStageFirstVector[i] + eqnStageFirstVector[i]];
      {
        EquationStages[eqnStageVectorOut, ""],
        ComputePartValue[testCart, eqnStageVectorOut[{1, testCart}], "", "second", 0, False]
      }
    ],
    {
      {"first", "third"},
      Missing["NoPart", {eqnStageVectorOut, "", "second"}]
    },
    TestID -> "Stages-GivenNoTermAtTheSecondStage-TheEquationHasNoPartThere"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the equations that are set in parts are listed by head and suffix name, in the order they were set, and one *)
    (* that is not among them has no stages *)
    eqnTestWithPartsOfItsOwn[
      {
        StagedEquations[],
        (
          SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageSecondVector[i]];
          SetEQN[{Stages -> eqnStageTable, SuffixName -> "alt"}, eqnStageScalarOut[], eqnStageFirstScalar[]];
          StagedEquations[]
        ),
        EquationStages[eqnStageVectorOut, ""],
        EquationStages[eqnStageScalarOut, "alt"],
        EquationStages[eqnStageScalarOut, ""]
      }
    ],
    {
      {},
      {{eqnStageVectorOut, ""}, {eqnStageScalarOut, "alt"}},
      {"second"},
      {"first"},
      Missing["NotStaged", {eqnStageScalarOut, ""}]
    },
    TestID -> "StagedEquations-GivenTwoEquationsSetInParts-ByHeadAndSuffixNameInTheOrderSet"
  ]
];

SetEQN[eqnStageAlsoSetWhole[i_], 5 eqnStageFirstVector[i]];

AppendTo[$AllTests,
  VerificationTest[
    (* the parts are a store of their own: the equation that is set whole for the same head is what it was, and a head *)
    (* that is set in parts only has no whole equation *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageAlsoSetWhole[i_], 2 eqnStageFirstVector[i] + 3 eqnStageSecondVector[i]];
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageFirstVector[i]];
      {
        ToString[ComputeRHSValue[testCart, eqnStageAlsoSetWhole[{1, testCart}], "", False], InputForm],
        eqnTestPartOfFirstComponent[eqnStageAlsoSetWhole, "first"],
        EquationSetQ[eqnStageVectorOut, ""],
        ComputeRHSValue[testCart, eqnStageVectorOut[{1, testCart}], "", False]
      }
    ],
    {
      "5*eqnStageFirstVector1",
      "2*eqnStageFirstVector1",
      False,
      Missing["NoEquation", {eqnStageVectorOut, ""}]
    },
    TestID -> "Stages-GivenAWholeEquationOfTheSameHead-TheWholeEquationIsLeftAlone"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an equation is set in parts in one call: a second call for the same head and suffix name replaces the parts *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageFirstVector[i] + eqnStageSecondVector[i]];
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageThirdScalar[] eqnStageFirstVector[i]];
      {
        StagedEquations[],
        EquationStages[eqnStageVectorOut, ""],
        ComputePartValue[testCart, eqnStageVectorOut[{1, testCart}], "", "first", 0, False]
      }
    ],
    {
      {{eqnStageVectorOut, ""}},
      {"third"},
      Missing["NoPart", {eqnStageVectorOut, "", "first"}]
    },
    TestID -> "Stages-GivenASecondCallForTheSameHeadAndSuffixName-ThePartsAreReplaced"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a part is set on the index patterns of the left-hand side: a component its rule does not match is an answer *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[{1, testCart}], eqnStageFirstVector[{1, testCart}]];
      {
        eqnTestPartOfFirstComponent[eqnStageVectorOut, "first"],
        ComputePartValue[testCart, eqnStageVectorOut[{2, testCart}], "", "first", 0, False]
      }
    ],
    {"eqnStageFirstVector1", Missing["NoRule"]},
    TestID -> "ComputePartValue-GivenAComponentTheRuleOfThePartDoesNotMatch-NoRuleIsTheAnswer"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what a part carries is added before its components become values: the carried component comes out as its value *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageFirstVector[i] + eqnStageThirdScalar[] eqnStageFirstVector[i]];
      ToString[ComputePartValue[testCart, eqnStageVectorOut[{1, testCart}], "", "third", eqnStageCarried[{1, testCart}], False], InputForm]
    ],
    "eqnStageCarried1 + eqnStageFirstVector1*eqnStageThirdScalar",
    TestID -> "ComputePartValue-GivenACarriedComponent-ItIsAddedAndBecomesItsValue"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* and before the value is simplified: the part and what it carries have a common factor, which is taken out of *)
    (* both where the value is simplified and of neither where it is not *)
    eqnTestWithPartsOfItsOwn[
      SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageFirstVector[i] + eqnStageThirdScalar[] eqnStageFirstVector[i]];
      With[{carriedWithTheFactorOfThePart = eqnStageThirdScalar[] eqnStageCarried[{1, testCart}]},
        {
          ToString[ComputePartValue[testCart, eqnStageVectorOut[{1, testCart}], "", "third", carriedWithTheFactorOfThePart, False], InputForm],
          ToString[ComputePartValue[testCart, eqnStageVectorOut[{1, testCart}], "", "third", carriedWithTheFactorOfThePart, True], InputForm]
        }
      ]
    ],
    {
      "eqnStageCarried1*eqnStageThirdScalar + eqnStageFirstVector1*eqnStageThirdScalar",
      "(eqnStageCarried1 + eqnStageFirstVector1)*eqnStageThirdScalar"
    },
    TestID -> "ComputePartValue-GivenACarriedTermWithAFactorOfThePart-TheTwoAreSimplifiedAsOneExpression"
  ]
];

(* The messages of a call that stops, as text *)
SetAttributes[eqnTestMessageTexts, HoldAll];

eqnTestMessageTexts[call_] :=
  Cases[
    EvaluationData[Catch[call, GeneratoFailure]]["MessagesExpressions"],
    Hold[Message[name_, arguments___]] :> ToString[StringForm[name, arguments]]
  ];

AppendTo[$AllTests,
  VerificationTest[
    (* a tensor that is in no stage stops where the equation is set, and the message names the equation and the *)
    (* tensor. No part is set *)
    eqnTestWithPartsOfItsOwn[
      {
        eqnTestMessageTexts[SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageFirstVector[i] + 2 eqnStageInNoStage[i]]],
        EquationStages[eqnStageVectorOut, ""]
      }
    ],
    {
      {"The equation of eqnStageVectorOut reads eqnStageInNoStage, which is in no stage of its stage table."},
      Missing["NotStaged", {eqnStageVectorOut, ""}]
    },
    {SetEQN::EStage},
    TestID -> "Stages-GivenATensorInNoStage-StopsAndNamesTheEquationAndTheTensor"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a head that is in two stages of the table stops, and the message names the head and the two stages *)
    eqnTestWithPartsOfItsOwn[
      With[{tableWithTheFirstVectorInTwoStages = <|"first" -> {eqnStageFirstVector}, "second" -> {eqnStageSecondVector, eqnStageFirstVector}|>},
        {
          eqnTestMessageTexts[SetEQN[{Stages -> tableWithTheFirstVectorInTwoStages}, eqnStageVectorOut[i_], eqnStageFirstVector[i]]],
          EquationStages[eqnStageVectorOut, ""]
        }
      ]
    ],
    {
      {"The stage table has eqnStageFirstVector in the stages \"first\", \"second\". A tensor is in one stage: the first at which a statement can read it."},
      Missing["NotStaged", {eqnStageVectorOut, ""}]
    },
    {SetEQN::EStages},
    TestID -> "Stages-GivenAHeadInTwoStages-StopsAndNamesTheHeadAndTheStages"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a stage table is an association from the name of each stage, a string, to a list of heads: a list of heads *)
    (* and a stage whose name is a symbol are none *)
    eqnTestWithPartsOfItsOwn[
      {
        Catch[SetEQN[{Stages -> {eqnStageFirstVector}}, eqnStageVectorOut[i_], eqnStageFirstVector[i]]; "NoThrow", GeneratoFailure],
        Catch[SetEQN[{Stages -> <|eqnStageSymbolForAName -> {eqnStageFirstVector}|>}, eqnStageVectorOut[i_], eqnStageFirstVector[i]]; "NoThrow", GeneratoFailure],
        StagedEquations[]
      }
    ],
    {$Failed, $Failed, {}},
    {SetEQN::EStageTable, SetEQN::EStageTable},
    TestID -> "Stages-GivenATableOfAnotherShape-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the right-hand side is checked as that of a whole equation is, before it is split: a term that is not defined stops *)
    eqnTestWithPartsOfItsOwn[
      {
        Catch[SetEQN[{Stages -> eqnStageTable}, eqnStageVectorOut[i_], eqnStageNotDefined[i] + eqnStageFirstVector[i]]; "NoThrow", GeneratoFailure],
        StagedEquations[]
      }
    ],
    {$Failed, {}},
    {SetEQN::ETerm},
    TestID -> "Stages-GivenATermThatIsNotDefined-StopsAsAWholeEquationDoes"
  ]
];

(* ========================================= *)
(* Test: ContractionRule, an equation read from right to left *)
(* ========================================= *)

(* A contraction that is a tensor of its own: an inverse metric with the second derivatives of a field *)
eqnContractVarlist =
  GridTensors[
    {eqnContractInverse[i, j], Symmetric[{i, j}]},
    {eqnContractSecondDerivative[-k, -l, i]},
    {eqnContractLaplacian[i]},
    {eqnContractWithoutAnEquation[i]}
  ];

SetEQN[eqnContractLaplacian[i_], eqnContractInverse[k, l] eqnContractSecondDerivative[-k, -l, i]];

AppendTo[$AllTests,
  VerificationTest[
    (* the rule puts the tensor where another right-hand side has the contraction written out, on indices of other *)
    (* names than those of the equation, and leaves the other terms as they are *)
    (2 eqnContractInverse[a, b] eqnContractSecondDerivative[-a, -b, c] + 3 eqnStageFirstVector[c]) /. ContractionRule[eqnContractLaplacian[i]],
    2 eqnContractLaplacian[c] + 3 eqnStageFirstVector[c],
    TestID -> "ContractionRule-GivenTheContractionWrittenOutOnOtherIndices-TheTensorIsPutInItsPlace"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a head no equation is set for has no right-hand side to make a rule of: the run stops, and the message names *)
    (* the head and the tensor that was handed over *)
    eqnTestMessageTexts[ContractionRule[eqnContractWithoutAnEquation[i]]],
    {"No equation is set for eqnContractWithoutAnEquation, so eqnContractWithoutAnEquation[i] has no right-hand side to make a rule of. Set the equation of eqnContractWithoutAnEquation with SetEQN before the rule is asked for."},
    {ContractionRule::EEquation},
    TestID -> "ContractionRule-GivenAHeadWithoutAnEquation-StopsAndNamesTheHead"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the rule is made of a tensor with its indices: a head alone and a list of tensors stop *)
    {
      Catch[ContractionRule[eqnContractLaplacian]; "NoThrow", GeneratoFailure],
      Catch[ContractionRule[{eqnContractLaplacian[i]}]; "NoThrow", GeneratoFailure]
    },
    {$Failed, $Failed},
    {ContractionRule::EArguments, ContractionRule::EEquation},
    TestID -> "ContractionRule-GivenNoTensorWithItsIndices-Stops"
  ]
];

(* ========================================= *)
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["EquationTests.wl completed."]];
