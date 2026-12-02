(* ::Package:: *)

(* EquationTests.wl *)
(* Unit tests for Generato`Equation module: an equation is set for a tensor, under a suffix name or without one, *)
(* and its right-hand side is evaluated for one component *)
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
      ToString[ComputeRHSValue[testCart, eqnTestU[{1, testCart}], "Joined", True, {}], InputForm],
      ToString[ComputeRHSValue[testCart, eqnTestUJoined[{1, testCart}], "", True, {}], InputForm]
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
    (* a delayed one is evaluated for the component, and the replace rules are applied last *)
    ResetContext[];
    ToString[#, InputForm]& /@ {
      ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "", True, {}],
      ComputeRHSValue[testCart, eqnTestR[{2, testCart}], "alt", True, {}],
      ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "delayed", True, {}],
      ComputeRHSValue[testCart, eqnTestR[{3, testCart}], "delayed", True, {}],
      ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "", True, {eqnTestU1 -> eqnTestRenamed}]
    },
    {"2*eqnTestU1", "3*eqnTestU2", "0", "eqnTestU3", "2*eqnTestRenamed"},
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
      ToString[ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "trig", True, {}], InputForm],
      FreeQ[ComputeRHSValue[testCart, eqnTestR[{1, testCart}], "trig", False, {}], Sin],
      ComputeRHSValue[testCart, eqnTestR[{2, testCart}], "first", True, {}],
      ComputeRHSValue[testCart, eqnTestNone[{1, testCart}], "", True, {}]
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
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["EquationTests.wl completed."]];
