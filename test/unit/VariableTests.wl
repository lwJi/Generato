(* ::Package:: *)

(* VariableTests.wl *)
(* Unit tests for Generato`Variable`: a var spec becomes a variable record and an xAct tensor *)
(* Tests: ParseVar, DefineTensor, DefTensors, DeclaredVariable, RecordBinding, the relations DerivativeOf and TimeDerivativeOf, with the shape a relation gives the variable that declares it, *)
(* and the manifold and the chart of the declarations *)
(* The store of the records lasts as long as the kernel, like the xAct tensors, so each test uses heads of its own *)

If[Environment["QUIET"] =!= "1", Print["Loading VariableTests.wl..."]];

(* Load Generato *)
Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]];

ResetContext[];
SetVerbose[False];
SetPrintDate[False];

(* ========================================= *)
(* Setup: Use existing test manifold of the unit tests *)
(* ========================================= *)

(* Reuse TestM3 manifold if it exists, otherwise define it *)
If[!MemberQ[$Manifolds, TestM3],
  DefManifold[TestM3, 3, IndexRange[a, z]];
  DefChart[testCart, TestM3, {1, 2, 3}, {TX[], TY[], TZ[]}, ChartColor -> Blue];
  DefMetric[1, testEuclid[-i, -j], testCD];
];

(* ========================================= *)
(* Test: ParseVar - the fields of a variable record *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a vector with a print name *)
    ParseVar[{varTestVec[i], PrintAs -> "vtv"}],
    <|"Head" -> varTestVec, "Name" -> "varTestVec", "Slots" -> {i}, "Spatial" -> {True}, "Pairs" -> {}, "PrintAs" -> "vtv", "Relation" -> None, "Base" -> None|>,
    TestID -> "ParseVar-Vector-Record"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a scalar has no slots, and a field the spec does not state is None *)
    ParseVar[{varTestScalar[]}],
    <|"Head" -> varTestScalar, "Name" -> "varTestScalar", "Slots" -> {}, "Spatial" -> {}, "Pairs" -> {}, "PrintAs" -> None, "Relation" -> None, "Base" -> None|>,
    TestID -> "ParseVar-Scalar-Record"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* "Spatial" says of each slot what its index letter says: i onward is spatial, up or down *)
    ParseVar[{varTestMixed[a, -i, -b, j]}]["Spatial"],
    {False, True, False, True},
    TestID -> "ParseVar-Spatial-IsTheIndexLetterOfEachSlot"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the symmetry is kept as the pair of slots it names *)
    ParseVar[{varTestSym[-i, -j], Symmetric[{-i, -j}], PrintAs -> "vts"}],
    <|"Head" -> varTestSym, "Name" -> "varTestSym", "Slots" -> {-i, -j}, "Spatial" -> {True, True}, "Pairs" -> {{1, 2, 1}}, "PrintAs" -> "vts", "Relation" -> None, "Base" -> None|>,
    TestID -> "ParseVar-Symmetric-Record"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the features of a var spec come in any order *)
    ParseVar[{PrintAs -> "order", Symmetric[{-i, -j}], varTestOrder[-i, -j]}],
    <|"Head" -> varTestOrder, "Name" -> "varTestOrder", "Slots" -> {-i, -j}, "Spatial" -> {True, True}, "Pairs" -> {{1, 2, 1}}, "PrintAs" -> "order", "Relation" -> None, "Base" -> None|>,
    TestID -> "ParseVar-OrderIndependence"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the name is the head without the suffix that keeps it apart from a system symbol *)
    ResetContext[];
    ParseVar[{varTestPi$Upt[-i, -j], Symmetric[{-i, -j}]}]["Name"],
    "varTestPi",
    TestID -> "ParseVar-Name-WithoutUnprotectedSuffix"
  ]
];

(* ========================================= *)
(* Test: ParseVar - a declared relation *)
(* ========================================= *)

(* a relation is read against the record of the variable it names, which is declared first *)
DefTensors[{varTestBase[-i, -j], Symmetric[{-i, -j}]}];

AppendTo[$AllTests,
  VerificationTest[
    (* a rule is told apart by its key: DerivativeOf names the variable a derivative is taken of, and the record has its order *)
    ParseVar[{varTestD[-k, -i, -j], Symmetric[{-i, -j}], DerivativeOf -> varTestBase, PrintAs -> "d"}],
    <|"Head" -> varTestD, "Name" -> "varTestD", "Slots" -> {-k, -i, -j}, "Spatial" -> {True, True, True}, "Pairs" -> {{2, 3, 1}}, "PrintAs" -> "d",
      "Relation" -> "DerivativeOf", "Base" -> varTestBase, "Order" -> 1|>,
    TestID -> "ParseVar-DerivativeOf-Record"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* TimeDerivativeOf names the variable a time derivative is taken of; the relation is a rule like the print name, in any place *)
    ParseVar[{TimeDerivativeOf -> varTestBase, varTestDt[-i, -j], Symmetric[{-i, -j}]}],
    <|"Head" -> varTestDt, "Name" -> "varTestDt", "Slots" -> {-i, -j}, "Spatial" -> {True, True}, "Pairs" -> {{1, 2, 1}}, "PrintAs" -> None,
      "Relation" -> "TimeDerivativeOf", "Base" -> varTestBase, "Order" -> 0|>,
    TestID -> "ParseVar-TimeDerivativeOf-Record"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a var has one record: the symmetry a relation gives is in it whether the spec spells it out or leaves it out *)
    {
      ParseVar[{varTestD[-k, -i, -j], DerivativeOf -> varTestBase}] === ParseVar[{varTestD[-k, -i, -j], Symmetric[{-i, -j}], DerivativeOf -> varTestBase}],
      ParseVar[{varTestD[-k, -i, -j], DerivativeOf -> varTestBase}]["Pairs"],
      ParseVar[{varTestDt[-i, -j], TimeDerivativeOf -> varTestBase}]["Pairs"]
    },
    {True, {{2, 3, 1}}, {{1, 2, 1}}},
    TestID -> "ParseVar-Relation-OneRecordPerVar"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a var is read and nothing is declared: no tensor, and no record *)
    ParseVar[{varTestD[-k, -i, -j], DerivativeOf -> varTestBase}];
    {xTensorQ[varTestD], DeclaredVariable[varTestD]},
    {False, Missing["NotDeclared", varTestD]},
    TestID -> "ParseVar-DeclaresNothing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the head a var names is read off the spec alone: its relation is not read against the declarations, *)
    (* so the variable it names need not be declared, and nothing is declared *)
    {
      VarHead[{varTestHead[-k, -i, -j], Symmetric[{-i, -j}], PrintAs -> "h"}],
      VarHead[{DerivativeOf -> varTestNever, varTestHead[-k]}],
      xTensorQ[varTestHead],
      DeclaredVariable[varTestHead]
    },
    {varTestHead, varTestHead, False, Missing["NotDeclared", varTestHead]},
    TestID -> "VarHead-ReadsTheSpecAlone"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what is no var spec names no variable *)
    {
      Catch[
        VarHead[varTestHead];
        "NoThrow",
        GeneratoFailure
      ],
      Catch[
        VarHead[{varTestHead[-i], varTestOther[-i]}];
        "NoThrow",
        GeneratoFailure
      ],
      Catch[
        VarHead[{varTestHead[-i], Symmetric[{-i, -j}]}];
        "NoThrow",
        GeneratoFailure
      ]
    },
    {$Failed, $Failed, $Failed},
    {ParseVar::EShape, ParseVar::EShape, ParseVar::ESymmetryType},
    TestID -> "VarHead-NotAVarSpec-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* whether a var is a var spec is an answer: the tag and the arguments of the message VarHead and ParseVar stop with, *)
    (* the first thing that keeps it from being one, or None. Nothing stops, and no message is issued *)
    {
      VarProblem[{varTestHead[-k, -i, -j], Symmetric[{-i, -j}], PrintAs -> "h"}],
      VarProblem[{DerivativeOf -> varTestNever, varTestHead[-k]}],
      VarProblem[varTestHead],
      VarProblem[{varTestHead[-i], 3}],
      VarProblem[{varTestHead[-i], PrintAs -> 3}],
      VarProblem[{varTestHead[-i], varTestOther[-i]}],
      VarProblem[{varTestHead[-a, -b, -c, -d, -e]}],
      VarProblem[{varTestHead[-i], Symmetric[{-i, -j}]}]
    },
    {
      None,
      None,
      {"EShape", varTestHead},
      {"EVar", 3, {varTestHead[-i], 3}},
      {"EKey", PrintAs -> 3, {varTestHead[-i], PrintAs -> 3}},
      {"EShape", {varTestHead[-i], varTestOther[-i]}},
      {"ERank", varTestHead[-a, -b, -c, -d, -e], 5},
      {"ESymmetryType", Symmetric[{-i, -j}], varTestHead[-i]}
    },
    TestID -> "VarProblem-IsAnAnswer"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a relation names a variable by its head *)
    Catch[
      ParseVar[{varTestD[-k], DerivativeOf -> "varTestBase"}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EKey},
    TestID -> "ParseVar-RelationNotAHead-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a var states at most one relation *)
    Catch[
      ParseVar[{varTestD[-k], DerivativeOf -> varTestBase, TimeDerivativeOf -> varTestBase}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EShape},
    TestID -> "ParseVar-TwoRelations-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* and at most one print name *)
    Catch[
      ParseVar[{varTestD[-k], PrintAs -> "d", PrintAs -> "e"}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EShape},
    TestID -> "ParseVar-TwoPrintNames-Stops"
  ]
];

(* ========================================= *)
(* Test: ParseVar - a symmetry as pairs of slots *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    {
      ParseVar[{varTestPairs[-i, -j], Antisymmetric[{-i, -j}]}]["Pairs"],
      (* c(ab) and (ab)c *)
      ParseVar[{varTestPairs[-k, -i, -j], Symmetric[{-i, -j}]}]["Pairs"],
      ParseVar[{varTestPairs[-i, -j, k], Symmetric[{-i, -j}]}]["Pairs"],
      (* cd(ab), (ab)cd and c(ab)d *)
      ParseVar[{varTestPairs[-k, -l, -i, -j], Symmetric[{-i, -j}]}]["Pairs"],
      ParseVar[{varTestPairs[-i, -j, -k, -l], Symmetric[{-i, -j}]}]["Pairs"],
      ParseVar[{varTestPairs[-k, -i, -j, -l], Antisymmetric[{-i, -j}]}]["Pairs"],
      (* (cd)(ab) and [cd][ab] *)
      ParseVar[{varTestPairs[-k, -l, -i, -j], GenSet[Cycles[{1, 2}], Cycles[{3, 4}]]}]["Pairs"],
      ParseVar[{varTestPairs[-k, -l, -i, -j], GenSet[-Cycles[{1, 2}], -Cycles[{3, 4}]]}]["Pairs"]
    },
    {
      {{1, 2, -1}},
      {{2, 3, 1}},
      {{1, 2, 1}},
      {{3, 4, 1}},
      {{1, 2, 1}},
      {{2, 3, -1}},
      {{1, 2, 1}, {3, 4, 1}},
      {{1, 2, -1}, {3, 4, -1}}
    },
    TestID -> "ParseVar-Pairs-PerRankAndSymmetry"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* three indices are not a pair *)
    Catch[
      ParseVar[{varTestPairs[-i, -j, -k], Symmetric[{-i, -j, -k}]}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::ESymmetryType},
    TestID -> "ParseVar-Symmetry-NotAPair-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the indices of a symmetry must be slots of the tensor *)
    Catch[
      ParseVar[{varTestPairs[-i, -j], Symmetric[{-k, -l}]}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::ESymmetryType},
    TestID -> "ParseVar-Symmetry-NotSlots-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* pairs that share a slot are not disjoint *)
    Catch[
      ParseVar[{varTestPairs[-i, -j, -k], GenSet[Cycles[{1, 2}], Cycles[{2, 3}]]}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::ESymmetryType},
    TestID -> "ParseVar-Symmetry-SharedSlot-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* rank 5 and above stays unsupported *)
    Catch[
      ParseVar[{varTestRank5[-i, -j, -k, -l, -m]}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::ERank},
    TestID -> "ParseVar-Rank5-Stops"
  ]
];

(* ========================================= *)
(* Test: ParseVar - what is not a var spec *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a rule is told apart by its key: an unknown key is an error, not a print name *)
    Catch[
      ParseVar[{varTestVec[i], PrintName -> "vtv"}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EKey},
    TestID -> "ParseVar-UnknownRuleKey-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the print name is a string *)
    Catch[
      ParseVar[{varTestVec[i], PrintAs -> vtv}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EKey},
    TestID -> "ParseVar-PrintAsNotAString-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* indices written as two groups are not a tensor *)
    Catch[
      ParseVar[{varTestVec[i][j], PrintAs -> "vtv"}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EVar},
    TestID -> "ParseVar-UnsupportedFeature-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a var names one tensor *)
    Catch[
      ParseVar[{varTestVec[i], varTestVec2[j]}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EShape},
    TestID -> "ParseVar-TwoTensors-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a var is a list *)
    Catch[
      ParseVar[varTestVec[i]];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EShape},
    TestID -> "ParseVar-NotAList-Stops"
  ]
];

(* ========================================= *)
(* Test: DefineTensor *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* DefineTensor is handed a var: it gives xAct the tensor, stores the record ParseVar builds of the var and returns it *)
    {
      DefineTensor[{varDefTest1[i], PrintAs -> "vdt1"}] === ParseVar[{varDefTest1[i], PrintAs -> "vdt1"}],
      xTensorQ[varDefTest1],
      PrintAs[varDefTest1],
      DeclaredVariable[varDefTest1] === ParseVar[{varDefTest1[i], PrintAs -> "vdt1"}]
    },
    {True, True, "vdt1", True},
    TestID -> "DefineTensor-CreatesXTensor"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the symmetry reaches xAct, as the generating set the pairs spell *)
    DefineTensor[{varDefTest2[-i, -j], Symmetric[{-i, -j}], PrintAs -> "vdt2"}];
    {xTensorQ[varDefTest2], varDefTest2[-j, -i] // ToCanonical},
    {True, varDefTest2[-i, -j]},
    TestID -> "DefineTensor-WithSymmetry"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* no print name, and an empty one, leave xAct its own *)
    DefineTensor[{varDefTest3[i]}];
    DefineTensor[{varDefTest4[i], PrintAs -> ""}];
    {xTensorQ[varDefTest3], PrintAs[varDefTest3], PrintAs[varDefTest4]},
    {True, "varDefTest3", "varDefTest4"},
    TestID -> "DefineTensor-NoPrintAs"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a record is no var: DefineTensor stores only what ParseVar built, so one made by hand is not stored *)
    {
      Catch[
        DefineTensor[<|"Head" -> varDefTest5, "Name" -> "varDefTest5", "Slots" -> {}, "Spatial" -> {}, "Pairs" -> {}, "PrintAs" -> None, "Relation" -> None, "Base" -> None|>];
        "NoThrow",
        GeneratoFailure
      ],
      xTensorQ[varDefTest5],
      DeclaredVariable[varDefTest5]
    },
    {$Failed, False, Missing["NotDeclared", varDefTest5]},
    {ParseVar::EShape},
    TestID -> "DefineTensor-RecordMadeByHand-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* DefTensors declares what is not declared: a head that is a tensor already stops it, and the first record stays *)
    {
      Catch[
        DefTensors[{varDefTest1[i], PrintAs -> "vdt1"}];
        "NoThrow",
        GeneratoFailure
      ],
      DeclaredVariable[varDefTest1]["PrintAs"]
    },
    {$Failed, "vdt1"},
    {DefineTensor::EExists},
    TestID -> "DefTensors-ExistingTensor-Stops"
  ]
];

(* ========================================= *)
(* Test: a relation is checked where its var is read *)
(* ========================================= *)

DefTensors[{varRelScalar[]}, {varRelVec[i]}, {varRelSym[-i, -j], Symmetric[{-i, -j}]}];

AppendTo[$AllTests,
  VerificationTest[
    (* a derivative has more slots than the variable it differentiates, at any order; a time derivative has as many *)
    DefTensors[
      {varRelDScalar[-k], DerivativeOf -> varRelScalar},
      {varRelDDScalar[-i, -j], Symmetric[{-i, -j}], DerivativeOf -> varRelScalar},
      {varRelDSym[-k, -i, -j], Symmetric[{-i, -j}], DerivativeOf -> varRelSym},
      {varRelDtSym[-i, -j], Symmetric[{-i, -j}], TimeDerivativeOf -> varRelSym}
    ];
    {
      Lookup[DeclaredVariable[varRelDScalar], {"Relation", "Base"}],
      Lookup[DeclaredVariable[varRelDDScalar], {"Relation", "Base"}],
      Lookup[DeclaredVariable[varRelDSym], {"Relation", "Base"}],
      Lookup[DeclaredVariable[varRelDtSym], {"Relation", "Base"}]
    },
    {{"DerivativeOf", varRelScalar}, {"DerivativeOf", varRelScalar}, {"DerivativeOf", varRelSym}, {"TimeDerivativeOf", varRelSym}},
    TestID -> "Relation-Declared"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the variable a relation names must be declared already; the var that fails is not declared *)
    {
      Catch[
        DefTensors[{varRelDNever[-k], DerivativeOf -> varRelNever}];
        "NoThrow",
        GeneratoFailure
      ],
      xTensorQ[varRelDNever],
      DeclaredVariable[varRelDNever]
    },
    {$Failed, False, Missing["NotDeclared", varRelDNever]},
    {ParseVar::EBase},
    TestID -> "Relation-DerivativeOf-UndeclaredBase-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the same holds for a time derivative *)
    Catch[
      DefTensors[{varRelDtNever[i], TimeDerivativeOf -> varRelNever}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EBase},
    TestID -> "Relation-TimeDerivativeOf-UndeclaredBase-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a variable is not its own derivative: it is not declared while its var is read *)
    Catch[
      DefTensors[{varRelSelf[-k], DerivativeOf -> varRelSelf}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EBase},
    TestID -> "Relation-DerivativeOf-Itself-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a derivative of a variable of equal rank has no derivative slot *)
    {
      Catch[
        DefTensors[{varRelDEqual[-k], DerivativeOf -> varRelVec}];
        "NoThrow",
        GeneratoFailure
      ],
      xTensorQ[varRelDEqual]
    },
    {$Failed, False},
    {ParseVar::EDerivativeOf},
    TestID -> "Relation-DerivativeOf-EqualRank-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* nor has a derivative of a variable of higher rank *)
    Catch[
      DefTensors[{varRelDHigher[-k], DerivativeOf -> varRelSym}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ParseVar::EDerivativeOf},
    TestID -> "Relation-DerivativeOf-HigherRank-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a time derivative has the slots of its variable: a lower and a higher rank do not fit *)
    {
      Catch[
        DefTensors[{varRelDtLower[i], TimeDerivativeOf -> varRelSym}];
        "NoThrow",
        GeneratoFailure
      ],
      Catch[
        DefTensors[{varRelDtHigher[-k, i], TimeDerivativeOf -> varRelVec}];
        "NoThrow",
        GeneratoFailure
      ]
    },
    {$Failed, $Failed},
    {ParseVar::ETimeDerivativeOf, ParseVar::ETimeDerivativeOf},
    TestID -> "Relation-TimeDerivativeOf-OtherRank-Stops"
  ]
];

(* ========================================= *)
(* Test: a relation gives the variable its shape *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a spec leaves the symmetry out: derivative slots commute, and the slots after them have the symmetry of the variable *)
    DefTensors[
      {varShpDVec[-k, i], DerivativeOf -> varRelVec},
      {varShpDSym[-k, -i, -j], DerivativeOf -> varRelSym},
      {varShpDDScalar[-i, -j], DerivativeOf -> varRelScalar},
      {varShpDDVec[-i, -j, k], DerivativeOf -> varRelVec},
      {varShpDDSym[-l, -m, -i, -j], DerivativeOf -> varRelSym},
      {varShpDtSym[-l, -m], TimeDerivativeOf -> varRelSym}
    ];
    DeclaredVariable[#]["Pairs"]& /@ {varShpDVec, varShpDSym, varShpDDScalar, varShpDDVec, varShpDDSym, varShpDtSym},
    {{}, {{2, 3, 1}}, {{1, 2, 1}}, {{1, 2, 1}}, {{1, 2, 1}, {3, 4, 1}}, {{1, 2, 1}}},
    TestID -> "Relation-GivesTheSymmetry"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the record has the order, the number of derivative slots; a time derivative has 0, and a record without a relation has none *)
    {
      DeclaredVariable[#]["Order"]& /@ {varShpDVec, varShpDSym, varShpDDScalar, varShpDDVec, varShpDDSym, varShpDtSym},
      KeyExistsQ[DeclaredVariable[varRelSym], "Order"]
    },
    {{1, 1, 2, 2, 2, 0}, False},
    TestID -> "Relation-GivesTheOrder"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* xAct has the symmetry the relation gives, and a spec that states it is the same declaration *)
    {
      varShpDSym[-k, -j, -i] // ToCanonical,
      varShpDDSym[-m, -l, -j, -i] // ToCanonical,
      varShpDtSym[-j, -i] // ToCanonical,
      SymmetryGroupOfTensor[varShpDSym] === SymmetryGroupOfTensor[varRelDSym],
      DeclaredVariable[varShpDSym]["Pairs"] === DeclaredVariable[varRelDSym]["Pairs"]
    },
    {varShpDSym[-k, -i, -j], varShpDDSym[-l, -m, -i, -j], varShpDtSym[-i, -j], True, True},
    TestID -> "Relation-SymmetryReachesXAct"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a symmetry that is stated must be the one the relation gives: not a pair across the derivative slot, *)
    (* and not another symmetry of the right pair. The var that fails is not declared *)
    {
      Catch[DefTensors[{varShpBad1[-k, -i, -j], Symmetric[{-k, -i}], DerivativeOf -> varRelSym}]; "NoThrow", GeneratoFailure],
      Catch[DefTensors[{varShpBad2[-k, -i, -j], Antisymmetric[{-i, -j}], DerivativeOf -> varRelSym}]; "NoThrow", GeneratoFailure],
      xTensorQ /@ {varShpBad1, varShpBad2},
      DeclaredVariable[varShpBad1]
    },
    {$Failed, $Failed, {False, False}, Missing["NotDeclared", varShpBad1]},
    {ParseVar::ESymmetry, ParseVar::ESymmetry},
    TestID -> "Relation-DerivativeOf-OtherSymmetry-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* derivative slots commute, and a time derivative has the symmetry of its variable *)
    {
      Catch[DefTensors[{varShpBad3[-k, -l, i], Antisymmetric[{-k, -l}], DerivativeOf -> varRelVec}]; "NoThrow", GeneratoFailure],
      Catch[DefTensors[{varShpBad4[-i, -j], Antisymmetric[{-i, -j}], TimeDerivativeOf -> varRelSym}]; "NoThrow", GeneratoFailure],
      xTensorQ /@ {varShpBad3, varShpBad4}
    },
    {$Failed, $Failed, {False, False}},
    {ParseVar::ESymmetry, ParseVar::ESymmetry},
    TestID -> "Relation-OtherSymmetry-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the slots after the derivative slots are those of the variable: up or down, and spatial or not, under any letters *)
    {
      Catch[DefTensors[{varShpDown[-k, -i], DerivativeOf -> varRelVec}]; "NoThrow", GeneratoFailure],
      Catch[DefTensors[{varShpLetter[-k, a], DerivativeOf -> varRelVec}]; "NoThrow", GeneratoFailure],
      xTensorQ /@ {varShpDown, varShpLetter}
    },
    {$Failed, $Failed, {False, False}},
    {ParseVar::ESlots, ParseVar::ESlots},
    TestID -> "Relation-DerivativeOf-OtherSlots-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the same holds for a time derivative, which has the slots of its variable *)
    {
      Catch[DefTensors[{varShpDtDown[-i], TimeDerivativeOf -> varRelVec}]; "NoThrow", GeneratoFailure],
      xTensorQ[varShpDtDown]
    },
    {$Failed, False},
    {ParseVar::ESlots},
    TestID -> "Relation-TimeDerivativeOf-OtherSlots-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a derivative has one or two derivative slots *)
    {
      Catch[DefTensors[{varShpD3[-k, -l, -m], DerivativeOf -> varRelScalar}]; "NoThrow", GeneratoFailure],
      xTensorQ[varShpD3]
    },
    {$Failed, False},
    {ParseVar::EDerivativeOf},
    TestID -> "Relation-DerivativeOf-Order3-Stops"
  ]
];

(* ========================================= *)
(* Test: DefTensors *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* DefTensors declares each var and returns the var specs *)
    {
      DefTensors[{varDefsTest1[i], PrintAs -> "a"}, {varDefsTest2[-i, -j], Symmetric[{-i, -j}]}],
      xTensorQ[varDefsTest1],
      xTensorQ[varDefsTest2]
    },
    {
      {{varDefsTest1[i], PrintAs -> "a"}, {varDefsTest2[-i, -j], Symmetric[{-i, -j}]}},
      True,
      True
    },
    TestID -> "DefTensors-DeclaresAndReturnsSpecs"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a declared variable has a record: the facts of its declaration, and no storage *)
    {
      DeclaredVariable[varDefsTest1],
      DeclaredVariable[varDefsTest2] === ParseVar[{varDefsTest2[-i, -j], Symmetric[{-i, -j}]}]
    },
    {
      <|"Head" -> varDefsTest1, "Name" -> "varDefsTest1", "Slots" -> {i}, "Spatial" -> {True}, "Pairs" -> {}, "PrintAs" -> "a", "Relation" -> None, "Base" -> None|>,
      True
    },
    TestID -> "DefTensors-DeclaredHasARecordWithoutStorage"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a declared variable is not bound: a node of a program has nothing to write *)
    BoundQ[DeclaredVariable[varDefsTest1]],
    False,
    TestID -> "DefTensors-DeclaredIsNotBound"
  ]
];

(* ========================================= *)
(* Test: the store of the records *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a head that was never declared has no record; that is an answer, not a failure *)
    DeclaredVariable[varStoreTestNever],
    Missing["NotDeclared", varStoreTestNever],
    TestID -> "DeclaredVariable-NotDeclared-Missing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* RecordBinding adds storage, chart and components to the record the declaration wrote *)
    DefTensors[{varStoreTest1[i], PrintAs -> "s1"}];
    RecordBinding[varStoreTest1, "Temp", testCart, {<|"Slot" -> 0|>}];
    DeclaredVariable[varStoreTest1],
    <|"Head" -> varStoreTest1, "Name" -> "varStoreTest1", "Slots" -> {i}, "Spatial" -> {True}, "Pairs" -> {}, "PrintAs" -> "s1", "Relation" -> None, "Base" -> None,
      "Storage" -> "Temp", "Chart" -> testCart, "Components" -> {<|"Slot" -> 0|>}|>,
    TestID -> "RecordBinding-ExtendsTheDeclaredRecord"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* storage is given once, and the first stays *)
    {
      Catch[
        RecordBinding[varStoreTest1, "Grid", testCart, {}];
        "NoThrow",
        GeneratoFailure
      ],
      DeclaredVariable[varStoreTest1]["Storage"]
    },
    {$Failed, "Temp"},
    {RecordBinding::EState},
    TestID -> "RecordBinding-BoundHead-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a head that is not declared has no record to extend, and gets none *)
    {
      Catch[
        RecordBinding[varStoreTestNever, "Grid", testCart, {}];
        "NoThrow",
        GeneratoFailure
      ],
      DeclaredVariable[varStoreTestNever]
    },
    {$Failed, Missing["NotDeclared", varStoreTestNever]},
    {RecordBinding::EState},
    TestID -> "RecordBinding-NotDeclared-Stops"
  ]
];

(* ========================================= *)
(* Test: GetDefaultManifold *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* GetDefaultManifold should return a symbol when manifolds exist *)
    Module[{result = GetDefaultManifold[]},
      Head[result] === Symbol && MemberQ[$Manifolds, result]
    ],
    True,
    TestID -> "GetDefaultManifold-ReturnsFirstManifold"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* GetDefaultManifold should return the first manifold in $Manifolds *)
    GetDefaultManifold[] === $Manifolds[[1]],
    True,
    TestID -> "GetDefaultManifold-ReturnsFirstInList"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* GetDefaultManifold should stop the run when no manifolds exist *)
    Block[{$Manifolds = {}},
      Catch[
        GetDefaultManifold[];
        "NoThrow",
        GeneratoFailure
      ]
    ],
    $Failed,
    {GetDefaultManifold::NoManifolds},
    TestID -> "GetDefaultManifold-EmptyManifolds-Stops"
  ]
];

(* ========================================= *)
(* Test: GetDefaultChart *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* GetDefaultChart should return a symbol *)
    Head[GetDefaultChart[]] === Symbol || GetDefaultChart[] === Null,
    True,
    TestID -> "GetDefaultChart-ReturnsSymbolOrNull"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* GetDefaultChart should stop the run when no manifolds exist *)
    Block[{$Manifolds = {}},
      Catch[
        GetDefaultChart[];
        "NoThrow",
        GeneratoFailure
      ]
    ],
    $Failed,
    {GetDefaultManifold::NoManifolds},
    TestID -> "GetDefaultChart-EmptyManifolds-Stops"
  ]
];

(* ========================================= *)
(* Test: GetDim *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* GetDim should return a valid dimension (1-10) *)
    Module[{dim = GetDim[]},
      IntegerQ[dim] && dim >= 1 && dim <= 10
    ],
    True,
    TestID -> "GetDim-ReturnsValidDimension"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* GetDim should stop the run when no manifolds exist *)
    Block[{$Manifolds = {}},
      Catch[
        GetDim[];
        "NoThrow",
        GeneratoFailure
      ]
    ],
    $Failed,
    {GetDefaultManifold::NoManifolds},
    TestID -> "GetDim-EmptyManifolds-Stops"
  ]
];

(* ========================================= *)
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["VariableTests.wl completed."]];
