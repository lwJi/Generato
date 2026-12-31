(* ::Package:: *)

(* ProgramTests.wl *)
(* Unit tests for Generato`Program module: a node is inert, Generate checks every node before anything is computed *)
(* and reports every problem with its position, and a program that passes is lowered, rendered and written once *)
(* A node is about a varlist, whose variables it may name by their heads, or about one component, and a binding takes the variables a module declared *)
(* What the statements keep across the barriers of a backend is held to what the Generate call states *)
(* A Field node stands for the loads of one component of a field and of what declares a relation to it, with the modes the backend names *)
(* A Contribution node stores one part of an equation that is set in parts: its place among the stages of the equation says what it assigns to and how, *)
(* and a program that does not store each part of each component once, in the order of the stages, is not generated *)
(* A name of the surface a script had before, when its main content was held and printed, stops the run *)
(* The store of the records lasts as long as the kernel, like the xAct tensors, so each test uses heads of its own *)

If[Environment["QUIET"] =!= "1", Print["Loading ProgramTests.wl..."]];

(* Load Generato which includes Program *)
If[!MemberQ[$Packages, "Generato`Program`"],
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
SetGridPointIndex["[[ijk]]"];
SetTilePointIndex["[[tI]]"];

progTestGridVarlist = GridTensors[{progTestS[], PrintAs -> "s"}, {progTestU[i], PrintAs -> "u"}];

progTestOutVarlist = GridTensors[{progTestR[i]}];

progTestTileVarlist = TileTensors[{progTestT[i]}];

progTestTempVarlist = TempTensors[{progTestV[i]}];

(* A derivative that declares what it is a derivative of, and a variable of the same shape that declares nothing *)
progTestDerivVarlist = TempTensors[{progTestDS[-i], DerivativeOf -> progTestS}];

progTestPlainVarlist = TempTensors[{progTestP[-i]}];

(* A time derivative that declares what it is the time derivative of *)
progTestDtVarlist = GridTensors[{progTestDtU[i], TimeDerivativeOf -> progTestU}];

(* A variable that is declared and not bound, and a bound derivative of it *)
progTestDeclaredVarlist = DefTensors[{progTestD[i]}];

progTestDDVarlist = TempTensors[{progTestDD[-k, i], DerivativeOf -> progTestD}];

(* A symmetric variable: the mirror of one of its components is not an independent component *)
progTestSymVarlist = GridTensors[{progTestM[-i, -j], Symmetric[{-i, -j}]}];

(* What a module holds: variables that are declared and name no storage, for a test to bind *)
progTestModuleVars = DefTensors[{progTestMA[], PrintAs -> "a"}, {progTestMB[i]}];

(* A variable whose equation counts how often it is evaluated *)
progTestCountedVarlist = TempTensors[{progTestW[i]}];

(* A variable whose equation ends in a throw Generato did not raise *)
progTestThrowingVarlist = TempTensors[{progTestX[i]}];

(* Variables whose equations read a variable that is declared and not bound: a vector, and a scalar *)
progTestDeclaredScalar = DefTensors[{progTestDN[]}];

progTestNoValueVarlist = TempTensors[{progTestN[i]}, {progTestNS[]}];

SetEQN[progTestN[i_], progTestS[] progTestD[i]];

SetEQN[progTestNS[], 2 progTestDN[]];

(* Variables whose equations read what has no value: a variable that is declared and not bound, named only by a function the equation calls, and a tensor defined outside Generato that was given no value *)
progTestHiddenVarlist = TempTensors[{progTestNH[i]}, {progTestNX[i]}];

progTestHidden[index_] := progTestD[index];

SetEQNDelayed[progTestNH[i_], progTestS[] progTestHidden[i]];

DefTensor[progTestExt[i], TestM3];

SetEQN[progTestNX[i_], progTestS[] progTestExt[i]];

(* A variable whose equation names a variable that is declared and not bound and reads no component of it: the equation puts a bound variable in its place *)
progTestAwayVarlist = TempTensors[{progTestNA[i]}];

SetEQNDelayed[progTestNA[i_], (progTestS[] progTestD[i]) /. progTestD[index_] :> progTestU[index]];

(* Variables whose equations read what has no value though every variable in them is bound: a derivative, and a tensor on an index the left-hand side does not name *)
progTestResidueVarlist = TempTensors[{progTestND[]}, {progTestNF[i]}];

SetEQN[progTestND[], progTestU[k] testCD[-k][progTestS[]]];

SetEQN[progTestNF[i_], progTestU[j]];

(* Variables whose equations evaluate to what is no C code though nothing in them lacks a value: an If whose condition is neither True nor False, the Null of a body that ends in ";", and a Lie derivative, whose tensor on a stray index is in its head *)
progTestNotCVarlist = TempTensors[{progTestCI[i]}, {progTestCN[i]}, {progTestCL[i]}];

SetEQNDelayed[progTestCI[i_], If[progTestFlag > 0, progTestU[i], 2 progTestU[i]]];

SetEQNDelayed[progTestCN[i_], (progTestU[i];)];

SetEQN[{CheckRHS -> False}, progTestCL[i_], LieD[progTestU[k]][progTestS[]] progTestU[i]];

(* Variables whose equations name what the C code defines: a constant that is declared, and a name nothing declared. progTestRhs is what a replace rule writes *)
DefConstantSymbol[progTestConst];

DefConstantSymbol[progTestRhs];

progTestNameVarlist = TempTensors[{progTestCK[i]}, {progTestCU[i]}];

SetEQN[progTestCK[i_], progTestConst progTestU[i]];

SetEQNDelayed[progTestCU[i_], progTestUndeclared progTestU[i]];

(* Variables whose right-hand sides a list does not keep, or that are not one expression: Nothing, alone and in a sum, and the number 1, which a replace rule turns into a Sequence *)
progTestVanishVarlist = TempTensors[{progTestQN[]}, {progTestQP[]}, {progTestQS[]}];

SetEQNDelayed[progTestQN[], Nothing];

SetEQNDelayed[progTestQP[], progTestS[] + Nothing];

SetEQN[progTestQS[], 1];

(*
  Variables of the value storages, bound in an order that is not the one an equation reads them in: a grid vector,
  a tile vector and a grid scalar. A temporary and a grid variable have equations that read them
*)
progTestValueVectorVarlist = GridValues[{progTestGB[i]}];

progTestValueTileVarlist = TileValues[{progTestGT[i]}];

progTestValueScalarVarlist = GridValues[{progTestGA[]}];

progTestValueVarlist = Join[progTestValueVectorVarlist, progTestValueTileVarlist, progTestValueScalarVarlist];

progTestValueTempVarlist = TempTensors[{progTestGW[i]}];

progTestValueOutVarlist = GridTensors[{progTestGR[i]}];

SetEQN[progTestGW[i_], progTestGA[] progTestGT[i] + progTestGB[i]];

SetEQN[progTestGR[i_], progTestGW[i] + progTestGA[] progTestGB[i] + progTestU[i]];

(*
  Variables whose equations have rational coefficients: a third, two thirds in a difference, a half beside a
  negative power, a half of a product one of whose factors is a sum with a sixth in it, beside a third that is a
  term, and a negative half beside a rational power. progTestConst is a declared constant
*)
progTestRealVarlist = TempTensors[{progTestRA[]}, {progTestRB[]}, {progTestRC[]}, {progTestRD[]}, {progTestRE[]}];

SetEQN[progTestRA[], 1/3 progTestS[]];

SetEQN[progTestRB[], progTestConst - 2/3 progTestS[]];

SetEQN[progTestRC[], 1/2 progTestS[] ^ -2 progTestConst];

SetEQN[progTestRD[], 1/2 progTestConst (progTestS[] - 1/6 progTestConst ^ 2) + 1/3];

SetEQN[progTestRE[], -1/2 progTestS[] + progTestConst ^ (1/3)];

(*
  Fields for what a program keeps across a barrier, bound as grid values: the scalars F and G and the vector V. A
  temporary has an equation that reads the fields its name says
*)
progTestFieldVarlist = GridValues[{progTestFieldF[]}, {progTestFieldG[]}, {progTestFieldV[i]}];

progTestReadsVarlist = TempTensors[{progTestReadsF[]}, {progTestReadsG[]}, {progTestReadsFAndG[]}];

SetEQN[progTestReadsF[], 2 progTestFieldF[]];

SetEQN[progTestReadsG[], 2 progTestFieldG[]];

SetEQN[progTestReadsFAndG[], progTestFieldF[] progTestFieldG[]];

(*
  Fields for the Field node, bound as grid values, with what is read from their stencils, bound as temporaries:
  - a vector with a first and a second derivative and a dissipation. The second derivative is bound before the
    first, and the dissipation before both, which is not the order their loads stand in
  - a scalar with a first derivative and a dissipation, and no second derivative
  - a scalar nothing declares a relation to
  - a symmetric field with a first derivative, whose component 21 is not an independent one
*)
progTestFieldNodeVarlist =
  GridValues[
    {progTestVectorField[i]},
    {progTestScalarField[]},
    {progTestBareField[]},
    {progTestSymmetricField[-i, -j], Symmetric[{-i, -j}]}
  ];

progTestFromStencilsVarlist =
  TempTensors[
    {progTestDissVectorField[i], DissipationOf -> progTestVectorField},
    {progTestDDVectorField[-k, -l, i], DerivativeOf -> progTestVectorField},
    {progTestDVectorField[-k, i], DerivativeOf -> progTestVectorField},
    {progTestDScalarField[-k], DerivativeOf -> progTestScalarField},
    {progTestDissScalarField[], DissipationOf -> progTestScalarField},
    {progTestDSymmetricField[-k, -i, -j], DerivativeOf -> progTestSymmetricField}
  ];

SetEQN[progTestV[i_], progTestS[] progTestU[i]];

SetEQN[progTestR[i_], progTestV[i]];

SetEQN[{SuffixName -> "alt"}, progTestR[i_], 2 progTestV[i]];

SetEQN[progTestDtU[i_], progTestV[i]];

(* Only the first component of progTestT has a right-hand side *)
SetEQN[progTestT[{1, testCart}], progTestU[{1, testCart}]];

progTestCount = 0;

SetEQNDelayed[progTestW[i_], (progTestCount++; progTestU[i])];

SetEQNDelayed[progTestX[i_], Throw["not raised by Generato"]];

(* A formatter that keeps each statement it is handed, and says which one it is, with the mode and the component *)
progTestStatements = {};

progTestKeepAs[text_String] :=
  Function[statement, AppendTo[progTestStatements, statement]; {text <> " " <> statement["Mode"] <> " " <> statement["Component", "Name"]}];

(* A backend with a load per storage, a load that reads a relation, and the stores of the defaults but for two *)
DefineBackend["progTestKeep", <|
  "Load" -> <|
    "In" -> <|"Grid" -> progTestKeepAs["grid"], "Tile" -> progTestKeepAs["tile"]|>,
    "Derivs" -> <|"Temp" -> Requires["DerivativeOf", progTestKeepAs["deriv"]]|>
  |>,
  "Store" -> <|"Out" -> <|All -> progTestKeepAs["store"]|>, "Temp" -> <|All -> progTestKeepAs["store"]|>|>
|>];

(* A backend whose store reads a time derivative: the store is marked, so it is handed "Base" *)
DefineBackend["progTestKeepDt", <|
  "Store" -> <|"Out" -> <|All -> Requires["TimeDerivativeOf", progTestKeepAs["store"]]|>|>
|>];

(* A backend that states nothing: it has the stores of the defaults and no load *)
DefineBackend["progTestPlain", <||>];

(* A backend that loads the value storages too: the pointer of a component, and its value, which the table says brings the value into scope *)
DefineBackend["progTestValue", <|
  "Extends" -> "progTestKeep",
  "Load" -> <|
    "In" -> <|"GridValue" -> LoadsValue[progTestKeepAs["value"]], "TileValue" -> LoadsValue[progTestKeepAs["value"]]|>,
    "Pointer" -> <|"GridValue" -> progTestKeepAs["pointer"], "TileValue" -> progTestKeepAs["pointer"]|>
  |>
|>];

(*
  A backend with a second load of a value under a mode of its own, "ValueAgain", marked like the first, and one
  that states its own formatter for "In" on a grid value and leaves the mark out
*)
DefineBackend["progTestValueAgain", <|
  "Extends" -> "progTestValue",
  "Load" -> <|"ValueAgain" -> <|"GridValue" -> LoadsValue[progTestKeepAs["again"]]|>|>
|>];

DefineBackend["progTestValueNoMark", <|
  "Extends" -> "progTestValue",
  "Load" -> <|"In" -> <|"GridValue" -> progTestKeepAs["unmarked"]|>|>
|>];

(*
  A backend with a load that ends with a barrier, "Stencils", which the table says with the mark Barrier. It has
  the two value loads of progTestValueAgain, "In" and "ValueAgain". The one after it has the barrier too, and the
  "In" of progTestValueNoMark, which is not marked for a grid value
*)
DefineBackend["progTestBarrier", <|
  "Extends" -> "progTestValueAgain",
  "Load" -> <|"Stencils" -> <|"GridValue" -> Barrier[progTestKeepAs["stencils"]]|>|>
|>];

DefineBackend["progTestBarrierWithoutAValueLoad", <|
  "Extends" -> "progTestValueNoMark",
  "Load" -> <|"Stencils" -> <|"GridValue" -> Barrier[progTestKeepAs["stencils"]]|>|>
|>];

(*
  A backend that states the loads of a field: the stencils of a component under "StencilsFirst" or, with the
  second derivatives, "StencilsSecond", a derivative under "FromStencils" and the dissipation under "Dissipation".
  The one after it has the same loads and does not state "Field"
*)
progTestFieldLoads = <|
  "StencilsFirst" -> <|"GridValue" -> progTestKeepAs["stencils"]|>,
  "StencilsSecond" -> <|"GridValue" -> progTestKeepAs["stencils"]|>,
  "FromStencils" -> <|"Temp" -> Requires["DerivativeOf", progTestKeepAs["derivative"]]|>,
  "Dissipation" -> <|"Temp" -> Requires["DissipationOf", progTestKeepAs["dissipation"]]|>
|>;

DefineBackend["progTestField", <|
  "Extends" -> "progTestValue",
  "Load" -> progTestFieldLoads,
  "Field" -> <|"Stencils" -> {"StencilsFirst", "StencilsSecond"}, "Derivative" -> "FromStencils", "Dissipation" -> "Dissipation"|>
|>];

DefineBackend["progTestFieldLoadsWithoutField", <|
  "Extends" -> "progTestValue",
  "Load" -> progTestFieldLoads
|>];

progTestFile = FileNameJoin[{$TemporaryDirectory, "generato_program_test.hxx"}];

(*
  progTestGenerate - hands a program to Generate, to be written through a
  backend to a file of the tests. It returns the lines of the file between
  its header and its footer, or $Failed if the run stopped; the file is
  gone after either. What follows the program is handed on as it is: the
  options of Generate.
*)
progTestGenerate[backend_String, program_, options___] :=
  Module[{result, lines},
    progTestStatements = {};
    If[FileExistsQ[progTestFile], DeleteFile[progTestFile]];
    SetHeaderGuard[False];
    result = Catch[Generate[backend, progTestFile, program, options], GeneratoFailure];
    If[result === $Failed,
      $Failed
      ,
      lines = StringSplit[ReadString[progTestFile], "\n", All];
      DeleteFile[progTestFile];
      lines[[4 ;; -4]]
    ]
  ];

(* The problems the check finds in a program, as {tag, position, arguments...}, without a message *)
progTestProblems[backend_String, program_List] :=
  Join @@ MapIndexed[Generato`Program`Private`NodeProblems[ResolveBackend[backend], #1, First[#2]]&, Flatten[program]];

(* The same for a program with Field nodes: the nodes are those Generate binds, with the loads of each Field node in its place *)
progTestProblemsWithFieldsExpanded[backend_String, program_List] :=
  With[{table = ResolveBackend[backend]},
    Join @@ MapIndexed[Generato`Program`Private`NodeProblems[table, #1, First[#2]]&, Generato`Program`Private`ExpandNodes[table, program]]
  ];

(* ========================================= *)
(* Test: a node is inert *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* Load and Store have no definition: a node evaluates to itself, a value with the arguments it was given *)
    Module[{load = Load[progTestGridVarlist, "In"], store = Store[progTestOutVarlist, "Out", SuffixName -> "alt"]},
      {
        Head[load], List @@ load === {progTestGridVarlist, "In"},
        Head[store], List @@ store === {progTestOutVarlist, "Out", SuffixName -> "alt"},
        DownValues[Load], UpValues[Load], SubValues[Load],
        DownValues[Store], UpValues[Store], SubValues[Store]
      }
    ],
    {Load, True, Store, True, {}, {}, {}, {}, {}, {}},
    TestID -> "Node-EvaluatesToItself"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* building a program generates nothing and changes no state, whatever its nodes ask for: *)
    (* a mode no backend has, a variable that is not bound, an equation that would count or throw *)
    ResetContext[];
    progTestCount = 0;
    If[FileExistsQ[progTestFile], DeleteFile[progTestFile]];
    Module[{before = GetConfiguration[], bound = DeclaredVariable[progTestU], program},
      program = {
        "// a line",
        Load[progTestGridVarlist, "NoSuchMode"],
        {Load[progTestDeclaredVarlist, "In"], Store[progTestCountedVarlist, "Temp"]},
        Store[progTestThrowingVarlist, "Temp"]
      };
      {Length[Flatten[program]], GetConfiguration[] === before, DeclaredVariable[progTestU] === bound, progTestCount, FileExistsQ[progTestFile]}
    ],
    {5, True, True, 0, False},
    TestID -> "Node-BuildingAProgramIsInert"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the options of a node are named once, with what a node without them means; a Load takes none *)
    {Options[Load], OptionValue[Store, {}, {SuffixName, ExtraReplaceRules}]},
    {{}, {"", {}}},
    TestID -> "Node-Options"
  ]
];

(* ========================================= *)
(* Test: Generate lowers, renders and writes *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* the program is flattened and read top to bottom: a string is a line, a node is the lines of its components, *)
    (* in the order of the varlist; a list nested to any depth is its elements, and an empty one is nothing *)
    ResetContext[];
    progTestGenerate["progTestKeep",
      {
        "// top",
        {Load[progTestGridVarlist, "In"], {}, {{"// nested"}}},
        Store[progTestTempVarlist, "Temp"],
        Table[If[k == 2, {}, "// " <> ToString[k]], {k, 3}],
        ""
      }
    ],
    {
      "// top",
      "grid In progTestS", "grid In progTestU1", "grid In progTestU2", "grid In progTestU3",
      "// nested",
      "store Temp progTestV1", "store Temp progTestV2", "store Temp progTestV3",
      "// 1", "// 3",
      ""
    },
    TestID -> "Generate-FlattensAndKeepsTheOrder"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Generate writes the file once, with its header and footer, and returns its name *)
    ResetContext[];
    SetPrintDate[False];
    If[FileExistsQ[progTestFile], DeleteFile[progTestFile]];
    {
      Generate["progTestKeep", progTestFile, {"// only"}] === progTestFile,
      progTestText = ReadString[progTestFile];
      DeleteFile[progTestFile];
      progTestText
    },
    {
      True,
      "/* generato_program_test.hxx */\n" <>
      "/* Produced with Generato */\n" <>
      "\n" <>
      "#ifndef GENERATO_PROGRAM_TEST_HXX\n" <>
      "#define GENERATO_PROGRAM_TEST_HXX\n" <>
      "\n" <>
      "// only\n" <>
      "\n" <>
      "#endif // #ifndef GENERATO_PROGRAM_TEST_HXX\n" <>
      "\n" <>
      "/* generato_program_test.hxx */\n"
    },
    TestID -> "Generate-WritesTheFileAndReturnsItsName"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a node is lowered to one statement per component record. A statement carries the records as binding *)
    (* wrote them and the configuration as it is when Generate is called, and a Store its right-hand side. *)
    (* A formatter that is not marked with Requires is handed it without "Base" *)
    ResetContext[];
    SetTempVariableType["progTestReal"];
    progTestGenerate["progTestKeep", {Load[Take[progTestGridVarlist, 1], "In"], Store[progTestTempVarlist, "Temp"]}];
    {
      First[progTestStatements] === KeyDrop[LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestS], First[DeclaredVariable[progTestS]["Components"]]], "Base"],
      Keys /@ progTestStatements,
      Union[#["Variable"]& /@ Rest[progTestStatements]] === {DeclaredVariable[progTestV]},
      (#["Component"]& /@ Rest[progTestStatements]) === DeclaredVariable[progTestV]["Components"],
      Union[#["Config"]& /@ progTestStatements] === {GetConfiguration[]},
      First[progTestStatements]["Config", "TempVariableType"],
      ToString[#["RHS"], InputForm]& /@ Rest[progTestStatements]
    },
    {
      True,
      {
        {"Kind", "Mode", "Variable", "Component", "Config"},
        {"Kind", "Mode", "Variable", "Component", "RHS", "Config"},
        {"Kind", "Mode", "Variable", "Component", "RHS", "Config"},
        {"Kind", "Mode", "Variable", "Component", "RHS", "Config"}
      },
      True,
      True,
      True,
      "progTestReal",
      {"progTestS[[ijk]]*progTestU1[[ijk]]", "progTestS[[ijk]]*progTestU2[[ijk]]", "progTestS[[ijk]]*progTestU3[[ijk]]"}
    },
    TestID -> "Generate-OneSelfContainedStatementPerComponent"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the storage a formatter is looked up under is the one the variable is bound with: no node states it, *)
    (* and one mode loads a grid variable and a tile variable each through its own formatter *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep", {Load[Take[progTestGridVarlist, 1], "In"], Load[progTestTileVarlist, "In"]}],
      #["Variable", "Storage"]& /@ progTestStatements
    },
    {
      {"grid In progTestS", "tile In progTestT1", "tile In progTestT2", "tile In progTestT3"},
      {"Grid", "Tile", "Tile", "Tile"}
    },
    TestID -> "Generate-StorageComesFromTheBinding"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a load that reads a relation is handed the record of the variable the declaration names *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep", {Load[progTestDerivVarlist, "Derivs"]}],
      Union[#["Base"]& /@ progTestStatements] === {DeclaredVariable[progTestS]}
    },
    {{"deriv Derivs progTestDS1", "deriv Derivs progTestDS2", "deriv Derivs progTestDS3"}, True},
    TestID -> "Generate-LoadThatReadsARelation"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Store statement carries the record a declared relation names, as a Load statement does, to a marked formatter *)
    ResetContext[];
    {
      progTestGenerate["progTestKeepDt", {Store[progTestDtVarlist, "Out"]}],
      Union[#["Base"]& /@ progTestStatements] === {DeclaredVariable[progTestU]}
    },
    {{"store Out progTestDtU1", "store Out progTestDtU2", "store Out progTestDtU3"}, True},
    TestID -> "Generate-StoreCarriesTheRecordOfARelation"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* SuffixName selects which of the equations set for a variable is written; an option may be named by a string *)
    ResetContext[];
    progTestGenerate["progTestKeep",
      {
        Store[progTestOutVarlist, "Out"],
        Store[progTestOutVarlist, "Out", SuffixName -> "alt"],
        Store[progTestOutVarlist, "Out", "SuffixName" -> "alt"]
      }
    ];
    ToString[#["RHS"], InputForm]& /@ progTestStatements[[{1, 4, 7}]],
    {"progTestV1", "2*progTestV1", "2*progTestV1"},
    TestID -> "Generate-SuffixNameSelectsTheEquation"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* ExtraReplaceRules are applied to the right-hand side and to what the equation assigns to, not to the name. *)
    (* What a rule writes into the right-hand side is C code like the rest of it: progTestRhs is a declared constant *)
    (* What is rewritten is the statement's copy of the component, and the record binding wrote is left as it is *)
    ResetContext[];
    progTestGenerate["progTestKeep",
      {Store[progTestOutVarlist, "Out", ExtraReplaceRules -> {progTestV1 -> progTestRhs, progTestR1[[ijk]] -> progTestLhs}]}
    ];
    Append[
      {ToString[#["RHS"], InputForm], ToString[#["Component", "Expr"], InputForm], #["Component", "Name"]}& /@ Take[progTestStatements, 2],
      ToString[First[DeclaredVariable[progTestR]["Components"]]["Expr"], InputForm]
    ],
    {
      {"progTestRhs", "progTestLhs", "progTestR1"},
      {"progTestV2", "progTestR2[[ijk]]", "progTestR2"},
      "progTestR1[[ijk]]"
    },
    TestID -> "Generate-ExtraReplaceRules"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* A Store statement is made of the bound node: its rules rewrite both sides, in the chart of the variable record, *)
    (* and an answer that is no right-hand side, that of a component no rule of the equation matches, is not rewritten *)
    ResetContext[];
    With[{node = <|"Mode" -> "Out", "Suffix" -> "", "Rules" -> {progTestV1 -> progTestRhs, progTestR1[[ijk]] -> progTestLhs, _Missing -> progTestRhs}|>},
      {
        {#["Kind"], #["Mode"], ToString[#["RHS"], InputForm], ToString[#["Component", "Expr"], InputForm]}& @
          StoreStatement[GetConfiguration[], node, DeclaredVariable[progTestR], First[DeclaredVariable[progTestR]["Components"]]],
        StoreStatement[GetConfiguration[], node, DeclaredVariable[progTestT], DeclaredVariable[progTestT]["Components"][[2]]]["RHS"]
      }
    ],
    {{"Store", "Out", "progTestRhs", "progTestLhs"}, Missing["NoRule"]},
    TestID -> "StoreStatement-RulesRewriteBothSides"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* RealCoefficients is off unless a script sets it: a right-hand side holds its rational coefficients, and *)
    (* CText writes each as a division by a real, or as a real factor where it is negative and stands first *)
    ResetContext[];
    progTestGenerate["progTestKeep", {Store[progTestRealVarlist, "Temp"]}];
    {
      Union[#["Config", "RealCoefficients"]& /@ progTestStatements],
      ToString[#["RHS"], InputForm]& /@ progTestStatements,
      CText[#["RHS"]]& /@ progTestStatements
    },
    {
      {False},
      {
        "progTestS[[ijk]]/3",
        "progTestConst - (2*progTestS[[ijk]])/3",
        "progTestConst/(2*progTestS[[ijk]]^2)",
        "(4 - progTestConst^3 + 6*progTestConst*progTestS[[ijk]])/12",
        "progTestConst^(1/3) - progTestS[[ijk]]/2"
      },
      {
        "progTestS[ijk]/3.",
        "progTestConst - (2*progTestS[ijk])/3.",
        "progTestConst/(2.*Power(progTestS[ijk],2))",
        "(4 - Power(progTestConst,3) + 6*progTestConst*progTestS[ijk])/12.",
        "Power(progTestConst,0.3333333333333333) - progTestS[ijk]/2."
      }
    },
    TestID -> "Generate-RealCoefficients-OffByDefault-RationalsAsTheyAre"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* with RealCoefficients set, a rational that is a factor of a product is its machine real in the statement, *)
    (* so the text has a factor where it had a division by a real. A negative power stays a division, a rational *)
    (* power stays a power, and no formatter is asked: the statement a formatter is handed holds the reals *)
    ResetContext[];
    SetRealCoefficients[True];
    progTestGenerate["progTestKeep", {Store[progTestRealVarlist, "Temp"]}];
    {
      Union[#["Config", "RealCoefficients"]& /@ progTestStatements],
      ToString[#["RHS"], InputForm]& /@ progTestStatements,
      CText[#["RHS"]]& /@ progTestStatements,
      Cases[#["RHS"]& /@ progTestStatements, _Rational, {0, Infinity}]
    },
    {
      {True},
      {
        "0.3333333333333333*progTestS[[ijk]]",
        "progTestConst - 0.6666666666666666*progTestS[[ijk]]",
        "(0.5*progTestConst)/progTestS[[ijk]]^2",
        "0.08333333333333333*(4 - progTestConst^3 + 6*progTestConst*progTestS[[ijk]])",
        "progTestConst^(1/3) - 0.5*progTestS[[ijk]]"
      },
      {
        "0.3333333333333333*progTestS[ijk]",
        "progTestConst - 0.6666666666666666*progTestS[ijk]",
        "(0.5*progTestConst)/Power(progTestS[ijk],2)",
        "0.08333333333333333*(4 - Power(progTestConst,3) + \n    6*progTestConst*progTestS[ijk])",
        "Power(progTestConst,0.3333333333333333) - 0.5*progTestS[ijk]"
      },
      {1/3}
    },
    TestID -> "Generate-RealCoefficients-RationalFactorsAreMachineReals"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* every product of the right-hand side is read, also one in a sum that is itself a factor: a right-hand *)
    (* side that is not simplified keeps its sixth inside its half. A rational that is a term is left to CText, *)
    (* which writes it as a real *)
    ResetContext[];
    SetSimplifyEquation[False];
    With[
      {
        node = <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {}|>,
        variable = DeclaredVariable[progTestRD]
      },
      {
        CText[StoreStatement[GetConfiguration[], node, variable, First[variable["Components"]]]["RHS"]],
        SetRealCoefficients[True];
        CText[StoreStatement[GetConfiguration[], node, variable, First[variable["Components"]]]["RHS"]]
      }
    ],
    {
      "0.3333333333333333 + (progTestConst*\n     (-0.16666666666666666*Power(progTestConst,2) + progTestS[ijk]))/2.",
      "0.3333333333333333 + 0.5*progTestConst*\n   (-0.16666666666666666*Power(progTestConst,2) + progTestS[ijk])"
    },
    TestID -> "StoreStatement-RealCoefficients-EveryProductAtEveryDepth"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the rules of the node come first, so a rule written against a rational still finds it; the key is read *)
    (* from the configuration the statement is made with *)
    ResetContext[];
    With[
      {
        variable = DeclaredVariable[progTestRA],
        on = Append[GetConfiguration[], "RealCoefficients" -> True]
      },
      ToString[#, InputForm]& /@ {
        StoreStatement[on, <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {Rational[1, 3] -> progTestRhs}|>, variable, First[variable["Components"]]]["RHS"],
        StoreStatement[on, <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {}|>, variable, First[variable["Components"]]]["RHS"],
        StoreStatement[GetConfiguration[], <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {}|>, variable, First[variable["Components"]]]["RHS"]
      }
    ],
    {"progTestRhs*progTestS[[ijk]]", "0.3333333333333333*progTestS[[ijk]]", "progTestS[[ijk]]/3"},
    TestID -> "StoreStatement-RealCoefficients-AfterTheRulesOfTheNode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a key that lowering reads is True or False, and a configuration without one gives no right-hand side: the *)
    (* call that reads the key is left as it is, which is no C code, so the guard of lowering stops at it. It *)
    (* was a right-hand side with its rationals for a configuration without "RealCoefficients" *)
    ResetContext[];
    With[
      {
        node = <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {}|>,
        variable = DeclaredVariable[progTestRA]
      },
      Function[config,
        With[{rhs = StoreStatement[config, node, variable, First[variable["Components"]]]["RHS"]},
          {Head[rhs], NonCParts[rhs, BoundValues[]] === {}}
        ]
      ] /@ {
        GetConfiguration[],
        KeyDrop[GetConfiguration[], "SimplifyEquation"],
        KeyDrop[GetConfiguration[], "RealCoefficients"],
        Append[GetConfiguration[], "RealCoefficients" -> "True"]
      }
    ],
    {
      {Times, True},
      {ComputeRHSValue, False},
      {Generato`Program`Private`RealCoefficients, False},
      {Generato`Program`Private`RealCoefficients, False}
    },
    TestID -> "StoreStatement-ConfigurationWithoutAKey-NoRightHandSide"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what the key reads and what it leaves, as CText writes it without and with it: a coefficient of any sign *)
    (* and place is a factor, and each real reads back to the rational it came from. An integer, a negative *)
    (* power, a rational power and a rational alone are not read; a product in an exponent is a product. A *)
    (* real takes the exact numbers of its product with it, Pi and Sqrt[2], and not a declared constant: the *)
    (* same number in a product without a rational is written as before. The key is True or False *)
    With[{real = Generato`Program`Private`RealCoefficients},
      {
        {CText[#], CText[real[True, #]]}& /@ {
          progTestX1/3, 2 progTestX1/3, progTestX1/6, progTestX2 - (progTestX1 progTestX3)/3, progTestX1/2,
          -progTestX1/2 + progTestX2, progTestX2 - progTestX3/2, 2 progTestX1 + 3 progTestX2,
          progTestX1/progTestX2, progTestX1/progTestX2 ^ 2, progTestX1/(3 progTestX2),
          progTestX1 ^ (1/3), Sqrt[progTestX1], 1/3, progTestX1 ^ (progTestX2/2),
          16 Pi progTestX1/3, 16 Pi progTestX1, Sqrt[2] progTestX1/3, progTestX1/Sqrt[2], progTestConst progTestX1/3
        },
        ToExpression[StringDrop[CText[real[True, # progTestX1]], -StringLength["*progTestX1"]]] === N[#]& /@ {1/3, 2/3, 1/6, 5/6, 4/3, 1/12},
        real[False, progTestX1/3],
        {real[True, progTestX1/3, progTestX2/3]},
        real[True, Missing["NoRule"]],
        Head /@ {real[Missing["KeyAbsent", "RealCoefficients"], progTestX1/3], real["True", progTestX1/3]} === {real, real}
      }
    ],
    {
      {
        {"progTestX1/3.", "0.3333333333333333*progTestX1"},
        {"(2*progTestX1)/3.", "0.6666666666666666*progTestX1"},
        {"progTestX1/6.", "0.16666666666666666*progTestX1"},
        {"progTestX2 - (progTestX1*progTestX3)/3.", "progTestX2 - 0.3333333333333333*progTestX1*progTestX3"},
        {"progTestX1/2.", "0.5*progTestX1"},
        {"-0.5*progTestX1 + progTestX2", "-0.5*progTestX1 + progTestX2"},
        {"progTestX2 - progTestX3/2.", "progTestX2 - 0.5*progTestX3"},
        {"2*progTestX1 + 3*progTestX2", "2*progTestX1 + 3*progTestX2"},
        {"progTestX1/progTestX2", "progTestX1/progTestX2"},
        {"progTestX1/Power(progTestX2,2)", "progTestX1/Power(progTestX2,2)"},
        {"progTestX1/(3.*progTestX2)", "(0.3333333333333333*progTestX1)/progTestX2"},
        {"Power(progTestX1,0.3333333333333333)", "Power(progTestX1,0.3333333333333333)"},
        {"Sqrt(progTestX1)", "Sqrt(progTestX1)"},
        {"0.3333333333333333", "0.3333333333333333"},
        {"Power(progTestX1,progTestX2/2.)", "Power(progTestX1,0.5*progTestX2)"},
        {"(16*Pi*progTestX1)/3.", "16.755160819145562*progTestX1"},
        {"16*Pi*progTestX1", "16*Pi*progTestX1"},
        {"(Sqrt(2)*progTestX1)/3.", "0.4714045207910317*progTestX1"},
        {"progTestX1/Sqrt(2)", "progTestX1/Sqrt(2)"},
        {"(progTestConst*progTestX1)/3.", "0.3333333333333333*progTestConst*progTestX1"}
      },
      {True, True, True, True, True, True},
      progTestX1/3,
      {progTestX1/3, progTestX2/3},
      Missing["NoRule"],
      True
    },
    TestID -> "RealCoefficients-WhatIsReadAndWhatIsLeft"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the chart is stated once, where a variable is bound: its record has it, and a right-hand side is *)
    (* evaluated in it, so no component in the notation of the chart is left in one *)
    ResetContext[];
    progTestGenerate["progTestKeep", {Store[progTestTempVarlist, "Temp"]}];
    {DeclaredVariable[#]["Chart"]& /@ {progTestS, progTestU, progTestV}, FreeQ[#["RHS"]& /@ progTestStatements, testCart]},
    {{testCart, testCart, testCart}, True},
    TestID -> "Generate-ChartOfTheBinding"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* no node names a chart: one that does is not a part of a program, whichever chart it names and *)
    (* whether its variable is a scalar or not, and it is found before anything is computed *)
    ResetContext[];
    progTestCount = 0;
    {
      progTestProblems["progTestKeep",
        {
          Store[progTestCountedVarlist, "Temp"],
          Load[progTestGridVarlist, "In", ChartName -> testCart],
          Store[progTestCountedVarlist, "Temp", ChartName -> progTestOtherChart]
        }
      ][[All, 1 ;; 2]],
      progTestGenerate["progTestKeep", {Store[progTestCountedVarlist, "Temp"], Load[progTestGridVarlist, "In", ChartName -> testCart]}],
      progTestCount,
      FileExistsQ[progTestFile]
    },
    {{{"ENode", 2}, {"ENode", 3}}, $Failed, 0, False},
    {Generate::ENode, Generate::EProblems},
    TestID -> "Generate-NodeThatNamesAChart-Stops"
  ]
];

(* ========================================= *)
(* Test: a node about one component *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a node about one component is lowered to the one statement of that component, the same statement *)
    (* the node about its varlist gives it; a scalar has the one component *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep",
        {Load[progTestM[{2, -testCart}, {3, -testCart}], "In"], Load[progTestS[], "In"], Load[progTestT[{3, testCart}], "In"]}
      ],
      progTestStatements === (KeyDrop[#, "Base"]& /@ {
        LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestM], DeclaredVariable[progTestM]["Components"][[5]]],
        LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestS], First[DeclaredVariable[progTestS]["Components"]]],
        LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestT], Last[DeclaredVariable[progTestT]["Components"]]]
      })
    },
    {{"grid In progTestM23", "grid In progTestS", "tile In progTestT3"}, True},
    TestID -> "Generate-OneComponent-OneStatement"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the components of a variable are written in the order the script gives them, which a Table may build, *)
    (* and a node about one component takes the options of its kind *)
    ResetContext[];
    progTestGenerate["progTestKeep",
      {
        Table[Store[progTestV[{k, testCart}], "Temp"], {k, 3, 1, -1}],
        "// alt",
        Store[progTestR[{2, testCart}], "Out", SuffixName -> "alt"]
      }
    ];
    {#["Component", "Name"], ToString[#["RHS"], InputForm]}& /@ progTestStatements,
    {
      {"progTestV3", "progTestS[[ijk]]*progTestU3[[ijk]]"},
      {"progTestV2", "progTestS[[ijk]]*progTestU2[[ijk]]"},
      {"progTestV1", "progTestS[[ijk]]*progTestU1[[ijk]]"},
      {"progTestR2", "2*progTestV2"}
    },
    TestID -> "Generate-OneComponent-InTheOrderOfTheScript"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the mirror of a symmetric pair is an error of the program: it is reported with its node, *)
    (* and nothing is generated *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep",
        {Load[progTestM[{2, -testCart}, {3, -testCart}], "In"], Load[progTestM[{3, -testCart}, {2, -testCart}], "In"]}
      ],
      progTestStatements,
      FileExistsQ[progTestFile]
    },
    {$Failed, {}, False},
    {Generate::EComponent, Generate::EProblems},
    TestID -> "Generate-MirrorOfASymmetricPair-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a component has a record in the chart its variable was bound in: one written in another chart is *)
    (* the "Comp" of no record, so it is no independent component *)
    ResetContext[];
    progTestGenerate["progTestKeep", {Load[progTestU[{1, progTestOtherChart}], "In"]}],
    $Failed,
    {Generate::EComponent, Generate::EProblems},
    TestID -> "Generate-OneComponent-OtherChart-Stops"
  ]
];

(* ========================================= *)
(* Test: a node names a variable by its head *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* given a list of heads in an order that is not the one their variables were bound in, *)
    (* the statements are those of the variables in the order the node names them *)
    ResetContext[];
    Module[{headsVectorBeforeScalar = {progTestU, progTestS}},
      progTestGenerate["progTestKeep", {Load[headsVectorBeforeScalar, "In"]}]
    ],
    {"grid In progTestU1", "grid In progTestU2", "grid In progTestU3", "grid In progTestS"},
    TestID -> "Generate-Head-GivenAListOfHeads-StatementsInTheOrderTheNodeNamesThem"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given the heads of the variables of a varlist, in its order, the statements are the ones *)
    (* the varlist gives: a head and a var spec name the same record *)
    ResetContext[];
    Module[{headsOfTheGridVarlist = {progTestS, progTestU}, statementsOfTheHeads, statementsOfTheVarlist},
      progTestGenerate["progTestKeep", {Load[headsOfTheGridVarlist, "In"]}];
      statementsOfTheHeads = progTestStatements;
      progTestGenerate["progTestKeep", {Load[progTestGridVarlist, "In"]}];
      statementsOfTheVarlist = progTestStatements;
      {Length[statementsOfTheHeads], statementsOfTheHeads === statementsOfTheVarlist}
    ],
    {4, True},
    TestID -> "Generate-Head-GivenTheHeadsOfAVarlist-TheStatementsOfTheVarlist"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given one head that is not in a list, a Load and a Store are each the node of that variable *)
    ResetContext[];
    progTestGenerate["progTestKeep", {Load[progTestU, "In"], Store[progTestV, "Temp"]}],
    {
      "grid In progTestU1", "grid In progTestU2", "grid In progTestU3",
      "store Temp progTestV1", "store Temp progTestV2", "store Temp progTestV3"
    },
    TestID -> "Generate-Head-GivenOneHeadNotInAList-TheStatementsOfThatVariable"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a Store of a head with a suffix name, the right-hand sides are those of the equation set under it: *)
    (* a node by head takes the options of its kind *)
    ResetContext[];
    progTestGenerate["progTestKeep", {Store[progTestR, "Out", SuffixName -> "alt"]}];
    {#["Component", "Name"], ToString[#["RHS"], InputForm]}& /@ progTestStatements,
    {
      {"progTestR1", "2*progTestV1"},
      {"progTestR2", "2*progTestV2"},
      {"progTestR3", "2*progTestV3"}
    },
    TestID -> "Generate-Head-GivenAStoreOfAHeadWithASuffixName-TheEquationSetUnderIt"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a list that mixes heads with a var spec, each element names its variable, *)
    (* and each variable is loaded through the formatter of its own storage *)
    ResetContext[];
    Module[{varSpecOfTheTileVector = {progTestT[i]}},
      progTestGenerate["progTestKeep", {Load[{progTestU, varSpecOfTheTileVector, progTestS}, "In"]}]
    ],
    {
      "grid In progTestU1", "grid In progTestU2", "grid In progTestU3",
      "tile In progTestT1", "tile In progTestT2", "tile In progTestT3",
      "grid In progTestS"
    },
    TestID -> "Generate-Head-GivenHeadsMixedWithAVarSpec-EachElementNamesItsVariable"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a head that is declared and not bound, and a head nothing declared, each is a variable *)
    (* that is not bound, reported with the position of its node; a bound head beside one is no problem *)
    progTestProblems["progTestKeep",
      {
        Load[progTestD, "In"],
        Load[{progTestU, progTestNotDeclared}, "In"],
        Store[progTestNotDeclared, "Temp"]
      }
    ],
    {
      {"EUnbound", 1, progTestD},
      {"EUnbound", 2, progTestNotDeclared},
      {"EUnbound", 3, progTestNotDeclared}
    },
    TestID -> "Check-Head-GivenAHeadThatIsNotBound-EUnboundWithThePositionOfItsNode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a program with a head that is not bound, the run stops at the check and nothing is written *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep", {Load[progTestU, "In"], Load[{progTestS, progTestNotDeclared}, "In"]}],
      progTestStatements,
      FileExistsQ[progTestFile]
    },
    {$Failed, {}, False},
    {Generate::EUnbound, Generate::EProblems},
    TestID -> "Generate-Head-GivenAHeadThatIsNotBound-StopsAndWritesNothing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a head, its variable is checked like a variable of a varlist: the storage the mode is for, *)
    (* the relation a formatter reads and the equation of a Store *)
    progTestProblems["progTestKeep",
      {
        Load[progTestV, "In"],
        Load[{progTestDS, progTestP}, "Derivs"],
        Store[progTestS, "Out"]
      }
    ],
    {
      {"EStorage", 1, "progTestKeep", "Load", "In", progTestV, "Temp", "The mode is for \"Grid\", \"Tile\" storage."},
      {"ERelation", 2, progTestP, "DerivativeOf", "Load", "Derivs", "progTestKeep"},
      {"EEquation", 3, progTestS, ""}
    },
    TestID -> "Check-Head-GivenAHead-ItsVariableIsCheckedLikeOneOfAVarlist"
  ]
];

(* ========================================= *)
(* Test: the variables a module declared *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a module declares and names no storage, so its variables are not bound: a node about them, *)
    (* or about one of their components, is an error of the program, one problem per variable *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep", {Load[progTestModuleVars, "In"], Load[progTestMB[{1, testCart}], "In"]}],
      FileExistsQ[progTestFile]
    },
    {$Failed, False},
    {Generate::EUnbound, Generate::EUnbound, Generate::EUnbound, Generate::EProblems},
    TestID -> "Generate-ModuleVariableNotBound-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the script binds the list the module's declaration returned, and the same nodes are in order *)
    ResetContext[];
    SetGridPointIndex["[[ijk]]"];
    progTestModuleVarlist = GridTensors[progTestModuleVars];
    {
      progTestModuleVarlist === progTestModuleVars,
      progTestGenerate["progTestKeep", {Load[progTestModuleVarlist, "In"], Load[progTestMB[{1, testCart}], "In"]}],
      Union[#["Variable", "Storage"]& /@ progTestStatements]
    },
    {True, {"grid In progTestMA", "grid In progTestMB1", "grid In progTestMB2", "grid In progTestMB3", "grid In progTestMB1"}, {"Grid"}},
    TestID -> "Generate-ModuleVariableBoundByTheScript"
  ]
];

(* ========================================= *)
(* Test: the loads of the value storages are placed *)
(* ========================================= *)

(* The component records of the value components a varlist names, in its order *)
progTestValueRecords[varlist_List] :=
  Catenate[DeclaredVariable[VarHead[#]]["Components"]& /@ varlist];

AppendTo[$AllTests,
  VerificationTest[
    (* the value of a component of a value storage is loaded, with the mode "In", before the first Store whose *)
    (* right-hand side reads it, and once: a load of another mode brings no value into scope, a line passes, *)
    (* and a Store that reads what is in scope gets no load. The loads before one statement are in the order *)
    (* the variables were bound in, which is not the order the right-hand side has them in *)
    ResetContext[];
    progTestGenerate["progTestValue",
      {
        Load[progTestValueVarlist, "Pointer"],
        Store[progTestValueTempVarlist, "Temp"],
        "// line",
        Store[progTestValueOutVarlist, "Out"]
      }
    ],
    {
      "pointer Pointer progTestGB1", "pointer Pointer progTestGB2", "pointer Pointer progTestGB3",
      "pointer Pointer progTestGT1", "pointer Pointer progTestGT2", "pointer Pointer progTestGT3",
      "pointer Pointer progTestGA",
      "value In progTestGB1", "value In progTestGT1", "value In progTestGA", "store Temp progTestGW1",
      "value In progTestGB2", "value In progTestGT2", "store Temp progTestGW2",
      "value In progTestGB3", "value In progTestGT3", "store Temp progTestGW3",
      "// line",
      "store Out progTestGR1", "store Out progTestGR2", "store Out progTestGR3"
    },
    TestID -> "Generate-ValueLoad-BeforeTheFirstStoreThatReadsIt"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the statement that is placed is the one a Load node of the component would have made, and a Store keeps *)
    (* the records of the value components its right-hand side reads as "Reads", in the order they were bound: *)
    (* those it was given a load for and those that were in scope. Its right-hand side holds them with their index *)
    ResetContext[];
    progTestGenerate["progTestValue", {Store[progTestValueTempVarlist, "Temp"], Store[progTestValueOutVarlist, "Out"]}];
    With[{loads = Select[progTestStatements, #["Kind"] === "Load"&], stores = Select[progTestStatements, #["Kind"] === "Store"&]},
      {
        loads[[{1, 2, 3}]] === (KeyDrop[#, "Base"]& /@ {
          LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestGB], First[DeclaredVariable[progTestGB]["Components"]]],
          LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestGT], First[DeclaredVariable[progTestGT]["Components"]]],
          LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestGA], First[DeclaredVariable[progTestGA]["Components"]]]
        }),
        Keys /@ stores[[{1, 4}]],
        (#["Name"]& /@ #["Reads"])& /@ stores,
        stores[[2]]["Reads"] === progTestValueRecords[progTestValueVarlist][[{2, 5, 7}]],
        ToString[#["RHS"], InputForm]& /@ stores[[{1, 4}]]
      }
    ],
    {
      True,
      {
        {"Kind", "Mode", "Variable", "Component", "RHS", "Config", "Reads"},
        {"Kind", "Mode", "Variable", "Component", "RHS", "Config", "Reads"}
      },
      {
        {"progTestGB1", "progTestGT1", "progTestGA"}, {"progTestGB2", "progTestGT2", "progTestGA"}, {"progTestGB3", "progTestGT3", "progTestGA"},
        {"progTestGB1", "progTestGA"}, {"progTestGB2", "progTestGA"}, {"progTestGB3", "progTestGA"}
      },
      True,
      {
        "progTestGB1[[ijk]] + progTestGA[[ijk]]*progTestGT1[[tI]]",
        "progTestGW1 + progTestGA[[ijk]]*progTestGB1[[ijk]] + progTestU1[[ijk]]"
      }
    },
    TestID -> "Generate-ValueLoad-IsTheStatementOfALoadNodeAndTheStoreKeepsItsReads"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Load node of the script with the mode "In", which the table marks with LoadsValue, loads where it *)
    (* stands: the component is in scope after it, and no second load is placed. One component given alone *)
    (* is loaded alone *)
    ResetContext[];
    progTestGenerate["progTestValue",
      {
        Load[progTestValueScalarVarlist, "In"],
        Load[progTestGT[{2, testCart}], "In"],
        Store[progTestValueTempVarlist, "Temp"]
      }
    ],
    {
      "value In progTestGA", "value In progTestGT2",
      "value In progTestGB1", "value In progTestGT1", "store Temp progTestGW1",
      "value In progTestGB2", "store Temp progTestGW2",
      "value In progTestGB3", "value In progTestGT3", "store Temp progTestGW3"
    },
    TestID -> "Generate-ValueLoad-ALoadOfTheScriptStandsWhereItIs"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a load the table marks with LoadsValue under a mode other than "In", the component is in scope *)
    (* after it like after an "In": the scalar progTestGA, loaded with "ValueAgain", gets no load placed before *)
    (* the store that reads it, and the vector progTestGB, which no node loads, gets its own *)
    ResetContext[];
    progTestGenerate["progTestValueAgain",
      {
        Load[progTestValueScalarVarlist, "ValueAgain"],
        Store[progTestGR[{1, testCart}], "Out"]
      }
    ],
    {
      "again ValueAgain progTestGA",
      "value In progTestGB1", "store Out progTestGR1"
    },
    TestID -> "Generate-ValueLoad-GivenAMarkedLoadOfAnotherMode-NoLoadIsPlacedAfterIt"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a table whose "In" for a grid value is a formatter without the mark, the load of the script brings *)
    (* nothing into scope: the load of progTestGA is placed a second time, before the store that reads it. The *)
    (* tile value progTestGT, whose row keeps the mark, is loaded once *)
    ResetContext[];
    progTestGenerate["progTestValueNoMark",
      {
        Load[progTestValueScalarVarlist, "In"],
        Load[progTestGT[{1, testCart}], "In"],
        Store[progTestGW[{1, testCart}], "Temp"]
      }
    ],
    {
      "unmarked In progTestGA", "value In progTestGT1",
      "unmarked In progTestGB1", "unmarked In progTestGA", "store Temp progTestGW1"
    },
    TestID -> "Generate-ValueLoad-GivenALoadWithoutTheMark-TheLoadIsPlacedAgain"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* statements that read no component of a value storage pass as they are: a Store gets no "Reads", and *)
    (* nothing is placed. With no value component bound, nothing is looked for *)
    ResetContext[];
    With[
      {
        statements = {
          "// line",
          LoadStatement[GetConfiguration[], "In", DeclaredVariable[progTestS], First[DeclaredVariable[progTestS]["Components"]]],
          StoreStatement[GetConfiguration[], <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {}|>, DeclaredVariable[progTestV], First[DeclaredVariable[progTestV]["Components"]]]
        },
        values = {#, First[#["Components"]]}& /@ {DeclaredVariable[progTestGB], DeclaredVariable[progTestGA]}
      },
      {
        PlaceValueLoads[GetConfiguration[], ResolveBackend["progTestValue"], values, statements] === statements,
        PlaceValueLoads[GetConfiguration[], ResolveBackend["progTestValue"], {}, statements] === statements
      }
    ],
    {True, True},
    TestID -> "PlaceValueLoads-NoValueRead-StatementsAsTheyAre"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* PlaceValueLoads on statements written by hand: values says which components are looked for and in which *)
    (* order, and a component that is read and not among them is left as it is *)
    ResetContext[];
    With[
      {
        store = StoreStatement[GetConfiguration[], <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {}|>, DeclaredVariable[progTestGW], First[DeclaredVariable[progTestGW]["Components"]]],
        values = {#, First[#["Components"]]}& /@ {DeclaredVariable[progTestGA], DeclaredVariable[progTestGB]}
      },
      With[{placed = PlaceValueLoads[GetConfiguration[], ResolveBackend["progTestValue"], values, {store, store}]},
        {
          {#["Kind"], #["Mode"], #["Component", "Name"]}& /@ placed,
          #["Name"]& /@ placed[[3]]["Reads"],
          KeyDrop[placed[[3]], "Reads"] === store,
          placed[[4]] === placed[[3]]
        }
      ]
    ],
    {
      {{"Load", "In", "progTestGA"}, {"Load", "In", "progTestGB1"}, {"Store", "Temp", "progTestGW1"}, {"Store", "Temp", "progTestGW1"}},
      {"progTestGA", "progTestGB1"},
      True,
      True
    },
    TestID -> "PlaceValueLoads-LoadsInTheOrderOfValuesAndOnce"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* PlaceValueLoads asks the table it is handed what a Load statement does, and reads no mode by its name: *)
    (* given the same statements, the load of progTestGA written by hand with the mode "ValueAgain" brings it *)
    (* into scope under the table that marks that mode, and under the table without the mode it does not *)
    ResetContext[];
    With[
      {
        loadOfTheScalarWithAModeOfItsOwn = LoadStatement[GetConfiguration[], "ValueAgain", DeclaredVariable[progTestGA], First[DeclaredVariable[progTestGA]["Components"]]],
        storeThatReadsTheScalar = StoreStatement[GetConfiguration[], <|"Mode" -> "Temp", "Suffix" -> "", "Rules" -> {}|>, DeclaredVariable[progTestGW], First[DeclaredVariable[progTestGW]["Components"]]],
        values = {{DeclaredVariable[progTestGA], First[DeclaredVariable[progTestGA]["Components"]]}}
      },
      <|
        "the table marks the mode" ->
          ({#["Kind"], #["Mode"], #["Component", "Name"]}& /@
            PlaceValueLoads[GetConfiguration[], ResolveBackend["progTestValueAgain"], values, {loadOfTheScalarWithAModeOfItsOwn, storeThatReadsTheScalar}]),
        "the table has no such mode" ->
          ({#["Kind"], #["Mode"], #["Component", "Name"]}& /@
            PlaceValueLoads[GetConfiguration[], ResolveBackend["progTestValue"], values, {loadOfTheScalarWithAModeOfItsOwn, storeThatReadsTheScalar}])
      |>
    ],
    <|
      "the table marks the mode" -> {{"Load", "ValueAgain", "progTestGA"}, {"Store", "Temp", "progTestGW1"}},
      "the table has no such mode" -> {{"Load", "ValueAgain", "progTestGA"}, {"Load", "In", "progTestGA"}, {"Store", "Temp", "progTestGW1"}}
    |>,
    TestID -> "PlaceValueLoads-GivenTheTable-AsksItWhatALoadDoes"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a backend without the load of a value storage cannot bring a component into scope: the run stops when *)
    (* the placed statement is rendered, and nothing is written *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep", {Store[progTestValueTempVarlist, "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {$Failed, False},
    {Render::EStorage},
    TestID -> "Generate-ValueLoad-BackendWithoutTheLoad-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* written through CarpetXGPU: the pointer copies stand where the script loads them, each value is read *)
    (* through its pointer before the first statement that reads it, and a right-hand side has the bare names *)
    ResetContext[];
    SetTempVariableType["auto"];
    progTestGenerate["CarpetXGPU",
      {
        Load[progTestValueVarlist, "Pointer"],
        Store[progTestGW[{1, testCart}], "Temp"],
        Store[progTestGR[{1, testCart}], "Out"]
      }
    ],
    {
      "const auto p_progTestGB1 = gf_progTestGB[0];", "const auto p_progTestGB2 = gf_progTestGB[1];", "const auto p_progTestGB3 = gf_progTestGB[2];",
      "const auto p_progTestGT1 = tl_progTestGT[0].ptr;", "const auto p_progTestGT2 = tl_progTestGT[1].ptr;", "const auto p_progTestGT3 = tl_progTestGT[2].ptr;",
      "const auto p_progTestGA = gf_progTestGA;",
      "const auto progTestGB1 = p_progTestGB1[ijk];",
      "const auto progTestGT1 = p_progTestGT1[tI];",
      "const auto progTestGA = p_progTestGA[ijk];",
      "const auto", "progTestGW1", "=", "progTestGB1 + progTestGA*progTestGT1", ";", "",
      "progTestGR1[ijk]", "=", "progTestGW1 + progTestGA*progTestGB1 + progTestU1[ijk]", ";", ""
    },
    TestID -> "Generate-ValueLoad-ThroughCarpetXGPU"
  ]
];

(* ========================================= *)
(* Test: what the statements keep across their barriers *)
(* ========================================= *)

(*
  The statements the walk reads, written by hand. A Load statement is the one a node of a field lowers to: of its
  first component, or of the one "Component" numbers. A Store statement has what the walk reads of one, "Reads":
  the records of every component of the fields it reads
*)
progTestLoadStatement[fields_Association] :=
  With[{variable = DeclaredVariable[fields["Of"]]},
    LoadStatement[GetConfiguration[], fields["Mode"], variable, variable["Components"][[Lookup[fields, "Component", 1]]]]
  ];

progTestStoreStatement[fields_Association] :=
  <|"Kind" -> "Store", "Mode" -> "Temp", "Reads" -> Catenate[DeclaredVariable[#]["Components"]& /@ fields["Reads"]]|>;

(* Under progTestBarrier, "In" and "ValueAgain" load a value and "Stencils" ends with a barrier *)
progTestLoadOfF = progTestLoadStatement[<|"Of" -> progTestFieldF, "Mode" -> "In"|>];

progTestLoadOfG = progTestLoadStatement[<|"Of" -> progTestFieldG, "Mode" -> "In"|>];

progTestLoadOfFAgain = progTestLoadStatement[<|"Of" -> progTestFieldF, "Mode" -> "ValueAgain"|>];

progTestLoadOfGAgain = progTestLoadStatement[<|"Of" -> progTestFieldG, "Mode" -> "ValueAgain"|>];

progTestLoadOfV1 = progTestLoadStatement[<|"Of" -> progTestFieldV, "Component" -> 1, "Mode" -> "In"|>];

progTestLoadOfV2 = progTestLoadStatement[<|"Of" -> progTestFieldV, "Component" -> 2, "Mode" -> "In"|>];

progTestBarrierOfV1 = progTestLoadStatement[<|"Of" -> progTestFieldV, "Component" -> 1, "Mode" -> "Stencils"|>];

progTestBarrierOfV2 = progTestLoadStatement[<|"Of" -> progTestFieldV, "Component" -> 2, "Mode" -> "Stencils"|>];

progTestBarrierOfG = progTestLoadStatement[<|"Of" -> progTestFieldG, "Mode" -> "Stencils"|>];

progTestStoreThatReadsF = progTestStoreStatement[<|"Reads" -> {progTestFieldF}|>];

progTestStoreThatReadsG = progTestStoreStatement[<|"Reads" -> {progTestFieldG}|>];

progTestStoreThatReadsV = progTestStoreStatement[<|"Reads" -> {progTestFieldV}|>];

AppendTo[$AllTests,
  VerificationTest[
    (* given F and G loaded before a barrier of V and only F read after it, F is kept across the barriers of V *)
    (* and G is not: a value is kept when it is loaded before a barrier and read after it. A line of text is *)
    (* no event *)
    KeptAcrossBarriers[ResolveBackend["progTestBarrier"],
      {progTestLoadOfF, progTestLoadOfG, "// a line", progTestBarrierOfV1, progTestStoreThatReadsF}
    ],
    <|progTestFieldV -> {progTestFieldF}|>,
    TestID -> "Kept-GivenAValueLoadedBeforeABarrierAndReadAfterIt-ItIsKept"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given F loaded again after the barrier, the value loaded before the barrier is kept only if a statement *)
    (* reads F between the barrier and the second load *)
    <|
      "F is loaded again, then read" ->
        KeptAcrossBarriers[ResolveBackend["progTestBarrier"],
          {progTestLoadOfF, progTestBarrierOfV1, progTestLoadOfFAgain, progTestStoreThatReadsF}
        ],
      "F is read, then loaded again" ->
        KeptAcrossBarriers[ResolveBackend["progTestBarrier"],
          {progTestLoadOfF, progTestBarrierOfV1, progTestStoreThatReadsF, progTestLoadOfFAgain, progTestStoreThatReadsF}
        ]
    |>,
    <|
      "F is loaded again, then read" -> <|progTestFieldV -> {}|>,
      "F is read, then loaded again" -> <|progTestFieldV -> {progTestFieldF}|>
    |>,
    TestID -> "Kept-GivenTheValueLoadedAgainAfterTheBarrier-ItIsKeptOnlyIfReadBeforeThat"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given F loaded and read on one side of the barrier only, the barrier keeps nothing, and it is still in *)
    (* the answer: the script states what each barrier of the program keeps *)
    <|
      "F is first loaded after the barrier" ->
        KeptAcrossBarriers[ResolveBackend["progTestBarrier"],
          {progTestBarrierOfV1, progTestLoadOfF, progTestStoreThatReadsF}
        ],
      "F is last read before the barrier" ->
        KeptAcrossBarriers[ResolveBackend["progTestBarrier"],
          {progTestLoadOfF, progTestStoreThatReadsF, progTestBarrierOfV1}
        ]
    |>,
    <|
      "F is first loaded after the barrier" -> <|progTestFieldV -> {}|>,
      "F is last read before the barrier" -> <|progTestFieldV -> {}|>
    |>,
    TestID -> "Kept-GivenAValueOnOneSideOfTheBarrierOnly-TheBarrierKeepsNothing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given two barriers of V, of which the first keeps F and the second G, the answer has one list for V, in *)
    (* the order the values are first loaded, G then F, and not in the order of the barriers that keep them *)
    KeptAcrossBarriers[ResolveBackend["progTestBarrier"],
      {
        progTestLoadOfG, progTestLoadOfF,
        progTestBarrierOfV1, progTestStoreThatReadsF,
        progTestLoadOfGAgain,
        progTestBarrierOfV2, progTestStoreThatReadsG
      }
    ],
    <|progTestFieldV -> {progTestFieldG, progTestFieldF}|>,
    TestID -> "Kept-GivenTwoBarriersOfOneVariable-OneListInTheOrderTheValuesAreFirstLoaded"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a barrier of V and then one of G, each variable has its list, in the order of the barriers. Two *)
    (* components of V are kept across the first and V is named once, and G is kept across its own barrier *)
    KeptAcrossBarriers[ResolveBackend["progTestBarrier"],
      {
        progTestLoadOfV1, progTestLoadOfV2, progTestLoadOfG,
        progTestBarrierOfV1, progTestStoreThatReadsV,
        progTestBarrierOfG, progTestStoreThatReadsG
      }
    ],
    <|progTestFieldV -> {progTestFieldV, progTestFieldG}, progTestFieldG -> {progTestFieldG}|>,
    TestID -> "Kept-GivenBarriersOfTwoVariables-EachHasItsListAndAVectorIsNamedOnce"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the walk asks the table it is handed what a Load statement does and names no mode: given the statements *)
    (* that keep F under progTestBarrier, nothing ends with a barrier under progTestValueAgain, which has no *)
    (* "Stencils", and under progTestBarrierWithoutAValueLoad the "In" of a grid value loads nothing, so the *)
    (* barrier is there and keeps nothing. Statements without a barrier have none in the answer *)
    <|
      "the table marks \"Stencils\" with Barrier" ->
        KeptAcrossBarriers[ResolveBackend["progTestBarrier"], {progTestLoadOfF, progTestBarrierOfV1, progTestStoreThatReadsF}],
      "the table has no \"Stencils\"" ->
        KeptAcrossBarriers[ResolveBackend["progTestValueAgain"], {progTestLoadOfF, progTestBarrierOfV1, progTestStoreThatReadsF}],
      "the table marks \"Stencils\" and not \"In\"" ->
        KeptAcrossBarriers[ResolveBackend["progTestBarrierWithoutAValueLoad"], {progTestLoadOfF, progTestBarrierOfV1, progTestStoreThatReadsF}],
      "no statement is a barrier" ->
        KeptAcrossBarriers[ResolveBackend["progTestBarrier"], {progTestLoadOfF, progTestStoreThatReadsF}]
    |>,
    <|
      "the table marks \"Stencils\" with Barrier" -> <|progTestFieldV -> {progTestFieldF}|>,
      "the table has no \"Stencils\"" -> <||>,
      "the table marks \"Stencils\" and not \"In\"" -> <|progTestFieldV -> {}|>,
      "no statement is a barrier" -> <||>
    |>,
    TestID -> "Kept-GivenTheTable-AsksItWhatALoadDoes"
  ]
];

(*
  Programs for Generate under progTestBarrier. No node of them loads a value: Generate places the load of a field
  before the first Store that reads it, in the order the fields were bound, F before G
*)
progTestProgramThatKeepsF = {
  Store[progTestReadsF[], "Temp"],
  Load[progTestFieldV[{1, testCart}], "Stencils"],
  Store[progTestReadsFAndG[], "Temp"]
};

progTestLinesOfTheProgramThatKeepsF = {
  "value In progTestFieldF", "store Temp progTestReadsF",
  "stencils Stencils progTestFieldV1",
  "value In progTestFieldG", "store Temp progTestReadsFAndG"
};

progTestProgramThatKeepsNothing = {
  Store[progTestReadsF[], "Temp"],
  Load[progTestFieldV[{1, testCart}], "Stencils"],
  Store[progTestReadsG[], "Temp"]
};

progTestProgramWithBarriersOfVAndG = {
  Store[progTestReadsFAndG[], "Temp"],
  Load[progTestFieldV[{1, testCart}], "Stencils"],
  Store[progTestReadsF[], "Temp"],
  Load[progTestFieldG[], "Stencils"],
  Store[progTestReadsG[], "Temp"]
};

progTestProgramWithoutABarrier = {Store[progTestReadsF[], "Temp"]};

(* The text of each message a Generate call issues before it stops, as the kernel fills the template of the message *)
progTestMessageTexts[backend_String, program_, options___] :=
  Cases[
    EvaluationData[Catch[Generate[backend, progTestFile, program, options], GeneratoFailure]]["MessagesExpressions"],
    Hold[Message[name_, arguments___]] :> ToString[StringForm[name, arguments]]
  ];

AppendTo[$AllTests,
  VerificationTest[
    (* the option is named once, with what a call without it states: nothing *)
    Options[Generate],
    {KeptAcrossBarriers -> <||>},
    TestID -> "Generate-Kept-TheDefaultStatesNothing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a program that keeps F across the barrier of V and a call that states it, the file is written. *)
    (* The load of F is one Generate placed, and it counts like a load of the script: the walk reads the *)
    (* statements after the value loads are placed. The option may be named by a string *)
    ResetContext[];
    <|
      "the option by its symbol" ->
        progTestGenerate["progTestBarrier", progTestProgramThatKeepsF, KeptAcrossBarriers -> <|progTestFieldV -> {progTestFieldF}|>],
      "the option by a string" ->
        progTestGenerate["progTestBarrier", progTestProgramThatKeepsF, "KeptAcrossBarriers" -> <|progTestFieldV -> {progTestFieldF}|>]
    |>,
    <|
      "the option by its symbol" -> progTestLinesOfTheProgramThatKeepsF,
      "the option by a string" -> progTestLinesOfTheProgramThatKeepsF
    |>,
    TestID -> "Generate-Kept-GivenTheTableOfWhatTheProgramKeeps-TheFileIsWritten"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given the same program and a call without the option, the run stops: a script that loses its table does *)
    (* not generate as before. It stops before anything is rendered, so no formatter is handed a statement, *)
    (* and nothing is written *)
    ResetContext[];
    {
      progTestGenerate["progTestBarrier", progTestProgramThatKeepsF],
      progTestStatements,
      FileExistsQ[progTestFile]
    },
    {$Failed, {}, False},
    {Generate::EKept},
    TestID -> "Generate-Kept-GivenNoTable-AProgramThatKeepsAValueStopsBeforeItIsRendered"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the message names the variable of the barrier, what the program keeps and what the script states, each *)
    (* as it would be written in the table, and "nothing" for none *)
    ResetContext[];
    <|
      "no table is stated" ->
        progTestMessageTexts["progTestBarrier", progTestProgramThatKeepsF],
      "the table states G too" ->
        progTestMessageTexts["progTestBarrier", progTestProgramThatKeepsF, KeptAcrossBarriers -> <|progTestFieldV -> {progTestFieldF, progTestFieldG}|>]
    |>,
    <|
      "no table is stated" ->
        {"Across the barriers of progTestFieldV the program keeps progTestFieldF, and the script states nothing."},
      "the table states G too" ->
        {"Across the barriers of progTestFieldV the program keeps progTestFieldF, and the script states progTestFieldF, progTestFieldG."}
    |>,
    {Generate::EKept, Generate::EKept},
    TestID -> "Generate-Kept-TheMessageNamesTheBarrierWhatIsKeptAndWhatIsStated"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a program whose barriers of V and of G both keep what no table states, the one message has both, *)
    (* in the order of the barriers: it is the table to write. What is kept is in the order it was loaded *)
    ResetContext[];
    progTestMessageTexts["progTestBarrier", progTestProgramWithBarriersOfVAndG],
    {
      "Across the barriers of progTestFieldV the program keeps progTestFieldF, progTestFieldG, and the script states nothing"
      <> "; across the barriers of progTestFieldG the program keeps progTestFieldG, and the script states nothing."
    },
    {Generate::EKept},
    TestID -> "Generate-Kept-GivenTwoBarriersThatDiffer-OneMessageHasBoth"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what is kept is compared as a set: given the two variables kept across the barriers of V in the other *)
    (* order, and the table in the other order of its barriers, the file is written *)
    ResetContext[];
    progTestGenerate["progTestBarrier", progTestProgramWithBarriersOfVAndG,
      KeptAcrossBarriers -> <|progTestFieldG -> {progTestFieldG}, progTestFieldV -> {progTestFieldG, progTestFieldF}|>
    ],
    {
      "value In progTestFieldF", "value In progTestFieldG", "store Temp progTestReadsFAndG",
      "stencils Stencils progTestFieldV1",
      "store Temp progTestReadsF",
      "stencils Stencils progTestFieldG",
      "store Temp progTestReadsG"
    },
    TestID -> "Generate-Kept-GivenTheTableInAnotherOrder-TheFileIsWritten"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a barrier the table does not name is stated to keep nothing: given a program whose barrier keeps *)
    (* nothing, the file is written without the option, and with a table that says so *)
    ResetContext[];
    With[
      {
        linesOfTheProgramThatKeepsNothing = {
          "value In progTestFieldF", "store Temp progTestReadsF",
          "stencils Stencils progTestFieldV1",
          "value In progTestFieldG", "store Temp progTestReadsG"
        }
      },
      {
        progTestGenerate["progTestBarrier", progTestProgramThatKeepsNothing] === linesOfTheProgramThatKeepsNothing,
        progTestGenerate["progTestBarrier", progTestProgramThatKeepsNothing, KeptAcrossBarriers -> <|progTestFieldV -> {}|>] === linesOfTheProgramThatKeepsNothing
      }
    ],
    {True, True},
    TestID -> "Generate-Kept-GivenABarrierThatKeepsNothing-NoTableIsNeeded"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a table that names a barrier the program does not have, the run stops if the table states that the *)
    (* barrier keeps a value: the program keeps nothing there. A table that states it keeps nothing is in order *)
    ResetContext[];
    <|
      "the table states that the barriers of V keep F" ->
        progTestMessageTexts["progTestBarrier", progTestProgramWithoutABarrier, KeptAcrossBarriers -> <|progTestFieldV -> {progTestFieldF}|>],
      "the table states that the barriers of V keep nothing" ->
        progTestGenerate["progTestBarrier", progTestProgramWithoutABarrier, KeptAcrossBarriers -> <|progTestFieldV -> {}|>]
    |>,
    <|
      "the table states that the barriers of V keep F" ->
        {"Across the barriers of progTestFieldV the program keeps nothing, and the script states progTestFieldF."},
      "the table states that the barriers of V keep nothing" ->
        {"value In progTestFieldF", "store Temp progTestReadsF"}
    |>,
    {Generate::EKept},
    TestID -> "Generate-Kept-GivenATableThatNamesABarrierTheProgramDoesNotHave-Stops"
  ]
];

(* ========================================= *)
(* Test: a Field node is the loads of one component of a field *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* Field has no definition, like Load and Store: a node evaluates to itself, and a script cannot define it *)
    Module[{field = Field[progTestVectorField[{2, testCart}], {"// at the point"}]},
      {
        Head[field], List @@ field === {progTestVectorField[{2, testCart}], {"// at the point"}},
        DownValues[Field], UpValues[Field], SubValues[Field],
        MemberQ[Attributes[Field], Protected]
      }
    ],
    {Field, True, {}, {}, {}, True},
    TestID -> "Field-IsInertAndProtected"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given component 2 of a vector with a first and a second derivative and a dissipation, the nodes are: the *)
    (* stencils with the second mode, the nodes the Field was handed, the three first derivatives of the component *)
    (* by direction, its six second derivatives by pair of directions, and its dissipation. The first derivatives *)
    (* stand before the second ones and the dissipation last, though they were bound the other way round *)
    ExpandField[
      ResolveBackend["progTestField"],
      Field[progTestVectorField[{2, testCart}], {Load[progTestScalarField[], "In"], "// at the point"}]
    ],
    {
      Load[progTestVectorField[{2, testCart}], "StencilsSecond"],
      Load[progTestScalarField[], "In"],
      "// at the point",
      Load[progTestDVectorField[{1, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDVectorField[{2, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDVectorField[{3, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDDVectorField[{1, -testCart}, {1, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDDVectorField[{1, -testCart}, {2, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDDVectorField[{1, -testCart}, {3, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDDVectorField[{2, -testCart}, {2, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDDVectorField[{2, -testCart}, {3, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDDVectorField[{3, -testCart}, {3, -testCart}, {2, testCart}], "FromStencils"],
      Load[progTestDissVectorField[{2, testCart}], "Dissipation"]
    },
    TestID -> "Field-GivenAComponentWithBothDerivativesAndADissipation-StencilsThenTheNodesItWasHandedThenDerivativesByOrderThenDissipation"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a scalar whose second derivative is not bound, the stencils are taken with the first mode, *)
    (* and a Field of the component alone is handed no node *)
    ExpandField[ResolveBackend["progTestField"], Field[progTestScalarField[]]],
    {
      Load[progTestScalarField[], "StencilsFirst"],
      Load[progTestDScalarField[{1, -testCart}], "FromStencils"],
      Load[progTestDScalarField[{2, -testCart}], "FromStencils"],
      Load[progTestDScalarField[{3, -testCart}], "FromStencils"],
      Load[progTestDissScalarField[], "Dissipation"]
    },
    TestID -> "Field-GivenNoSecondDerivativeBound-StencilsWithTheFirstMode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a field nothing declares a relation to, the node is the load of its stencils and what it was handed *)
    ExpandField[ResolveBackend["progTestField"], Field[progTestBareField[], {"// at the point"}]],
    {Load[progTestBareField[], "StencilsFirst"], "// at the point"},
    TestID -> "Field-GivenAFieldWithNothingRelated-OnlyTheStencils"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given component 23 of a symmetric field, the derivatives are those of that component alone, one per direction *)
    ExpandField[ResolveBackend["progTestField"], Field[progTestSymmetricField[{2, -testCart}, {3, -testCart}]]],
    {
      Load[progTestSymmetricField[{2, -testCart}, {3, -testCart}], "StencilsFirst"],
      Load[progTestDSymmetricField[{1, -testCart}, {2, -testCart}, {3, -testCart}], "FromStencils"],
      Load[progTestDSymmetricField[{2, -testCart}, {2, -testCart}, {3, -testCart}], "FromStencils"],
      Load[progTestDSymmetricField[{3, -testCart}, {2, -testCart}, {3, -testCart}], "FromStencils"]
    },
    TestID -> "Field-GivenOneComponentOfASymmetricField-TheDerivativesOfThatComponent"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a Field among the nodes a Field is handed, its loads stand where it stood *)
    ExpandField[ResolveBackend["progTestField"], Field[progTestBareField[], {Field[progTestScalarField[]]}]],
    {
      Load[progTestBareField[], "StencilsFirst"],
      Load[progTestScalarField[], "StencilsFirst"],
      Load[progTestDScalarField[{1, -testCart}], "FromStencils"],
      Load[progTestDScalarField[{2, -testCart}], "FromStencils"],
      Load[progTestDScalarField[{3, -testCart}], "FromStencils"],
      Load[progTestDissScalarField[], "Dissipation"]
    },
    TestID -> "Field-GivenAFieldAmongTheNodesItIsHanded-ItsLoadsStandThere"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what is no Field node is passed on as it is, each as a list of one: a line, a Load, a Store, and what is no node *)
    ExpandField[ResolveBackend["progTestField"], #]& /@
      {"// a line", Load[progTestScalarField[], "In"], Store[progTestTempVarlist, "Temp"], progTestNotANode},
    {{"// a line"}, {Load[progTestScalarField[], "In"]}, {Store[progTestTempVarlist, "Temp"]}, {progTestNotANode}},
    TestID -> "Field-GivenWhatIsNoFieldNode-PassedOnAsItIs"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a backend that has the four loads and states no "Field", the node stands for nothing: it is passed on *)
    (* and reported, with its position, the backend and the node *)
    {
      ExpandField[ResolveBackend["progTestFieldLoadsWithoutField"], Field[progTestScalarField[]]],
      progTestProblemsWithFieldsExpanded["progTestFieldLoadsWithoutField", {"// 1", Field[progTestScalarField[]]}]
    },
    {
      {Field[progTestScalarField[]]},
      {{"EField", 2, "progTestFieldLoadsWithoutField", "Field[progTestScalarField[]]"}}
    },
    TestID -> "Field-GivenABackendWithoutField-TheNodeIsReported"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the run stops there, and the message says what the backend lacks *)
    ResetContext[];
    progTestMessageTexts["progTestFieldLoadsWithoutField", {Field[progTestScalarField[]]}],
    {
      "Node 1: backend \"progTestFieldLoadsWithoutField\" states no loads for a field, so Field[progTestScalarField[]] stands for no node. A backend that reads what a field has at the point from its stencils states \"Field\" in its table: \"Stencils\", the two Load modes of the stencils of a component, without and with its second derivatives, and \"Derivative\" and \"Dissipation\", the Load modes of what is read from them.",
      "1 problem in the program, nothing was generated."
    },
    {Generate::EField, Generate::EProblems},
    TestID -> "Generate-Field-GivenABackendWithoutField-StopsAndSaysWhatTheBackendLacks"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Field of another shape is no node, where the backend states "Field": of no component, of a head, *)
    (* of a varlist, and of a component with what is no list of nodes *)
    progTestProblemsWithFieldsExpanded["progTestField",
      {
        Field[],
        Field[progTestScalarField],
        Field[progTestFieldNodeVarlist],
        Field[progTestScalarField[], "In"]
      }
    ][[All, 1 ;; 2]],
    {{"ENode", 1}, {"ENode", 2}, {"ENode", 3}, {"ENode", 4}},
    TestID -> "Field-GivenAFieldOfAnotherShape-IsNoNode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a component that is none of a bound variable has its stencils load alone, and the check reports that load: *)
    (* the variable is declared and not bound, or the component is the mirror of an independent one *)
    {
      ExpandField[ResolveBackend["progTestField"], Field[progTestD[{1, testCart}]]],
      progTestProblemsWithFieldsExpanded["progTestField",
        {
          Field[progTestD[{1, testCart}]],
          Field[progTestSymmetricField[{2, -testCart}, {1, -testCart}]]
        }
      ][[All, 1 ;; 2]]
    },
    {
      {Load[progTestD[{1, testCart}], "StencilsFirst"]},
      {{"EUnbound", 1}, {"EComponent", 2}}
    },
    TestID -> "Field-GivenAComponentOfNoBoundVariable-TheStencilsLoadIsReported"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the position of a problem counts the loads a Field node stands for and not the Field node: the scalar *)
    (* field is five loads, so the node after it is the sixth *)
    progTestProblemsWithFieldsExpanded["progTestField", {Field[progTestScalarField[]], progTestNotANode}],
    {{"ENode", 6, "progTestNotANode"}},
    TestID -> "Field-GivenANodeAfterAField-ItsPositionCountsTheLoadsOfTheField"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a load of a Field node is checked like one a script writes: with a backend whose "Dissipation" is a mode *)
    (* that has no formatter for a temporary, the dissipation is a problem of its load, the fifth *)
    DefineBackend["progTestFieldDissipationForGridOnly", <|
      "Extends" -> "progTestField",
      "Field" -> <|"Dissipation" -> "In"|>
    |>];
    progTestProblemsWithFieldsExpanded["progTestFieldDissipationForGridOnly", {Field[progTestScalarField[]]}][[All, 1 ;; 2]],
    {{"EStorage", 5}},
    TestID -> "Field-GivenAModeWithoutAFormatterForTheVariable-ItsLoadIsReported"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Generate writes the lines of the loads, where the Field node stands in the program *)
    ResetContext[];
    progTestGenerate["progTestField", {"// before", Field[progTestScalarField[], {"// at the point"}], "// after"}],
    {
      "// before",
      "stencils StencilsFirst progTestScalarField",
      "// at the point",
      "derivative FromStencils progTestDScalarField1",
      "derivative FromStencils progTestDScalarField2",
      "derivative FromStencils progTestDScalarField3",
      "dissipation Dissipation progTestDissScalarField",
      "// after"
    },
    TestID -> "Generate-Field-GivenAFieldNode-TheLinesOfItsLoadsWhereItStands"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the formatter of the dissipation is handed the record of the field, as a formatter that reads a relation is *)
    ResetContext[];
    progTestGenerate["progTestField", {Field[progTestVectorField[{3, testCart}]]}];
    With[{dissipation = Last[progTestStatements]},
      {dissipation["Mode"], dissipation["Component", "Name"], dissipation["Base"] === DeclaredVariable[progTestVectorField]}
    ],
    {"Dissipation", "progTestDissVectorField3", True},
    TestID -> "Generate-Field-TheDissipationIsHandedTheRecordOfItsField"
  ]
];

(* ========================================= *)
(* Test: the check reports every problem with its position *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a program that is in order has no problem *)
    progTestProblems["progTestKeep",
      {
        "", Load[progTestGridVarlist, "In"], Load[progTestTileVarlist, "In"], Load[progTestDerivVarlist, "Derivs"],
        Store[progTestTempVarlist, "Temp"], Store[progTestOutVarlist, "Out", SuffixName -> "alt"], Store[progTestOutVarlist, "AddTo"]
      }
    ],
    {},
    TestID -> "Check-NoProblem"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what is neither a line of text nor a node, and a node of another shape: the position is the place *)
    (* in the flattened program, counted from 1. The name of a variable as a string is not its head *)
    progTestProblems["progTestKeep",
      {
        "// 1",
        {7, {Load[progTestGridVarlist]}},
        Load["progTestU", "In"],
        Load[progTestGridVarlist, "In", SuffixName -> "alt"],
        Store[progTestOutVarlist, "Out", SuffixName -> 5],
        Store[progTestOutVarlist, "Out", ExtraReplaceRules -> progTestNotAList],
        progTestNotANode[progTestGridVarlist, "In"]
      }
    ][[All, 1 ;; 2]],
    {{"ENode", 2}, {"ENode", 3}, {"ENode", 4}, {"ENode", 5}, {"ENode", 6}, {"ENode", 7}, {"ENode", 8}},
    TestID -> "Check-NotANode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a mode the backend lacks is one problem of the node, which names the backend, the mode and the modes it accepts; *)
    (* a backend with no load says so *)
    progTestProblems[#, {"", Load[progTestGridVarlist, "MoreInOut"], Store[progTestTempVarlist, "NoSuchStore"]}]& /@ {"progTestKeep", "progTestPlain"},
    {
      {
        {"EMode", 2, "progTestKeep", "Load", "MoreInOut", "It accepts \"In\", \"Derivs\"."},
        {"EMode", 3, "progTestKeep", "Store", "NoSuchStore", "It accepts \"Out\", \"AddTo\", \"Begin\", \"Temp\"."}
      },
      {
        {"EMode", 2, "progTestPlain", "Load", "MoreInOut", "It has no Load mode."},
        {"EMode", 3, "progTestPlain", "Store", "NoSuchStore", "It accepts \"Out\", \"AddTo\", \"Begin\", \"Temp\"."}
      }
    },
    TestID -> "Check-UnknownMode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a mode the backend has, and not for the storage the variable is bound with, is a problem of the variable *)
    progTestProblems["progTestKeep", {Load[Join[progTestGridVarlist, progTestTempVarlist], "In"], Load[progTestGridVarlist, "Derivs"]}],
    {
      {"EStorage", 1, "progTestKeep", "Load", "In", progTestV, "Temp", "The mode is for \"Grid\", \"Tile\" storage."},
      {"EStorage", 2, "progTestKeep", "Load", "Derivs", progTestS, "Grid", "The mode is for \"Temp\" storage."},
      {"EStorage", 2, "progTestKeep", "Load", "Derivs", progTestU, "Grid", "The mode is for \"Temp\" storage."}
    },
    TestID -> "Check-StorageTheModeLacks"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a value storage is a storage like any other to the check: a mode that has no key for it is a problem, *)
    (* and so is the load of its pointer asked of a variable that is bound to a grid *)
    progTestProblems["CarpetXGPU", {Load[progTestValueVarlist, "Out"], Load[Take[progTestGridVarlist, 1], "Pointer"], Load[progTestValueVarlist, "Pointer"], Load[progTestValueVarlist, "In"]}],
    {
      {"EStorage", 1, "CarpetXGPU", "Load", "Out", progTestGB, "GridValue", "The mode is for \"Grid\", \"Tile\" storage."},
      {"EStorage", 1, "CarpetXGPU", "Load", "Out", progTestGT, "TileValue", "The mode is for \"Grid\", \"Tile\" storage."},
      {"EStorage", 1, "CarpetXGPU", "Load", "Out", progTestGA, "GridValue", "The mode is for \"Grid\", \"Tile\" storage."},
      {"EStorage", 2, "CarpetXGPU", "Load", "Pointer", progTestS, "Grid", "The mode is for \"GridValue\", \"TileValue\" storage."}
    },
    TestID -> "Check-ValueStorage-ModeWithoutAKeyForIt"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what is neither a var spec nor a head: a tensor that is not in a list of its own. Then a variable *)
    (* that is not declared, one that is declared and not bound, and one whose relation names a variable that is not bound *)
    progTestProblems["progTestKeep",
      {
        Load[{progTestU[i], {progTestNotDeclared[i]}}, "In"],
        Load[progTestDeclaredVarlist, "In"],
        Load[progTestDDVarlist, "Derivs"]
      }
    ],
    {
      {"EVar", 1, "progTestU[i]", "Var progTestU[i] must be a list of one tensor, at most one symmetry, at most one PrintAs and at most one of DerivativeOf, TimeDerivativeOf, DissipationOf and SumOf."},
      {"EUnbound", 1, progTestNotDeclared},
      {"EUnbound", 2, progTestD},
      {"EBase", 3, progTestDD, "DerivativeOf", progTestD, "Load", "Derivs", "progTestKeep"}
    },
    TestID -> "Check-VariableNotBound"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a node names a variable by the head of its var and reads the declared record: a relation the var states *)
    (* is not read against the declarations, so a bound variable is found, and one that is not declared is not bound *)
    progTestProblems["progTestKeep",
      {
        Load[{{progTestU[i], TimeDerivativeOf -> progTestS}}, "In"],
        Load[{{progTestU[i], DerivativeOf -> progTestNoSuchBase}}, "In"],
        Load[{{progTestNotDeclared[i], DerivativeOf -> progTestNoSuchBase}}, "In"]
      }
    ],
    {
      {"EUnbound", 3, progTestNotDeclared}
    },
    TestID -> "Check-NodeNamesByHead"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* one component in place of a varlist resolves through its head, and must be an independent component of *)
    (* a bound variable: the mirror of a symmetric pair is none, and neither is the tensor with abstract indices *)
    progTestProblems["progTestKeep",
      {
        Load[progTestM[{2, -testCart}, {3, -testCart}], "In"],
        Load[progTestM[{3, -testCart}, {2, -testCart}], "In"],
        Load[progTestU[i], "In"],
        Load[progTestS[], "In"],
        Load[progTestD[{1, testCart}], "In"],
        Load[progTestNotDeclared[{1, testCart}], "In"]
      }
    ],
    {
      {"EComponent", 2, "progTestM[{3, -testCart}, {2, -testCart}]", progTestM},
      {"EComponent", 3, "progTestU[i]", progTestU},
      {"EUnbound", 5, progTestD},
      {"EUnbound", 6, progTestNotDeclared}
    },
    TestID -> "Check-OneComponent-IndependentOfABoundVariable"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the variable of one component is checked like a variable of a varlist: the mode, the storage, *)
    (* the relation a formatter reads and the equation, once each *)
    progTestProblems["progTestKeep",
      {
        Load[progTestU[{1, testCart}], "MoreInOut"],
        Load[progTestV[{1, testCart}], "In"],
        Load[progTestP[{1, -testCart}], "Derivs"],
        Load[progTestDD[{1, -testCart}, {2, testCart}], "Derivs"],
        Store[progTestS[], "Out"],
        Store[progTestR[{2, testCart}], "Out", SuffixName -> "Puncture"],
        Store[progTestR[{2, testCart}], "Out", SuffixName -> "alt"]
      }
    ],
    {
      {"EMode", 1, "progTestKeep", "Load", "MoreInOut", "It accepts \"In\", \"Derivs\"."},
      {"EStorage", 2, "progTestKeep", "Load", "In", progTestV, "Temp", "The mode is for \"Grid\", \"Tile\" storage."},
      {"ERelation", 3, progTestP, "DerivativeOf", "Load", "Derivs", "progTestKeep"},
      {"EBase", 4, progTestDD, "DerivativeOf", progTestD, "Load", "Derivs", "progTestKeep"},
      {"EEquation", 5, progTestS, ""},
      {"EEquation", 6, progTestR, " with SuffixName \"Puncture\""}
    },
    TestID -> "Check-OneComponent-CheckedLikeAVariable"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a formatter marked with Requires reads a relation: a variable that does not declare it is a problem, *)
    (* found from the mark in the table, and one that declares it is none *)
    progTestProblems["progTestKeep", {Load[Join[progTestDerivVarlist, progTestPlainVarlist], "Derivs"]}],
    {{"ERelation", 1, progTestP, "DerivativeOf", "Load", "Derivs", "progTestKeep"}},
    TestID -> "Check-RelationTheFormatterReads"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Store needs an equation set for the variable under its suffix name; a Load needs none *)
    progTestProblems["progTestKeep",
      {
        Load[progTestGridVarlist, "In"],
        Store[progTestGridVarlist, "Out"],
        Store[progTestOutVarlist, "Out", SuffixName -> "Puncture"],
        Store[progTestOutVarlist, "Out", SuffixName -> "alt"]
      }
    ],
    {
      {"EEquation", 2, progTestS, ""},
      {"EEquation", 2, progTestU, ""},
      {"EEquation", 3, progTestR, " with SuffixName \"Puncture\""}
    },
    TestID -> "Check-StoreWithoutAnEquation"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a node may have several problems, and every one of them is found: an unknown mode does not hide *)
    (* a variable that is not bound or a missing equation *)
    progTestProblems["progTestKeep", {Store[Join[progTestDeclaredVarlist, progTestGridVarlist, progTestTempVarlist], "NoSuchStore"]}][[All, 1 ;; 2]],
    {{"EMode", 1}, {"EUnbound", 1}, {"EEquation", 1}, {"EEquation", 1}},
    TestID -> "Check-EveryProblemOfANode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* every problem is reported in one run, one message each, and then the run stops: *)
    (* nothing is computed, so no right-hand side is evaluated, and nothing is written *)
    ResetContext[];
    progTestCount = 0;
    {
      progTestGenerate["progTestKeep",
        {
          Store[progTestCountedVarlist, "Temp"],
          Load[progTestGridVarlist, "MoreInOut"],
          Load[progTestTempVarlist, "In"],
          Load[progTestPlainVarlist, "Derivs"],
          Load[progTestDeclaredVarlist, "In"],
          Store[progTestOutVarlist, "Out", SuffixName -> "Puncture"],
          progTestNotANode
        }
      ],
      progTestCount,
      progTestStatements,
      FileExistsQ[progTestFile]
    },
    {$Failed, 0, {}, False},
    {Generate::EMode, Generate::EStorage, Generate::ERelation, Generate::EUnbound, Generate::EEquation, Generate::ENode, Generate::EProblems},
    TestID -> "Generate-ReportsEveryProblemAndComputesNothing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the fourth and the fifth problem of a kind are reported like the first: the kernel would stop printing *)
    (* a message after its third use, which is switched off for the report and on again after it *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep", Table[Load[progTestGridVarlist, "NoSuchMode" <> ToString[k]], {k, 5}]],
      Head[General::stop]
    },
    {$Failed, String},
    {Generate::EMode, Generate::EMode, Generate::EMode, Generate::EMode, Generate::EMode, Generate::EProblems},
    TestID -> "Generate-ReportsMoreThanThreeProblemsOfAKind"
  ]
];

(* ========================================= *)
(* Test: a run that stops after the check writes nothing *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a variable with an equation may have a component no rule of it matches, which is found when *)
    (* the right-hand sides are evaluated: the run stops at the first one *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestTileVarlist, "Out"]}],
      progTestGenerate["progTestKeep", {"// before", Store[progTestTileVarlist, "Out"]}],
      FileExistsQ[progTestFile]
    },
    {{}, $Failed, False},
    {Generate::ENoRule},
    TestID -> "Generate-ComponentWithoutARightHandSide-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an equation may read a variable that is declared and not bound, which has no value to put in its place: *)
    (* a vector, or a scalar. What an equation reads is not known before it is evaluated, so the check finds *)
    (* nothing, and the run stops at the first one with the binding that is missing *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestNoValueVarlist, "Temp"]}],
      progTestGenerate["progTestKeep", {"// before", Store[Take[progTestNoValueVarlist, 1], "Temp"]}],
      progTestGenerate["progTestKeep", {Store[Drop[progTestNoValueVarlist, 1], "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {{}, $Failed, $Failed, False},
    {Generate::EUnboundRead, Generate::EUnboundRead},
    TestID -> "Generate-RightHandSideReadsAVariableThatIsNotBound-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the same holds where the text of the equation does not name the variable, only a function it calls: the *)
    (* question is asked of the evaluated right-hand side. A tensor defined outside Generato that *)
    (* ComponentValue was not called for is no variable, and stops the run as what is no C code *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestHiddenVarlist, "Temp"]}],
      progTestGenerate["progTestKeep", {"// before", Store[Take[progTestHiddenVarlist, 1], "Temp"]}],
      progTestGenerate["progTestKeep", {Store[Drop[progTestHiddenVarlist, 1], "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {{}, $Failed, $Failed, False},
    {Generate::EUnboundRead, Generate::ENoValue},
    TestID -> "Generate-RightHandSideReadsAVariableWithoutAValue-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an equation that names a variable that is declared and not bound and reads no component of it is *)
    (* generated: what it names is not what it reads *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestAwayVarlist, "Temp"]}],
      progTestGenerate["progTestKeep", {Store[progTestAwayVarlist, "Temp"]}],
      #["RHS"]& /@ progTestStatements === (progTestS[[ijk]] #[[ijk]]& /@ {progTestU1, progTestU2, progTestU3})
    },
    {{}, {"store Temp progTestNA1", "store Temp progTestNA2", "store Temp progTestNA3"}, True},
    TestID -> "Generate-EquationNamesAVariableThatIsNotBoundAndReadsNone-IsGenerated"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the C expression of a bound component is its name with the point index as a part, which is a value. The *)
    (* head of a tensor applied to anything is none: to component indices, to nothing, or to what is no index *)
    ResetContext[];
    Sort /@ (NonCParts[#, BoundValues[]]& /@ {
      progTestS[[ijk]] + 2 progTestU1[[ijk]],
      progTestDN[] + progTestD[{1, testCart}],
      progTestS[ijk] + progTestU[1]
    }),
    {{}, Sort[{progTestDN[], progTestD[{1, testCart}]}], Sort[{progTestS[ijk], progTestU[1]}]},
    TestID -> "NonCParts-ATensorWithComponentIndicesOrNone"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a tensor on an abstract index, up or down, and a derivative of what did become its C expression *)
    ResetContext[];
    NonCParts[#, BoundValues[]]& /@ {
      2 progTestU[j],
      progTestM[-j, -k],
      progTestV1 testCD[{1, -testCart}][progTestS1]
    },
    {
      {progTestU[j]},
      {progTestM[-j, -k]},
      {testCD[{1, -testCart}][progTestS1]}
    },
    TestID -> "NonCParts-AnAbstractIndexOrADerivative"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* every variable these equations read is bound, and the right-hand side is still no C code: one reads a *)
    (* derivative, which nothing computes, and one a tensor on an index its left-hand side does not name *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestResidueVarlist, "Temp"]}],
      progTestGenerate["progTestKeep", {"// before", Store[Take[progTestResidueVarlist, 1], "Temp"]}],
      progTestGenerate["progTestKeep", {Store[Drop[progTestResidueVarlist, 1], "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {{}, $Failed, $Failed, False},
    {Generate::ENoValue, Generate::ENoValue},
    TestID -> "Generate-RightHandSideReadsADerivativeOrAStrayIndex-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what C text is written for passes: a number, a rational among them, an operator, a function CForm prints under *)
    (* its own name, a component with its point index and one that is stored without, and a declared constant *)
    ResetContext[];
    NonCParts[progTestU1[[ijk]] / 2 + Sqrt[progTestS[[ijk]]] + Max[progTestV2, 3.5] + progTestConst progTestV1, BoundValues[]],
    {},
    TestID -> "NonCParts-CCodeHasNone"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a function of Wolfram that was left unevaluated, Null, and an expression whose head is no symbol: each is *)
    (* returned whole, and what is beside it is C code *)
    ResetContext[];
    NonCParts[#, BoundValues[]]& /@ {
      3 If[progTestFlag > 0, progTestV1, 2 progTestV1],
      Null,
      progTestV1 LieD[progTestU[j]][progTestS1]
    },
    {
      {If[progTestFlag > 0, progTestV1, 2 progTestV1]},
      {Null},
      {LieD[progTestU[j]][progTestS1]}
    },
    TestID -> "NonCParts-AnUnevaluatedFunctionNullOrACompoundHead"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a function the kernel marks as numeric is C code, also one no list would name: 1/Tanh[x] is Coth[x] once it is *)
    (* evaluated. A comparison, a List and Det have no mark and are returned *)
    ResetContext[];
    NonCParts[#, BoundValues[]]& /@ {
      progTestV1 / Tanh[progTestV2] + Mod[progTestV1, 2] + Erf[progTestV2],
      progTestV1 > 0,
      {progTestV1, progTestV2},
      Det[progTestV1]
    },
    {
      {},
      {progTestV1 > 0},
      {{progTestV1, progTestV2}},
      {Det[progTestV1]}
    },
    TestID -> "NonCParts-ANumericFunctionIsCCode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a symbol of Wolfram is C code where the kernel marks it Constant, Pi or E, and any other is what an *)
    (* evaluation left where it gave no value. $Failed, Indeterminate and True were each written to the file as *)
    (* they were *)
    ResetContext[];
    NonCParts[#, BoundValues[]]& /@ {
      2 Pi progTestV1 + E,
      progTestV1 $Failed,
      Indeterminate,
      True progTestV2
    },
    {
      {},
      {$Failed},
      {Indeterminate},
      {True}
    },
    TestID -> "NonCParts-ASymbolOfWolframIsCCodeOnlyIfConstant"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the values are the C expressions binding gave the components of the bound variables: with the point index *)
    (* of its storage, or the name alone for one that is stored without. The name of a component that has a point *)
    (* index is none without it, and a variable that is declared and not bound has none *)
    ResetContext[];
    With[{values = BoundValues[]},
      {
        AssociationQ[values],
        KeyExistsQ[values, #]& /@ {progTestS[[ijk]], progTestU1[[ijk]], progTestT1[[tI]], progTestV1},
        KeyExistsQ[values, #]& /@ {progTestU1, progTestD1, progTestD[{1, testCart}], progTestV}
      }
    ],
    {True, {True, True, True, True}, {False, False, False, False}},
    TestID -> "BoundValues-TheExprOfEachComponentOfABoundVariable"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a symbol is C code only where something says so: it is a value or a declared constant. Each of these was *)
    (* written to the file as it was: a name that was mistyped, the name of a grid component without its point *)
    (* index, the head of a tensor without its indices, bound or not, a chart, a function that is not of Wolfram, *)
    (* a string, and a complex number *)
    ResetContext[];
    Sort /@ (NonCParts[#, BoundValues[]]& /@ {
      progTestV1 progTestTypo,
      2 progTestU1,
      2 progTestM + progTestD,
      testCart progTestV1,
      progTestCFunction[progTestV1],
      progTestV1 + "text",
      Sqrt[-1] progTestV1
    }),
    {
      {progTestTypo},
      {progTestU1},
      Sort[{progTestM, progTestD}],
      {testCart},
      {progTestCFunction[progTestV1]},
      {"text"},
      {I}
    },
    TestID -> "NonCParts-ANameNothingDeclaredIsNoCCode"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a list drops Nothing and takes a Splice apart, so a part that is one of them would be gone from the list *)
    (* it is returned in, and from the arguments of a sum read as a list: each is returned held. The check of *)
    (* SetEQN asks the same grammar, so it finds them too *)
    ResetContext[];
    (* each is asked alone: a list of them, to map over, would not keep Nothing either *)
    {
      NonCParts[Nothing, BoundValues[]],
      NonCParts[progTestV1 + Nothing, BoundValues[]],
      NonCParts[2 Splice[{}] progTestV1, BoundValues[]],
      NonCParts[progTestV1 + progTestTypo, BoundValues[]],
      UndefinedParts[Nothing],
      UndefinedParts[progTestS[] + Nothing],
      UndefinedParts[progTestS[] + 1]
    },
    {
      {HoldForm[Nothing]},
      {HoldForm[Nothing]},
      {HoldForm[Splice[{}]]},
      {progTestTypo},
      {HoldForm[Nothing]},
      {HoldForm[Nothing]},
      {}
    },
    TestID -> "NonCParts-APartAListDoesNotKeepIsReturnedHeld"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a right-hand side that is Nothing, or holds it, stops the run: each was written to the file as it was *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestVanishVarlist, "Temp"]}],
      progTestGenerate["progTestKeep", {"// before", Store[progTestVanishVarlist[[{1}]], "Temp"]}],
      progTestGenerate["progTestKeep", {Store[progTestVanishVarlist[[{2}]], "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {{}, $Failed, $Failed, False},
    {Generate::ENoValue, Generate::ENoValue},
    TestID -> "Generate-RightHandSideIsOrHoldsNothing-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a right-hand side that a replace rule turns into a Sequence is not one expression, so the guard gives no *)
    (* answer for it. A statement is made only where the guard answers that all of it is C code, so the run *)
    (* stops; without the rule the same equation is generated *)
    ResetContext[];
    {
      progTestGenerate["progTestKeep", {Store[progTestVanishVarlist[[{3}]], "Temp"]}],
      progTestGenerate["progTestKeep", {"// before", Store[progTestVanishVarlist[[{3}]], "Temp", ExtraReplaceRules -> {1 -> Sequence[progTestConst, progTestConst]}]}],
      FileExistsQ[progTestFile]
    },
    {{"store Temp progTestQS"}, $Failed, False},
    {Generate::ENoValue},
    TestID -> "Generate-RightHandSideIsASequence-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an equation that names a constant the script declared is generated, and one that names what nothing *)
    (* declared stops the run: a delayed equation is not read when it is set, so this is where it is found *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestNameVarlist, "Temp"]}],
      progTestGenerate["progTestKeep", {Store[Take[progTestNameVarlist, 1], "Temp"]}],
      #["RHS"]& /@ progTestStatements === (progTestConst #[[ijk]]& /@ {progTestU1, progTestU2, progTestU3}),
      progTestGenerate["progTestKeep", {"// before", Store[Drop[progTestNameVarlist, 1], "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {{}, {"store Temp progTestCK1", "store Temp progTestCK2", "store Temp progTestCK3"}, True, $Failed, False},
    {Generate::ENoValue},
    TestID -> "Generate-RightHandSideNamesWhatNothingDeclared-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* every variable these equations read is bound and has its values, and the right-hand side is still no C code: *)
    (* an If that was left unevaluated, and the Null of a body that ends in ";". Each was written to the file as it was *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[Take[progTestNotCVarlist, 2], "Temp"]}],
      progTestGenerate["progTestKeep", {"// before", Store[progTestNotCVarlist[[{1}]], "Temp"]}],
      progTestGenerate["progTestKeep", {Store[progTestNotCVarlist[[{2}]], "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {{}, $Failed, $Failed, False},
    {Generate::ENoValue, Generate::ENoValue},
    TestID -> "Generate-RightHandSideIsAnUnevaluatedIfOrNull-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Lie derivative is no C code, and the tensor on a stray index is in its head, where a search of the *)
    (* arguments does not look: it was written to the file as LieD(uU(k))(phi) *)
    ResetContext[];
    {
      progTestProblems["progTestKeep", {Store[progTestNotCVarlist[[{3}]], "Temp"]}],
      progTestGenerate["progTestKeep", {"// before", Store[progTestNotCVarlist[[{3}]], "Temp"]}],
      FileExistsQ[progTestFile]
    },
    {{}, $Failed, False},
    {Generate::ENoValue},
    TestID -> "Generate-RightHandSideIsALieDerivative-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a throw Generato did not raise, in a right-hand side, is not caught here: it ends the run, *)
    (* and since nothing is written before the last line is rendered, no file is left *)
    ResetContext[];
    If[FileExistsQ[progTestFile], DeleteFile[progTestFile]];
    {
      Catch[Catch[Generate["progTestKeep", progTestFile, {"// before", Store[progTestThrowingVarlist, "Temp"]}]; "NoThrow", GeneratoFailure]],
      FileExistsQ[progTestFile]
    },
    {"not raised by Generato", False},
    TestID -> "Generate-ThrowInARightHandSide-WritesNothing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a program that passes the check has each right-hand side evaluated once *)
    ResetContext[];
    progTestCount = 0;
    {
      progTestGenerate["progTestKeep", {Store[progTestCountedVarlist, "Temp"]}],
      progTestCount
    },
    {{"store Temp progTestW1", "store Temp progTestW2", "store Temp progTestW3"}, 3},
    TestID -> "Generate-EvaluatesEachRightHandSideOnce"
  ]
];

(* ========================================= *)
(* Test: a call that cannot generate stops, and is not inert *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a backend that is not registered, and that Generato has no file for, stops the run before the program is read *)
    ResetContext[];
    progTestCount = 0;
    {
      progTestGenerate["progTestNotRegistered", {Store[progTestCountedVarlist, "Temp"], progTestNotANode}],
      progTestCount
    },
    {$Failed, 0},
    {ResolveBackend::EUnknown},
    TestID -> "Generate-UnknownBackend-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a call without a program, or with a program that is not a list, stops: left inert, *)
    (* the script would write nothing and report success *)
    {
      Catch[Generate["progTestKeep", progTestFile]; "NoThrow", GeneratoFailure],
      Catch[Generate["progTestKeep", progTestFile, Load[progTestGridVarlist, "In"]]; "NoThrow", GeneratoFailure],
      FileExistsQ[progTestFile]
    },
    {$Failed, $Failed, False},
    {Generate::EArguments, Generate::EArguments},
    TestID -> "Generate-OtherArguments-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a rule after the program whose name is no option of Generate, the call stops like any call of *)
    (* another shape, and so does a second program *)
    ResetContext[];
    <|
      "an option Generate does not have" ->
        Catch[Generate["progTestKeep", progTestFile, {"// a line"}, progTestNoSuchOption -> True]; "NoThrow", GeneratoFailure],
      "a second program" ->
        Catch[Generate["progTestKeep", progTestFile, {"// a line"}, {"// another"}]; "NoThrow", GeneratoFailure],
      "a file was written" -> FileExistsQ[progTestFile]
    |>,
    <|
      "an option Generate does not have" -> $Failed,
      "a second program" -> $Failed,
      "a file was written" -> False
    |>,
    {Generate::EArguments, Generate::EArguments},
    TestID -> "Generate-GivenWhatIsNoOption-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a KeptAcrossBarriers that is not an association from the head of a variable to a list of heads, *)
    (* the call stops: left to run, a table of another shape would be compared as if it stated nothing *)
    ResetContext[];
    <|
      "a list of rules" ->
        Catch[Generate["progTestKeep", progTestFile, {"// a line"}, KeptAcrossBarriers -> {progTestFieldV -> {progTestFieldF}}]; "NoThrow", GeneratoFailure],
      "a variable that is kept, not in a list" ->
        Catch[Generate["progTestKeep", progTestFile, {"// a line"}, KeptAcrossBarriers -> <|progTestFieldV -> progTestFieldF|>]; "NoThrow", GeneratoFailure],
      "a file was written" -> FileExistsQ[progTestFile]
    |>,
    <|
      "a list of rules" -> $Failed,
      "a variable that is kept, not in a list" -> $Failed,
      "a file was written" -> False
    |>,
    {Generate::EArguments, Generate::EArguments},
    TestID -> "Generate-GivenATableOfAnotherShape-Stops"
  ]
];

(* ========================================= *)
(* Test: the names of the old surface stop the run *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* each removed name is defined only to stop the run, whatever it is called with: left undefined, *)
    (* an old script would run to its end, write nothing and report success *)
    {
      Catch[SetOutputFile["progTestOld.hxx"]; "NoThrow", GeneratoFailure],
      Catch[PrintInitializations[{progTestMode -> "MainIn"}, progTestGridVarlist]; "NoThrow", GeneratoFailure],
      Catch[PrintEquations[{progTestMode -> "Temp"}, progTestTempVarlist]; "NoThrow", GeneratoFailure],
      Catch[pr["// a line"]; "NoThrow", GeneratoFailure],
      Catch[pr[]; "NoThrow", GeneratoFailure]
    },
    {$Failed, $Failed, $Failed, $Failed, $Failed},
    {SetOutputFile::ERemoved, PrintInitializations::ERemoved, PrintEquations::ERemoved, pr::ERemoved, pr::ERemoved},
    TestID -> "OldSurface-EachRemovedName-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* SetMainPrint holds the main content it is given: nothing of it is evaluated, *)
    (* so the one message an old script gets is that of SetMainPrint *)
    progTestHeld = False;
    {
      Catch[
        SetMainPrint[
          progTestHeld = True;
          pr[];
          PrintInitializations[{progTestMode -> "MainIn"}, progTestGridVarlist]
        ];
        "NoThrow",
        GeneratoFailure
      ],
      progTestHeld
    },
    {$Failed, False},
    {SetMainPrint::ERemoved},
    TestID -> "OldSurface-SetMainPrint-StopsWithoutEvaluatingItsContent"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the message of a removed name says what to write in its place and where the porting is described *)
    {SetMainPrint::ERemoved, pr::ERemoved},
    {
      "SetMainPrint was removed. Pass the program as a list to Generate. See README, \"Porting a script\".",
      "pr was removed. A line of output is a string in the program handed to Generate. See README, \"Porting a script\"."
    },
    TestID -> "OldSurface-MessageIsAPortingPointer"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a setter that was renamed stops the run under its old name and sets nothing: left undefined, *)
    (* a script that still calls it would generate with the default of the key *)
    ResetContext[];
    {
      Catch[SetPVerbose[False]; "NoThrow", GeneratoFailure],
      Catch[SetPrintHeaderMacro[False]; "NoThrow", GeneratoFailure],
      Catch[SetSuffixUnprotected["$Upt"]; "NoThrow", GeneratoFailure],
      Catch[SetCheckInputEquations[True]; "NoThrow", GeneratoFailure],
      Catch[SetUseLetterForTensorComponent[True]; "NoThrow", GeneratoFailure],
      Catch[SetUseLetterForTensorComponet[True]; "NoThrow", GeneratoFailure],
      Catch[SetInterfaceWithNonCoordBasis[True]; "NoThrow", GeneratoFailure],
      GetConfiguration[] === (ResetContext[]; GetConfiguration[])
    },
    {$Failed, $Failed, $Failed, $Failed, $Failed, $Failed, $Failed, True},
    {SetPVerbose::ERemoved, SetPrintHeaderMacro::ERemoved, SetSuffixUnprotected::ERemoved, SetCheckInputEquations::ERemoved, SetUseLetterForTensorComponent::ERemoved, SetUseLetterForTensorComponet::ERemoved, SetInterfaceWithNonCoordBasis::ERemoved},
    TestID -> "OldSurface-EachRenamedSetter-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* and its message names the setter to call *)
    {SetPVerbose::ERemoved, SetUseLetterForTensorComponet::ERemoved},
    {
      "SetPVerbose was removed. Call SetVerbose in its place. See README, \"Porting a script\".",
      "SetUseLetterForTensorComponet was removed. Call SetLetterIndices in its place. See README, \"Porting a script\"."
    },
    TestID -> "OldSurface-RenamedSetter-MessageNamesTheNewSetter"
  ]
];

(* ========================================= *)
(* Test: Contribution, one part of an equation that is set in parts *)
(* ========================================= *)

(*
  What the equations that are stored in parts read: a scalar that is first readable at each of three stages, and a
  vector at the first and at the last. Then the variables the equations are of:
  - a scalar and a vector on the grid, each with a bound temporary that declares SumOf of it
  - a temporary scalar nothing declares SumOf of
  - a scalar on the grid with two bound temporaries that declare SumOf of it
  - a scalar that is declared and not bound
  The tests before these reset the configuration, and a component has the point index of where it is bound
*)
SetGridPointIndex["[[ijk]]"];

progTestPartReadVarlist =
  GridTensors[
    {progTestPartEarly[]}, {progTestPartMiddle[]}, {progTestPartLate[]},
    {progTestPartEarlyVector[i]}, {progTestPartLateVector[i]}
  ];

progTestPartStages = <|
  "early" -> {progTestPartEarly, progTestPartEarlyVector},
  "middle" -> {progTestPartMiddle},
  "late" -> {progTestPartLate, progTestPartLateVector}
|>;

progTestPartOutVarlist = GridTensors[{progTestPartSummed[]}, {progTestPartSummedVector[i]}, {progTestPartSummedTwice[]}];

progTestPartSumVarlist = TempTensors[{progTestPartSum[], SumOf -> progTestPartSummed}, {progTestPartSumVector[i], SumOf -> progTestPartSummedVector}];

progTestPartTwoSumsVarlist = TempTensors[{progTestPartFirstSum[], SumOf -> progTestPartSummedTwice}, {progTestPartSecondSum[], SumOf -> progTestPartSummedTwice}];

progTestPartInItselfVarlist = TempTensors[{progTestPartInItself[]}];

(* A variable of a grid that no variable declares SumOf of *)
progTestPartOnGridVarlist = GridTensors[{progTestPartOnGrid[]}];

progTestPartNotBoundVarlist = DefTensors[{progTestPartNotBound[]}];

(* A backend that keeps the statement of each of the three stores a part is given: "Out" is kept by progTestKeep *)
DefineBackend["progTestParts", <|
  "Extends" -> "progTestKeep",
  "Store" -> <|"Begin" -> <|"Temp" -> progTestKeepAs["store"]|>, "AddTo" -> <|All -> progTestKeepAs["store"]|>|>
|>];

(*
  The parts last as long as the kernel, and Generate holds every program to every equation that is set in parts. So
  a test that sets one keeps the parts to itself: the store is empty where the test starts and is what it was
  after it, and the tests after it are not asked for the parts of this one
*)
SetAttributes[progTestWithPartsOfItsOwn, HoldAll];

progTestWithPartsOfItsOwn[body_] :=
  Block[{Generato`Equation`Private`$Parts = <||>}, body];

(* What each statement of the last run assigns: its mode, the component it assigns to and its right-hand side as text *)
progTestAssignments[] :=
  <|"Mode" -> #["Mode"], "To" -> #["Component", "Name"], "RHS" -> ToString[#["RHS"], InputForm]|>& /@ progTestStatements;

AppendTo[$AllTests,
  VerificationTest[
    (* a Contribution has no definition: the node evaluates to itself, a value with the arguments it was given *)
    Module[{part = Contribution[progTestPartSummed, "early", SuffixName -> "alt"]},
      {Head[part], List @@ part === {progTestPartSummed, "early", SuffixName -> "alt"}, DownValues[Contribution], UpValues[Contribution], SubValues[Contribution]}
    ],
    {Contribution, True, {}, {}, {}},
    TestID -> "Part-Node-EvaluatesToItself"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given an equation with parts at three stages and a temporary that declares SumOf of its variable: the first *)
    (* part declares the sum, the one between adds to it, and the last is written to the variable with the sum *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummed[], 2 progTestPartEarly[] + 3 progTestPartMiddle[] + 5 progTestPartLate[]];
      progTestGenerate["progTestParts",
        {Contribution[progTestPartSummed, "early"], Contribution[progTestPartSummed, "middle"], Contribution[progTestPartSummed, "late"]}
      ];
      progTestAssignments[]
    ],
    {
      <|"Mode" -> "Begin", "To" -> "progTestPartSum", "RHS" -> "2*progTestPartEarly[[ijk]]"|>,
      <|"Mode" -> "AddTo", "To" -> "progTestPartSum", "RHS" -> "3*progTestPartMiddle[[ijk]]"|>,
      <|"Mode" -> "Out", "To" -> "progTestPartSummed", "RHS" -> "progTestPartSum + 5*progTestPartLate[[ijk]]"|>
    },
    TestID -> "Part-GivenThreeStagesAndASumVariable-TheSumIsBegunAddedToAndWrittenWithTheLastPart"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given the same three stages and no variable that declares SumOf: the equation is summed in its own variable, *)
    (* which the first part declares and every other part adds to, and no part carries anything *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartInItself[], 2 progTestPartEarly[] + 3 progTestPartMiddle[] + 5 progTestPartLate[]];
      progTestGenerate["progTestParts",
        {Contribution[progTestPartInItself, "early"], Contribution[progTestPartInItself, "middle"], Contribution[progTestPartInItself, "late"]}
      ];
      progTestAssignments[]
    ],
    {
      <|"Mode" -> "Begin", "To" -> "progTestPartInItself", "RHS" -> "2*progTestPartEarly[[ijk]]"|>,
      <|"Mode" -> "AddTo", "To" -> "progTestPartInItself", "RHS" -> "3*progTestPartMiddle[[ijk]]"|>,
      <|"Mode" -> "AddTo", "To" -> "progTestPartInItself", "RHS" -> "5*progTestPartLate[[ijk]]"|>
    },
    TestID -> "Part-GivenThreeStagesAndNoSumVariable-TheVariableIsBegunAndAddedTo"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given parts at two stages and a sum variable, no part is between: the first declares the sum and the last *)
    (* is written with it *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummed[], 2 progTestPartEarly[] + 5 progTestPartLate[]];
      progTestGenerate["progTestParts", {Contribution[progTestPartSummed, "early"], Contribution[progTestPartSummed, "late"]}];
      progTestAssignments[]
    ],
    {
      <|"Mode" -> "Begin", "To" -> "progTestPartSum", "RHS" -> "2*progTestPartEarly[[ijk]]"|>,
      <|"Mode" -> "Out", "To" -> "progTestPartSummed", "RHS" -> "progTestPartSum + 5*progTestPartLate[[ijk]]"|>
    },
    TestID -> "Part-GivenTwoStagesAndASumVariable-TheSumIsBegunAndWrittenWithTheLastPart"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given an equation with one part: with a sum variable the part is written to the variable and the sum is not *)
    (* read, and without one the part declares the variable *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummed[], 3 progTestPartMiddle[]];
      SetEQN[{Stages -> progTestPartStages}, progTestPartInItself[], 7 progTestPartMiddle[]];
      progTestGenerate["progTestParts", {Contribution[progTestPartSummed, "middle"], Contribution[progTestPartInItself, "middle"]}];
      progTestAssignments[]
    ],
    {
      <|"Mode" -> "Out", "To" -> "progTestPartSummed", "RHS" -> "3*progTestPartMiddle[[ijk]]"|>,
      <|"Mode" -> "Begin", "To" -> "progTestPartInItself", "RHS" -> "7*progTestPartMiddle[[ijk]]"|>
    },
    TestID -> "Part-GivenOneStage-WithASumVariableItIsWrittenAndWithoutItDeclaresTheVariable"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a variable of a grid and no variable that declares SumOf of it: its first part would declare a grid *)
    (* function, which is no C code. "Begin" is for a temporary, so the node of the first part has no formatter, *)
    (* and that is the one problem: a part that adds to the variable has one *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartOnGrid[], 2 progTestPartEarly[] + 3 progTestPartMiddle[] + 5 progTestPartLate[]];
      Take[#, 7]& /@
        progTestProblems["progTestParts",
          {Contribution[progTestPartOnGrid, "early"], Contribution[progTestPartOnGrid, "middle"], Contribution[progTestPartOnGrid, "late"]}
        ]
    ],
    {{"EStorage", 1, "progTestParts", "Store", "Begin", progTestPartOnGrid, "Grid"}},
    TestID -> "Part-GivenAVariableOfAGridAndNoSumVariable-TheFirstPartHasNoFormatter"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a node of a variable is the parts of its components, in component order, and the component of the sum is *)
    (* the one of the component of the equation *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummedVector[i_], 2 progTestPartEarlyVector[i] + 5 progTestPartLateVector[i]];
      {
        progTestGenerate["progTestParts", {Contribution[progTestPartSummedVector, "early"], Contribution[progTestPartSummedVector, "late"]}],
        ToString[#["RHS"], InputForm]& /@ progTestStatements
      }
    ],
    {
      {
        "store Begin progTestPartSumVector1", "store Begin progTestPartSumVector2", "store Begin progTestPartSumVector3",
        "store Out progTestPartSummedVector1", "store Out progTestPartSummedVector2", "store Out progTestPartSummedVector3"
      },
      {
        "2*progTestPartEarlyVector1[[ijk]]", "2*progTestPartEarlyVector2[[ijk]]", "2*progTestPartEarlyVector3[[ijk]]",
        "progTestPartSumVector1 + 5*progTestPartLateVector1[[ijk]]",
        "progTestPartSumVector2 + 5*progTestPartLateVector2[[ijk]]",
        "progTestPartSumVector3 + 5*progTestPartLateVector3[[ijk]]"
      }
    },
    TestID -> "Part-GivenAVector-EachComponentIsSummedInTheComponentOfTheSumThatIsOfIt"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a node of one component is the part of that component, and the parts of different components stand in any *)
    (* order among each other: here the second component first, and its last part after the first of the third *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummedVector[i_], 2 progTestPartEarlyVector[i] + 5 progTestPartLateVector[i]];
      progTestGenerate["progTestParts",
        {
          Contribution[progTestPartSummedVector[{2, testCart}], "early"],
          Contribution[progTestPartSummedVector[{1, testCart}], "early"],
          Contribution[progTestPartSummedVector[{1, testCart}], "late"],
          Contribution[progTestPartSummedVector[{3, testCart}], "early"],
          Contribution[progTestPartSummedVector[{2, testCart}], "late"],
          Contribution[progTestPartSummedVector[{3, testCart}], "late"]
        }
      ]
    ],
    {
      "store Begin progTestPartSumVector2",
      "store Begin progTestPartSumVector1",
      "store Out progTestPartSummedVector1",
      "store Begin progTestPartSumVector3",
      "store Out progTestPartSummedVector2",
      "store Out progTestPartSummedVector3"
    },
    TestID -> "Part-GivenNodesOfSingleComponentsInterleaved-EachComponentIsStoredInItsOwnOrder"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an equation that is set in parts under a suffix name is stored by nodes that name it: a node without the *)
    (* suffix name finds no equation in parts *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages, SuffixName -> "alt"}, progTestPartSummed[], 2 progTestPartEarly[] + 5 progTestPartLate[]];
      {
        progTestGenerate["progTestParts",
          {Contribution[progTestPartSummed, "early", SuffixName -> "alt"], Contribution[progTestPartSummed, "late", SuffixName -> "alt"]}
        ],
        progTestProblems["progTestParts", {Contribution[progTestPartSummed, "early"]}]
      }
    ],
    {
      {"store Begin progTestPartSum", "store Out progTestPartSummed"},
      {{"EStaged", 1, progTestPartSummed, ""}}
    },
    TestID -> "Part-GivenAnEquationSetInPartsUnderASuffixName-TheNodesNameIt"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* with RealCoefficients set, a rational coefficient of a part is its machine real, as that of a Store is *)
    ResetContext[];
    SetRealCoefficients[True];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartInItself[], 1/3 progTestPartEarly[]];
      progTestGenerate["progTestParts", {Contribution[progTestPartInItself, "early"]}];
      progTestAssignments[]
    ],
    {<|"Mode" -> "Begin", "To" -> "progTestPartInItself", "RHS" -> "0.3333333333333333*progTestPartEarly[[ijk]]"|>},
    TestID -> "Part-RealCoefficients-ARationalCoefficientOfAPartIsAMachineReal"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a part goes through the guard of every Store: one that reads a variable that is declared and not bound has *)
    (* no value for it, and the run stops where the right-hand side is evaluated and writes nothing *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      With[{stagesWithAVariableThatIsNotBound = <|"early" -> {progTestPartEarly, progTestPartNotBound}|>},
        SetEQN[{Stages -> stagesWithAVariableThatIsNotBound}, progTestPartInItself[], progTestPartEarly[] progTestPartNotBound[]]
      ];
      {
        progTestProblems["progTestParts", {Contribution[progTestPartInItself, "early"]}],
        progTestGenerate["progTestParts", {Contribution[progTestPartInItself, "early"]}],
        FileExistsQ[progTestFile]
      }
    ],
    {{}, $Failed, False},
    {Generate::EUnboundRead},
    TestID -> "Part-GivenAPartThatReadsAVariableThatIsNotBound-StopsAtTheGuardOfAStore"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the statement of a part is a Store statement of the target of its node, with the mode of the node: of the *)
    (* component of the target that is of the component of the equation, and its right-hand side is the part plus *)
    (* that component of what the node carries. Here the second component, of the first part and of the last *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummedVector[i_], 2 progTestPartEarlyVector[i] + 5 progTestPartLateVector[i]];
      With[{variable = DeclaredVariable[progTestPartSummedVector], sum = DeclaredVariable[progTestPartSumVector]},
        With[
          {
            secondComponent = variable["Components"][[2]],
            nodeOfTheFirstPart = <|"Mode" -> "Begin", "Suffix" -> "", "Stage" -> "early", "Target" -> sum, "Carried" -> None|>,
            nodeOfTheLastPart = <|"Mode" -> "Out", "Suffix" -> "", "Stage" -> "late", "Target" -> variable, "Carried" -> sum|>
          },
          Function[statement,
            <|
              "Kind" -> statement["Kind"],
              "Mode" -> statement["Mode"],
              "Variable" -> statement["Variable", "Head"],
              "Component" -> statement["Component", "Name"],
              "Base" -> Replace[statement["Base"], record_Association :> record["Head"]],
              "RHS" -> ToString[statement["RHS"], InputForm]
            |>
          ] /@ {
            PartStatement[GetConfiguration[], nodeOfTheFirstPart, variable, secondComponent],
            PartStatement[GetConfiguration[], nodeOfTheLastPart, variable, secondComponent]
          }
        ]
      ]
    ],
    {
      <|
        "Kind" -> "Store", "Mode" -> "Begin", "Variable" -> progTestPartSumVector, "Component" -> "progTestPartSumVector2",
        "Base" -> progTestPartSummedVector, "RHS" -> "2*progTestPartEarlyVector2[[ijk]]"
      |>,
      <|
        "Kind" -> "Store", "Mode" -> "Out", "Variable" -> progTestPartSummedVector, "Component" -> "progTestPartSummedVector2",
        "Base" -> None, "RHS" -> "progTestPartSumVector2 + 5*progTestPartLateVector2[[ijk]]"
      |>
    },
    TestID -> "PartStatement-GivenTheNodesOfTheFirstAndTheLastPart-AStoreStatementOfTheTargetWithWhatIsCarried"
  ]
];

(* The equation of the scalar that is summed, with a part at each of the three stages *)
progTestSetThreePartsOfSummed[] :=
  SetEQN[{Stages -> progTestPartStages}, progTestPartSummed[], 2 progTestPartEarly[] + 3 progTestPartMiddle[] + 5 progTestPartLate[]];

AppendTo[$AllTests,
  VerificationTest[
    (* given a program without the part at the middle stage: nothing is generated, and the message names the *)
    (* component, the stages of its equation and the stages the program stores *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      progTestSetThreePartsOfSummed[];
      {
        progTestMessageTexts["progTestParts", {Contribution[progTestPartSummed, "early"], Contribution[progTestPartSummed, "late"]}],
        FileExistsQ[progTestFile]
      }
    ],
    {
      {
        "The parts of progTestPartSummed[] are at the stages \"early\", \"middle\", \"late\", and the program stores \"early\", \"late\".",
        "1 problem in the program, nothing was generated."
      },
      False
    },
    {Generate::EParts, Generate::EProblems},
    TestID -> "Part-GivenAPartLeftOut-NothingIsGeneratedAndTheMessageNamesTheStagesStored"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a program with the part at the middle stage twice: the message has the stage twice *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      progTestSetThreePartsOfSummed[];
      progTestMessageTexts["progTestParts",
        {
          Contribution[progTestPartSummed, "early"], Contribution[progTestPartSummed, "middle"],
          Contribution[progTestPartSummed, "middle"], Contribution[progTestPartSummed, "late"]
        }
      ]
    ],
    {
      "The parts of progTestPartSummed[] are at the stages \"early\", \"middle\", \"late\", and the program stores \"early\", \"middle\", \"middle\", \"late\".",
      "1 problem in the program, nothing was generated."
    },
    {Generate::EParts, Generate::EProblems},
    TestID -> "Part-GivenAPartStoredTwice-TheMessageHasItsStageTwice"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a program with each part once and the part at the middle stage after the last: the message has the *)
    (* stages in the order of the program *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      progTestSetThreePartsOfSummed[];
      progTestMessageTexts["progTestParts",
        {Contribution[progTestPartSummed, "early"], Contribution[progTestPartSummed, "late"], Contribution[progTestPartSummed, "middle"]}
      ]
    ],
    {
      "The parts of progTestPartSummed[] are at the stages \"early\", \"middle\", \"late\", and the program stores \"early\", \"late\", \"middle\".",
      "1 problem in the program, nothing was generated."
    },
    {Generate::EParts, Generate::EProblems},
    TestID -> "Part-GivenAPartAfterTheLastOne-TheMessageHasTheStagesInTheOrderOfTheProgram"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* every equation that is set in parts is stored whole: a program with no part of one, of a bound variable or *)
    (* of one that is not bound, is not generated. A problem is of a component, or of the variable that has none *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummedVector[i_], 2 progTestPartEarlyVector[i]];
      SetEQN[{Stages -> progTestPartStages, SuffixName -> "alt"}, progTestPartNotBound[], 2 progTestPartEarly[]];
      progTestMessageTexts["progTestParts", {"// a program without a part"}]
    ],
    {
      "The parts of progTestPartSummedVector[{1, testCart}] are at the stages \"early\", and the program stores none.",
      "The parts of progTestPartSummedVector[{2, testCart}] are at the stages \"early\", and the program stores none.",
      "The parts of progTestPartSummedVector[{3, testCart}] are at the stages \"early\", and the program stores none.",
      "The parts of progTestPartNotBound with SuffixName \"alt\" are at the stages \"early\", and the program stores none.",
      "4 problems in the program, nothing was generated."
    },
    {Generate::EParts, Generate::EParts, Generate::EParts, Generate::EParts, Generate::EProblems},
    TestID -> "Part-GivenEquationsSetInPartsAndAProgramWithoutAPart-EachComponentIsAProblem"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the node is checked like any other, with its position: a stage the equation has no part at, a variable *)
    (* without an equation in parts, one that is not bound, one that two bound temporaries declare SumOf of, and *)
    (* the mirror of no independent component *)
    ResetContext[];
    progTestWithPartsOfItsOwn[
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummed[], 2 progTestPartEarly[] + 5 progTestPartLate[]];
      SetEQN[{Stages -> progTestPartStages}, progTestPartSummedTwice[], 2 progTestPartEarly[]];
      SetEQN[{Stages -> progTestPartStages}, progTestPartNotBound[], 2 progTestPartEarly[]];
      progTestProblems["progTestParts",
        {
          Contribution[progTestPartSummed, "middle"],
          Contribution[progTestPartInItself, "early"],
          Contribution[progTestPartNotBound, "early"],
          Contribution[progTestPartSummedTwice, "early"],
          Contribution[progTestM[{3, -testCart}, {2, -testCart}], "early"]
        }
      ]
    ],
    {
      {"EStage", 1, progTestPartSummed, "", "middle", "\"early\", \"late\""},
      {"EStaged", 2, progTestPartInItself, ""},
      {"EUnbound", 3, progTestPartNotBound},
      {"ESum", 4, progTestPartSummedTwice, "progTestPartFirstSum, progTestPartSecondSum"},
      {"EComponent", 5, "progTestM[{3, -testCart}, {2, -testCart}]", progTestM}
    },
    TestID -> "Part-Check-EachProblemOfANodeWithItsPosition"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Contribution is of one variable, named by its head, or of one component, and of a stage, a string; it takes *)
    (* SuffixName, a string, and no other option *)
    ResetContext[];
    progTestProblems["progTestParts",
      {
        Contribution[progTestPartOutVarlist, "early"],
        Contribution[progTestPartSummed, progTestStageThatIsASymbol],
        Contribution[progTestPartSummed],
        Contribution[progTestPartSummed, "early", ExtraReplaceRules -> {}],
        Contribution[progTestPartSummed, "early", SuffixName -> progTestSuffixThatIsASymbol]
      }
    ][[All, 1 ;; 2]],
    {{"ENode", 1}, {"ENode", 2}, {"ENode", 3}, {"ENode", 4}, {"ENode", 5}},
    TestID -> "Part-Check-NotANode"
  ]
];

(* ========================================= *)
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["ProgramTests.wl completed."]];
