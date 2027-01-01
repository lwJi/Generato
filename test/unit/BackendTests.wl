(* ::Package:: *)

(* BackendTests.wl *)
(* Unit tests for Generato`Backend module: CText, the store formatters, the registry, its merge and the files it reads, *)
(* the lookup of a formatter, Render, Requires and the marks of a load, and for the formatters of the backends in codes/ *)
(* A formatter is a function of one statement, so it is tested on a literal record: no tensor is declared here *)
(* The registry lasts as long as the kernel, so each backend registered here has a name of its own *)

If[Environment["QUIET"] =!= "1", Print["Loading BackendTests.wl..."]];

(* Load Generato which includes Backend *)
If[!MemberQ[$Packages, "Generato`Backend`"],
  Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]
];

SetVerbose[False];
SetPrintDate[False];

(* The text PutAppend writes for expr, which CText reproduces less the final newline where no line is continued *)
PutAppendText[expr_] :=
  Module[{file = FileNameJoin[{$TemporaryDirectory, "generato_backend_putappend.txt"}], text},
    If[FileExistsQ[file], DeleteFile[file]];
    PutAppend[CForm[expr], file];
    text = ReadString[file];
    DeleteFile[file];
    text
  ];

(* A sum long enough to be wrapped several times *)
backendTestLongSum = Sum[k Symbol["backendTestC" <> ToString[k]]^2, {k, 1, 40}];

(* A product whose closing parenthesis is one column past the width, where Wolfram continues the line with a backslash *)
backendTestContinued =
  backendTestA (Sum[Symbol["backendTestC" <> ToString[k]], {k, 1, 5}] + 8 Symbol["backendTestZ" <> StringRepeat["z", 27]]);

(*
  A store statement written out by hand: the component backendTestV1 of a
  variable with the given storage, as an equation refers to it on a grid.
*)
backendTestStatement[mode_String, storage_String] :=
  <|
    "Kind" -> "Store",
    "Mode" -> mode,
    "Variable" -> <|"Head" -> backendTestV, "Name" -> "backendTestV", "Slots" -> {backendTestI}, "Spatial" -> {False}, "Storage" -> storage|>,
    "Component" -> <|"Indices" -> {1}, "Slot" -> 0, "Name" -> "backendTestV1", "Expr" -> backendTestV1[[backendTestIjk]]|>,
    "Base" -> None,
    "RHS" -> backendTestA backendTestB + backendTestD,
    "Config" -> <|"TempVariableType" -> "vreal"|>
  |>;

(* Formatters that say which one was called, and with which component *)
backendTestMark[text_String] := Function[statement, {text <> " " <> statement["Component", "Name"]}];

(* ========================================= *)
(* Test: CText *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a short expression is one line, with no newline at its end *)
    CText[backendTestA backendTestB + backendTestD],
    "backendTestA*backendTestB + backendTestD",
    TestID -> "CText-ShortExpression"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Part expression prints as a C subscript, as a point index does *)
    CText[backendTestA[[backendTestIjk]]],
    "backendTestA[backendTestIjk]",
    TestID -> "CText-PartExpression"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a long expression is broken over lines shorter than 78 characters,
       and a continuation line is indented by two spaces *)
    Module[{textLines = StringSplit[CText[backendTestLongSum], "\n"]},
      {
        Length[textLines] > 3,
        Max[StringLength /@ textLines] < 78,
        AllTrue[Rest[textLines], StringStartsQ[#, "  "] &],
        StringEndsQ[CText[backendTestLongSum], "\n"]
      }
    ],
    {True, True, True, False},
    TestID -> "CText-WrapsLongExpression"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CText is the text PutAppend[CForm[expr]] writes, less its final newline, where Wolfram continues no line *)
    Map[
      CText[#] <> "\n" === PutAppendText[#] &,
      {
        backendTestA backendTestB + backendTestD,
        backendTestLongSum,
        Expand[(backendTestA + backendTestB + backendTestD)^6],
        backendTestA[[backendTestIjk]]^2 / (3 backendTestB[[backendTestIjk]]) - 0.5 Sqrt[backendTestD],
        backendTestF @@ Table[Symbol["backendTestArg" <> ToString[k]], {k, 1, 30}]
      }
    ],
    {True, True, True, True, True},
    TestID -> "CText-MatchesPutAppend"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a line Wolfram continues with a backslash is joined to its continuation: before a closing parenthesis, *)
    (* and inside a number, which a line break in place of the backslash would cut in two *)
    {
      StringContainsQ[PutAppendText[backendTestContinued], "\\\n"],
      CText[backendTestContinued],
      StringContainsQ[PutAppendText[N[Pi, 90] backendTestA], "\\\n"],
      CText[N[Pi, 90] backendTestA]
    },
    {
      True,
      "backendTestA*(backendTestC1 + backendTestC2 + backendTestC3 + \n    backendTestC4 + backendTestC5 + 8*backendTestZzzzzzzzzzzzzzzzzzzzzzzzzzzz)",
      True,
      "3.14159265358979323846264338327950288419716939937510582097494459230781640628620899862803483*backendTestA"
    },
    TestID -> "CText-JoinsAContinuedLine"
  ]
];

(* ========================================= *)
(* Test: the store formatters, each on a literal statement *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* an assignment is one token a line: what the equation refers to, "=", the right-hand side, ";", an empty line *)
    Assign[backendTestStatement["Out", "Grid"]],
    {"backendTestV1[backendTestIjk]", "=", "backendTestA*backendTestB + backendTestD", ";", ""},
    TestID -> "Formatter-Assign"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    AddAssign[backendTestStatement["AddTo", "Grid"]],
    {"backendTestV1[backendTestIjk]", "+=", "backendTestA*backendTestB + backendTestD", ";", ""},
    TestID -> "Formatter-AddAssign"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the plain declaration prints the type, and the component as an equation refers to it *)
    DeclareAssignPlain[backendTestStatement["Temp", "Grid"]],
    {"vreal", "backendTestV1[backendTestIjk]", "=", "backendTestA*backendTestB + backendTestD", ";", ""},
    TestID -> "Formatter-DeclareAssignPlain"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the const declaration prints the bare name of the component *)
    DeclareAssign[backendTestStatement["Temp", "Grid"]],
    {"const vreal", "backendTestV1", "=", "backendTestA*backendTestB + backendTestD", ";", ""},
    TestID -> "Formatter-DeclareAssign"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a long right-hand side is one entry, wrapped as CText wraps it *)
    With[{lines = Assign[Append[backendTestStatement["Out", "Grid"], "RHS" -> backendTestLongSum]]},
      {Length[lines], lines[[3]] === CText[backendTestLongSum], StringContainsQ[lines[[3]], "\n"]}
    ],
    {5, True, True},
    TestID -> "Formatter-LongRightHandSideIsOneEntry"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a formatter reads its argument and nothing else: the setting in the context plays no part *)
    ResetContext[];
    SetTempVariableType["fromTheContext"];
    {
      First[DeclareAssign[backendTestStatement["Temp", "Temp"]]],
      First[DeclareAssignPlain[backendTestStatement["Temp", "Temp"]]]
    },
    {"const vreal", "vreal"},
    TestID -> "Formatter-ReadsOnlyItsStatement"
  ]
];

(* ========================================= *)
(* Test: RHSText, the right-hand side of a statement that reads components of a value storage *)
(* ========================================= *)

(* The record of a component of a value storage, with the fields RHSText reads: backendTestW at [backendTestIjk] *)
backendTestRead[name_String] :=
  <|"Name" -> name, "Expr" -> Symbol[name][[backendTestIjk]], "Local" -> Symbol[name]|>;

(* A right-hand side that reads backendTestW and backendTestQ at the point, and backendTestDW, whose name ends in that of the first *)
backendTestValueRHS = backendTestW[[backendTestIjk]]^2 backendTestA + backendTestDW[[backendTestIjk]] / backendTestW[[backendTestIjk]] - backendTestQ[[backendTestIjk]];

AppendTo[$AllTests,
  VerificationTest[
    (* a statement without "Reads" has the text CText gives its right-hand side *)
    {
      RHSText[backendTestStatement["Temp", "Temp"]],
      RHSText[Append[backendTestStatement["Temp", "Temp"], "RHS" -> backendTestValueRHS]] === CText[backendTestValueRHS],
      RHSText[Append[backendTestStatement["Temp", "Temp"], "Reads" -> {}]]
    },
    {"backendTestA*backendTestB + backendTestD", True, "backendTestA*backendTestB + backendTestD"},
    TestID -> "RHSText-NoReads-IsCText"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a component of "Reads" is written by its bare name wherever the right-hand side reads it; a component that *)
    (* is not among them keeps its index, also one whose name ends in the name of one that is *)
    {
      CText[backendTestValueRHS],
      RHSText[Join[backendTestStatement["Temp", "Temp"], <|"RHS" -> backendTestValueRHS, "Reads" -> {backendTestRead["backendTestW"]}|>]],
      RHSText[Join[backendTestStatement["Temp", "Temp"], <|"RHS" -> backendTestValueRHS, "Reads" -> backendTestRead /@ {"backendTestW", "backendTestQ", "backendTestDW"}|>]]
    },
    {
      "-backendTestQ[backendTestIjk] + \n  backendTestDW[backendTestIjk]/backendTestW[backendTestIjk] + \n  backendTestA*Power(backendTestW[backendTestIjk],2)",
      "-backendTestQ[backendTestIjk] + backendTestDW[backendTestIjk]/backendTestW + \n  backendTestA*Power(backendTestW,2)",
      "-backendTestQ + backendTestDW/backendTestW + \n  backendTestA*Power(backendTestW,2)"
    },
    TestID -> "RHSText-WritesEachReadByItsBareName"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the right-hand side keeps the order it has with the point index: its text is that of CText less the indices, *)
    (* token for token, which is not how CText writes the same right-hand side of bare names. Its lines are those of *)
    (* the text it is written with, and none is longer than the page *)
    With[{rhs = Sum[k Symbol["backendTestC" <> ToString[k]][[backendTestIjk]]^2 backendTestZ, {k, 1, 40}]},
      With[
        {
          text = RHSText[Join[backendTestStatement["Temp", "Temp"], <|"RHS" -> rhs, "Reads" -> Table[backendTestRead["backendTestC" <> ToString[k]], {k, 1, 40}]|>]],
          bare = CText[rhs /. name_[[backendTestIjk]] :> name]
        },
        {
          StringDelete[text, Whitespace] === StringDelete[StringReplace[CText[rhs], "[backendTestIjk]" -> ""], Whitespace],
          Max[StringLength /@ StringSplit[text, "\n"]] <= 77,
          StringContainsQ[text, "["],
          text === bare,
          StringDelete[text, Whitespace] === StringDelete[bare, Whitespace]
        }
      ]
    ],
    {True, True, False, False, False},
    TestID -> "RHSText-KeepsTheOrderOfTheIndexedText"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* every store formatter writes its right-hand side through RHSText *)
    With[{statement = Join[backendTestStatement["Temp", "Grid"], <|"RHS" -> backendTestW[[backendTestIjk]]^2, "Reads" -> {backendTestRead["backendTestW"]}|>]},
      #[[-3]]& /@ {Assign[statement], AddAssign[statement], DeclareAssignPlain[statement], DeclareAssign[statement]}
    ],
    {"Power(backendTestW,2)", "Power(backendTestW,2)", "Power(backendTestW,2)", "Power(backendTestW,2)"},
    TestID -> "Formatter-WritesAReadByItsBareName"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a component that was bound without a point index is its bare name already *)
    RHSText[Join[backendTestStatement["Temp", "Temp"], <|"RHS" -> backendTestW backendTestWide, "Reads" -> {<|"Name" -> "backendTestW", "Expr" -> backendTestW, "Local" -> backendTestW|>}|>]],
    "backendTestW*backendTestWide",
    TestID -> "RHSText-NoPointIndex-IsCText"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what is written bare is the "Expr" of a component of "Reads" and nothing else: a component the right-hand *)
    (* side does not read, and one whose "Expr" is at another index, leave the text CText gives *)
    {
      RHSText[Join[backendTestStatement["Temp", "Temp"], <|"RHS" -> backendTestValueRHS, "Reads" -> {backendTestRead["backendTestOther"]}|>]] === CText[backendTestValueRHS],
      RHSText[Join[backendTestStatement["Temp", "Temp"], <|"RHS" -> backendTestValueRHS, "Reads" -> {Append[backendTestRead["backendTestW"], "Expr" -> backendTestW[[otherIjk]]]}|>]] === CText[backendTestValueRHS]
    },
    {True, True},
    TestID -> "RHSText-WritesOnlyTheExprOfARead"
  ]
];

ResetContext[];

(* ========================================= *)
(* Test: the defaults, and the registry *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* the defaults are keyed by kind, mode and storage, and All stands for any storage *)
    $BackendDefaults,
    <|"Store" -> <|"Out" -> <|All -> Assign|>, "AddTo" -> <|All -> AddAssign|>, "Begin" -> <|"Temp" -> DeclareAssignPlain|>, "Temp" -> <|All -> DeclareAssignPlain|>|>|>,
    TestID -> "BackendDefaults-StoreModes"
  ]
];

DefineBackend["backendTestPlain", <||>];

AppendTo[$AllTests,
  VerificationTest[
    (* a backend that states nothing is the defaults under its name *)
    ResolveBackend["backendTestPlain"],
    Append[$BackendDefaults, "Name" -> "backendTestPlain"],
    TestID -> "ResolveBackend-NothingStated-IsTheDefaults"
  ]
];

(* The table codes/CarpetXGPU.wl states *)
DefineBackend["backendTestBase", <|"Store" -> <|"Temp" -> <|All -> DeclareAssign|>|>|>];

AppendTo[$AllTests,
  VerificationTest[
    (* stating one mode leaves the other modes of the defaults in place *)
    ResolveBackend["backendTestBase"],
    <|
      "Store" -> <|"Out" -> <|All -> Assign|>, "AddTo" -> <|All -> AddAssign|>, "Begin" -> <|"Temp" -> DeclareAssignPlain|>, "Temp" -> <|All -> DeclareAssign|>|>,
      "Name" -> "backendTestBase"
    |>,
    TestID -> "ResolveBackend-OneModeStated-KeepsTheRest"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* registering has no effect but on the registry: a name registered again replaces the earlier table *)
    DefineBackend["backendTestTwice", <|"Store" -> <|"Out" -> <|All -> AddAssign|>|>|>];
    DefineBackend["backendTestTwice", <|"Store" -> <|"AddTo" -> <|All -> Assign|>|>|>];
    ResolveBackend["backendTestTwice"]["Store"],
    <|"Out" -> <|All -> Assign|>, "AddTo" -> <|All -> Assign|>, "Begin" -> <|"Temp" -> DeclareAssignPlain|>, "Temp" -> <|All -> DeclareAssignPlain|>|>,
    TestID -> "DefineBackend-RegisteredAgain-Replaces"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a name that is not registered, and that codes/ has no file for, stops *)
    Catch[
      ResolveBackend["backendTestNotRegistered"];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ResolveBackend::EUnknown},
    TestID -> "ResolveBackend-NotRegistered-Stops"
  ]
];

(* ========================================= *)
(* Test: a name that is not registered is read from its file *)
(* ========================================= *)

(*
  backendTestWithCodes - evaluates body with a directory of its own in the
  place of codes/, holding the files given as name -> text. Where the
  backends of Generato are is private to Backend.wl, so that is where the
  directory is put.
*)
SetAttributes[backendTestWithCodes, HoldRest];

backendTestWithCodes[files_Association, body_] :=
  Module[{directory = CreateDirectory[]},
    KeyValueMap[Export[FileNameJoin[{directory, #1 <> ".wl"}], #2, "Text"]&, files];
    WithCleanup[
      Block[{Generato`Backend`Private`$CodesDirectory = directory}, body]
      ,
      DeleteDirectory[directory, DeleteContents -> True]
    ]
  ];

AppendTo[$AllTests,
  VerificationTest[
    (* the backends of Generato are the files of codes/, beside src/ *)
    Generato`Backend`Private`$CodesDirectory,
    FileNameJoin[{Environment["GENERATO"], "codes"}],
    SameTest -> (AbsoluteFileName[#1] === AbsoluteFileName[#2]&),
    TestID -> "ResolveBackend-CodesDirectory"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the file of the name is read, and the table it registers is resolved like any other; *)
    (* a backend that extends one not registered has its file read the same way *)
    backendTestWithCodes[
      <|
        "backendTestFromFile" -> "DefineBackend[\"backendTestFromFile\", <|\"Store\" -> <|\"Temp\" -> <|All -> DeclareAssign|>|>|>];",
        "backendTestFromFileBase" -> "DefineBackend[\"backendTestFromFileBase\", <|\"Store\" -> <|\"Out\" -> <|All -> AddAssign|>|>|>];"
      |>,
      DefineBackend["backendTestExtendsFile", <|"Extends" -> "backendTestFromFileBase"|>];
      {
        ResolveBackend["backendTestFromFile"],
        ResolveBackend["backendTestExtendsFile"]["Store", "Out"]
      }
    ],
    {
      <|
        "Store" -> <|"Out" -> <|All -> Assign|>, "AddTo" -> <|All -> AddAssign|>, "Begin" -> <|"Temp" -> DeclareAssignPlain|>, "Temp" -> <|All -> DeclareAssign|>|>,
        "Name" -> "backendTestFromFile"
      |>,
      <|All -> AddAssign|>
    },
    TestID -> "ResolveBackend-NotRegistered-ReadsItsFile"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a name that is registered is not read from a file: what a script registers is found first *)
    backendTestWithCodes[
      <|"backendTestPlain" -> "backendTestFileWasRead = True;"|>,
      backendTestFileWasRead = False;
      {ResolveBackend["backendTestPlain"]["Name"], backendTestFileWasRead}
    ],
    {"backendTestPlain", False},
    TestID -> "ResolveBackend-Registered-ReadsNoFile"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a file that does not register the name it has stops *)
    backendTestWithCodes[
      <|"backendTestMisnamed" -> "DefineBackend[\"backendTestAnotherName\", <||>];"|>,
      Catch[ResolveBackend["backendTestMisnamed"]; "NoThrow", GeneratoFailure]
    ],
    $Failed,
    {ResolveBackend::EFile},
    TestID -> "ResolveBackend-FileRegistersAnotherName-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a file of codes/ is read when its name is resolved, and by nothing else: a script that reads one itself, *)
    (* as the last line of a script once did, is stopped by the DefineBackend call of the file, whether the *)
    (* name is registered yet or not. Import lets the stop pass, and what is registered stays as it was *)
    Module[{file = FileNameJoin[{Environment["GENERATO"], "codes", "CarpetXGPU.wl"}], imported, table},
      imported = Catch[Import[file]; "NoThrow", GeneratoFailure];
      table = ResolveBackend["CarpetXGPU"];
      {
        imported,
        Catch[Get[file]; "NoThrow", GeneratoFailure],
        ResolveBackend["CarpetXGPU"] === table
      }
    ],
    {$Failed, $Failed, True},
    {DefineBackend::EImport, DefineBackend::EImport},
    TestID -> "DefineBackend-BackendFileReadByAScript-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the message names the file and the backend, and says what to write in place of the Import *)
    StringTemplate[DefineBackend::EImport]["CarpetXGPU.wl", "CarpetXGPU"],
    "The script read the backend file codes/CarpetXGPU.wl of Generato. The Import of a backend file was removed. " <>
    "Name the backend in Generate[\"CarpetXGPU\", file, program], which reads the file. See README, \"Porting a script\".",
    TestID -> "DefineBackend-BackendFileReadByAScript-MessageIsAPortingPointer"
  ]
];

(* ========================================= *)
(* Test: a variant states only what differs (probe 1, at unit level) *)
(* ========================================= *)

(* It differs from the backend it extends in one formatter: how a tile-stored component is assigned *)
backendTestTileAssign = backendTestMark["tile"];

DefineBackend["backendTestVariant", <|
  "Extends" -> "backendTestBase",
  "Store" -> <|"Out" -> <|"Tile" -> backendTestTileAssign|>|>
|>];

AppendTo[$AllTests,
  VerificationTest[
    (* the merge goes down to the storage: the one key is added, and every key of the base stands *)
    ResolveBackend["backendTestVariant"],
    <|
      "Store" -> <|
        "Out" -> <|All -> Assign, "Tile" -> backendTestTileAssign|>,
        "AddTo" -> <|All -> AddAssign|>,
        "Begin" -> <|"Temp" -> DeclareAssignPlain|>,
        "Temp" -> <|All -> DeclareAssign|>
      |>,
      "Name" -> "backendTestVariant"
    |>,
    TestID -> "ResolveBackend-Variant-MergedToTheStorage"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the variant prints as its base does, except where its one formatter applies *)
    With[
      {
        statements = {
          "/* a line */",
          backendTestStatement["Temp", "Temp"],
          backendTestStatement["Out", "Grid"],
          backendTestStatement["Out", "Tile"],
          backendTestStatement["AddTo", "Tile"]
        }
      },
      {
        Render[ResolveBackend["backendTestVariant"], Delete[statements, 4]] === Render[ResolveBackend["backendTestBase"], Delete[statements, 4]],
        Render[ResolveBackend["backendTestVariant"], statements[[{4}]]],
        Render[ResolveBackend["backendTestBase"], statements[[{4}]]]
      }
    ],
    {
      True,
      {"tile backendTestV1"},
      {"backendTestV1[backendTestIjk]", "=", "backendTestA*backendTestB + backendTestD", ";", ""}
    },
    TestID -> "ResolveBackend-Variant-DiffersInItsOneFormatter"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a variant of a variant builds on both *)
    DefineBackend["backendTestVariant2", <|"Extends" -> "backendTestVariant", "Store" -> <|"Temp" -> <|All -> DeclareAssignPlain|>|>|>];
    ResolveBackend["backendTestVariant2"],
    <|
      "Store" -> <|
        "Out" -> <|All -> Assign, "Tile" -> backendTestTileAssign|>,
        "AddTo" -> <|All -> AddAssign|>,
        "Begin" -> <|"Temp" -> DeclareAssignPlain|>,
        "Temp" -> <|All -> DeclareAssignPlain|>
      |>,
      "Name" -> "backendTestVariant2"
    |>,
    TestID -> "ResolveBackend-VariantOfAVariant"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the backend a variant extends must be registered *)
    DefineBackend["backendTestOrphan", <|"Extends" -> "backendTestNotRegistered"|>];
    Catch[
      ResolveBackend["backendTestOrphan"];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {ResolveBackend::EUnknown},
    TestID -> "ResolveBackend-ExtendsNotRegistered-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a backend that extends itself, through another or not, stops *)
    DefineBackend["backendTestLoopA", <|"Extends" -> "backendTestLoopB"|>];
    DefineBackend["backendTestLoopB", <|"Extends" -> "backendTestLoopA"|>];
    DefineBackend["backendTestLoopC", <|"Extends" -> "backendTestLoopC"|>];
    {
      Catch[ResolveBackend["backendTestLoopA"]; "NoThrow", GeneratoFailure],
      Catch[ResolveBackend["backendTestLoopC"]; "NoThrow", GeneratoFailure]
    },
    {$Failed, $Failed},
    {ResolveBackend::ECycle, ResolveBackend::ECycle},
    TestID -> "ResolveBackend-ExtendsItself-Stops"
  ]
];

(* ========================================= *)
(* Test: Render *)
(* ========================================= *)

backendTestTable = <|
  "Name" -> "backendTestLiteral",
  "Store" -> <|
    "Out" -> <|All -> backendTestMark["any"], "Tile" -> backendTestMark["tile"]|>,
    "Temp" -> <|"Temp" -> backendTestMark["temp"]|>
  |>
|>;

AppendTo[$AllTests,
  VerificationTest[
    (* a string is a line and passes through; a record gives the lines of its formatter; the order is kept *)
    Render[
      ResolveBackend["backendTestBase"],
      {"{", backendTestStatement["Temp", "Temp"], "", backendTestStatement["AddTo", "Grid"], "}"}
    ],
    {
      "{",
      "const vreal", "backendTestV1", "=", "backendTestA*backendTestB + backendTestD", ";", "",
      "",
      "backendTestV1[backendTestIjk]", "+=", "backendTestA*backendTestB + backendTestD", ";", "",
      "}"
    },
    TestID -> "Render-StringsPassAndRecordsAreFormatted"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    Render[backendTestTable, {}],
    {},
    TestID -> "Render-NoStatements"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the modes a table accepts for a kind are its keys there; a kind it lacks has none *)
    {AcceptedModes[backendTestTable, "Store"], AcceptedModes[backendTestTable, "Load"]},
    {{"Out", "Temp"}, {}},
    TestID -> "AcceptedModes-AreTheKeysOfTheKind"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the formatter for a storage is the one at its key, or the one for any storage; *)
    (* where there is none, what is returned says which storages the mode has, and stops nothing *)
    {
      FindFormatter[backendTestTable, "Store", "Out", "Tile"] === backendTestTable["Store", "Out", "Tile"],
      FindFormatter[backendTestTable, "Store", "Out", "Grid"] === backendTestTable["Store", "Out", All],
      FindFormatter[backendTestTable, "Store", "Temp", "Grid"],
      FindFormatter[backendTestTable, "Store", "AddTo", "Grid"],
      FindFormatter[backendTestTable, "Load", "In", "Grid"]
    },
    {True, True, Missing["NoFormatter", {"Temp"}], Missing["NoFormatter", {}], Missing["NoFormatter", {}]},
    TestID -> "FindFormatter-StorageThenAnyThenMissing"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the formatter is the one for the storage of the variable, and the one for any storage otherwise *)
    Render[
      backendTestTable,
      {backendTestStatement["Out", "Tile"], backendTestStatement["Out", "Grid"], backendTestStatement["Out", "Temp"], backendTestStatement["Temp", "Temp"]}
    ],
    {"tile backendTestV1", "any backendTestV1", "any backendTestV1", "temp backendTestV1"},
    TestID -> "Render-LooksUpKindModeAndStorage"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a mode the table lacks, and a storage a mode lacks, have no formatter *)
    {
      Catch[Render[backendTestTable, {backendTestStatement["AddTo", "Grid"]}]; "NoThrow", GeneratoFailure],
      Catch[Render[backendTestTable, {backendTestStatement["Temp", "Grid"]}]; "NoThrow", GeneratoFailure]
    },
    {$Failed, $Failed},
    {Render::EStorage, Render::EStorage},
    TestID -> "Render-NoFormatterForModeOrStorage-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* neither has a kind the table lacks *)
    Catch[
      Render[backendTestTable, {ReplacePart[backendTestStatement["Out", "Grid"], "Kind" -> "Load"]}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {Render::EStorage},
    TestID -> "Render-NoFormatterForKind-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what a formatter returns must be lines: a name that is no formatter gives none *)
    Catch[
      Render[
        <|"Name" -> "backendTestLiteral", "Store" -> <|"Out" -> <|All -> backendTestNotAFormatter|>|>|>,
        {"/* a line */", backendTestStatement["Out", "Grid"]}
      ];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {Render::ELines},
    TestID -> "Render-FormatterReturnsNoLines-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a statement is a string or a record *)
    Catch[
      Render[backendTestTable, {"/* a line */", backendTestNotAStatement[1]}];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {Render::EStatement},
    TestID -> "Render-NotAStatement-Stops"
  ]
];

(* ========================================= *)
(* Setup: load statements written out by hand *)
(* ========================================= *)

(*
  The records binding would write, with the fields a load formatter reads:
  a scalar, a symmetric matrix on spacetime indices with its six components,
  the first derivative of the matrix, the second derivative of the scalar,
  the time derivative of the matrix and the dissipation of the matrix.
*)
backendTestScalar =
  <|
    "Head" -> backendTestW, "Name" -> "backendTestW", "Slots" -> {}, "Spatial" -> {},
    "Relation" -> None, "Base" -> None, "Storage" -> "Grid",
    "Components" -> {<|"Indices" -> {}, "Slot" -> 0, "Name" -> "backendTestW"|>}
  |>;

backendTestMatrix =
  <|
    "Head" -> backendTestG, "Name" -> "backendTestG", "Slots" -> {-a, -b}, "Spatial" -> {False, False},
    "Relation" -> None, "Base" -> None, "Storage" -> "Grid",
    "Components" ->
      MapIndexed[
        <|"Indices" -> #1, "Slot" -> First[#2] - 1, "Name" -> "backendTestG" <> StringJoin[ToString /@ #1]|>&,
        {{1, 1}, {1, 2}, {1, 3}, {2, 2}, {2, 3}, {3, 3}}
      ]
  |>;

backendTestDMatrix =
  <|
    "Head" -> backendTestDG, "Name" -> "backendTestDG", "Slots" -> {-k, -a, -b}, "Spatial" -> {True, False, False},
    "Relation" -> "DerivativeOf", "Base" -> backendTestG, "Order" -> 1, "Storage" -> "Temp"
  |>;

backendTestDDScalar =
  <|
    "Head" -> backendTestDDW, "Name" -> "backendTestDDW", "Slots" -> {-i, -j}, "Spatial" -> {True, True},
    "Relation" -> "DerivativeOf", "Base" -> backendTestW, "Order" -> 2, "Storage" -> "Temp"
  |>;

backendTestDtMatrix =
  <|
    "Head" -> backendTestDtG, "Name" -> "backendTestDtG", "Slots" -> {-a, -b}, "Spatial" -> {False, False},
    "Relation" -> "TimeDerivativeOf", "Base" -> backendTestG, "Order" -> 0, "Storage" -> "Grid"
  |>;

backendTestDissMatrix =
  <|
    "Head" -> backendTestDissG, "Name" -> "backendTestDissG", "Slots" -> {-a, -b}, "Spatial" -> {False, False},
    "Relation" -> "DissipationOf", "Base" -> backendTestG, "Order" -> 0, "Storage" -> "Temp"
  |>;

(* One component of each: G_23 is the fifth of six, and d_2 G_13 is component 2 of G in direction 1. *)
(* A component of a variable that declares a relation keeps its split, as binding writes it *)
backendTestScalarComponent = First[backendTestScalar["Components"]];

backendTestMatrixComponent = backendTestMatrix["Components"][[5]];

backendTestDMatrixComponent = <|"Indices" -> {2, 1, 3}, "Slot" -> 8, "Name" -> "backendTestDG213", "Directions" -> {2}, "DirectionSlot" -> 1, "BaseSlot" -> 2|>;

backendTestDDScalarComponent = <|"Indices" -> {1, 2}, "Slot" -> 1, "Name" -> "backendTestDDW12", "Directions" -> {1, 2}, "DirectionSlot" -> 1, "BaseSlot" -> 0|>;

backendTestDtMatrixComponent = <|"Indices" -> {2, 3}, "Slot" -> 4, "Name" -> "backendTestDtG23", "Directions" -> {}, "DirectionSlot" -> 0, "BaseSlot" -> 4|>;

(* The dissipation of G_13: it is of component 2 of G, which its "BaseSlot" says *)
backendTestDissMatrixComponent = <|"Indices" -> {1, 3}, "Slot" -> 2, "Name" -> "backendTestDissG13", "Directions" -> {}, "DirectionSlot" -> 0, "BaseSlot" -> 2|>;

backendTestLoad[mode_String, storage_String, variable_Association, component_Association, base_] :=
  <|
    "Kind" -> "Load",
    "Mode" -> mode,
    "Variable" -> ReplacePart[variable, "Storage" -> storage],
    "Component" -> component,
    "Base" -> base,
    "Config" -> <|"Project" -> "backendTestProject"|>
  |>;

(* ========================================= *)
(* Test: Requires *)
(* ========================================= *)

(* A formatter that says it was called *)
backendTestCalled = {};

backendTestRecording = Function[statement, AppendTo[backendTestCalled, statement["Component", "Name"]]; {"recorded " <> statement["Component", "Name"]}];

backendTestRequiring = <|
  "Name" -> "backendTestLiteral",
  "Load" -> <|
    "Derivs" -> <|"Temp" -> Requires["DerivativeOf", backendTestRecording]|>,
    "Out" -> <|"Grid" -> Requires["TimeDerivativeOf", backendTestRecording]|>
  |>
|>;

AppendTo[$AllTests,
  VerificationTest[
    (* the mark is inert: it is the value at the key, and a table states which of its loads read a relation *)
    {
      Requires["DerivativeOf", backendTestRecording],
      Cases[backendTestRequiring["Load"], Requires[relation_, _] :> relation, {2}]
    },
    {Requires["DerivativeOf", backendTestRecording], {"DerivativeOf", "TimeDerivativeOf"}},
    TestID -> "Requires-IsAMarkInTheTable"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a statement whose variable declares the relation is handed to the marked formatter *)
    backendTestCalled = {};
    {
      Render[
        backendTestRequiring,
        {
          backendTestLoad["Derivs", "Temp", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix],
          backendTestLoad["Out", "Grid", backendTestDtMatrix, backendTestDtMatrixComponent, backendTestMatrix]
        }
      ],
      backendTestCalled
    },
    {{"recorded backendTestDG213", "recorded backendTestDtG23"}, {"backendTestDG213", "backendTestDtG23"}},
    TestID -> "Requires-RelationDeclared-Formats"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* one whose variable does not declare it stops the run, and the formatter is handed nothing: *)
    (* a variable with no relation, and one with the other relation *)
    backendTestCalled = {};
    {
      Catch[
        Render[backendTestRequiring, {backendTestLoad["Derivs", "Temp", backendTestMatrix, backendTestMatrixComponent, None]}];
        "NoThrow",
        GeneratoFailure
      ],
      Catch[
        Render[backendTestRequiring, {backendTestLoad["Out", "Grid", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix]}];
        "NoThrow",
        GeneratoFailure
      ],
      backendTestCalled
    },
    {$Failed, $Failed, {}},
    {Render::ERelation, Render::ERelation},
    TestID -> "Requires-RelationMissing-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a statement without the record of the variable its relation names stops at a marked formatter, *)
    (* which is handed nothing; a formatter that is not marked renders the same statement *)
    backendTestCalled = {};
    {
      Catch[
        Render[backendTestRequiring, {backendTestLoad["Derivs", "Temp", backendTestDMatrix, backendTestDMatrixComponent, None]}];
        "NoThrow",
        GeneratoFailure
      ],
      Catch[
        Render[backendTestRequiring, {backendTestLoad["Out", "Grid", backendTestDtMatrix, backendTestDtMatrixComponent, None]}];
        "NoThrow",
        GeneratoFailure
      ],
      backendTestCalled,
      Render[
        <|"Name" -> "backendTestLiteral", "Load" -> <|"Derivs" -> <|"Temp" -> backendTestMark["free"]|>|>|>,
        {backendTestLoad["Derivs", "Temp", backendTestDMatrix, backendTestDMatrixComponent, None]}
      ]
    },
    {$Failed, $Failed, {}, {"free backendTestDG213"}},
    {Render::EBase, Render::EBase},
    TestID -> "Requires-BaseNotBound-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* only a marked formatter is handed "Base": one that is not marked gets the statement without the key, *)
    (* whether the record is there or not, and with every other key as it was *)
    Module[{handed = {}, keep, statement},
      keep = Function[given, AppendTo[handed, given]; {"kept"}];
      statement = backendTestLoad["Derivs", "Temp", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix];
      Render[
        <|"Name" -> "backendTestLiteral", "Load" -> <|"Derivs" -> <|"Temp" -> Requires["DerivativeOf", keep]|>|>|>,
        {statement}
      ];
      Render[
        <|"Name" -> "backendTestLiteral", "Load" -> <|"Derivs" -> <|"Temp" -> keep|>|>|>,
        {statement, ReplacePart[statement, "Base" -> None]}
      ];
      {handed[[1]] === statement, handed[[2]] === KeyDrop[statement, "Base"], handed[[3]] === KeyDrop[statement, "Base"]}
    ],
    {True, True, True},
    TestID -> "Requires-OnlyAMarkedFormatterIsHandedTheBase"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the mark is merged like any formatter, and a variant that replaces the leaf drops the requirement where it says so *)
    DefineBackend["backendTestRequires", KeyDrop[backendTestRequiring, "Name"]];
    DefineBackend["backendTestRequiresNot", <|"Extends" -> "backendTestRequires", "Load" -> <|"Derivs" -> <|"Temp" -> backendTestMark["free"]|>|>|>];
    {
      ResolveBackend["backendTestRequires"]["Load"] === backendTestRequiring["Load"],
      ResolveBackend["backendTestRequiresNot"]["Load"],
      Render[
        ResolveBackend["backendTestRequiresNot"],
        {backendTestLoad["Derivs", "Temp", backendTestMatrix, backendTestMatrixComponent, None]}
      ]
    },
    {
      True,
      <|
        "Derivs" -> <|"Temp" -> backendTestMark["free"]|>,
        "Out" -> <|"Grid" -> Requires["TimeDerivativeOf", backendTestRecording]|>
      |>,
      {"free backendTestG23"}
    },
    TestID -> "Requires-MergedAndReplacedLikeAFormatter"
  ]
];

(* ========================================= *)
(* Test: LoadsValue, Barrier and Declares, the marks of a load, and LoadEffect *)
(* ========================================= *)

(*
  A table whose loads are marked each way, at modes named for what the mark
  says: one that loads a value, one that ends with a barrier, one that
  declares a temporary and assigns nothing, one without a mark, and one
  that loads a value of any storage. Its one store is marked too, which
  says nothing: a mark is of a load.
*)
backendTestMarked = <|
  "Name" -> "backendTestLiteral",
  "Load" -> <|
    "LoadsTheValue" -> <|"GridValue" -> LoadsValue[backendTestMark["value"]], "Grid" -> backendTestMark["pointer"]|>,
    "EndsWithABarrier" -> <|"GridValue" -> Barrier[backendTestMark["barrier"]]|>,
    "DeclaresOnly" -> <|"Temp" -> Declares[backendTestMark["declare"]]|>,
    "NoMark" -> <|"GridValue" -> backendTestMark["plain"]|>,
    "LoadsTheValueOfAny" -> <|All -> LoadsValue[backendTestMark["any"]]|>
  |>,
  "Store" -> <|"MarkedStore" -> <|"GridValue" -> LoadsValue[backendTestMark["store"]]|>|>
|>;

AppendTo[$AllTests,
  VerificationTest[
    (* given the mark of a row, LoadEffect says what the load does: a row without a mark does nothing to a value *)
    <|
      "LoadsValue" -> LoadEffect[backendTestMarked, "LoadsTheValue", "GridValue"],
      "Barrier" -> LoadEffect[backendTestMarked, "EndsWithABarrier", "GridValue"],
      "Declares" -> LoadEffect[backendTestMarked, "DeclaresOnly", "Temp"],
      "no mark" -> LoadEffect[backendTestMarked, "NoMark", "GridValue"]
    |>,
    <|"LoadsValue" -> "Value", "Barrier" -> "Barrier", "Declares" -> "Declaration", "no mark" -> None|>,
    TestID -> "LoadEffect-GivenTheMarkOfARow-SaysWhatTheLoadDoes"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the mark is of one row, found as a formatter is: at the storage, or at All where the storage has no key. *)
    (* Where the table has no load there is nothing a load does, and a mark on a store is not asked for *)
    <|
      "the same mode, a storage whose row has no mark" -> LoadEffect[backendTestMarked, "LoadsTheValue", "Grid"],
      "a storage without a key, where All is marked" -> LoadEffect[backendTestMarked, "LoadsTheValueOfAny", "TileValue"],
      "a storage the mode has no row for" -> LoadEffect[backendTestMarked, "EndsWithABarrier", "Grid"],
      "a mode the table lacks" -> LoadEffect[backendTestMarked, "NoSuchMode", "GridValue"],
      "the mode of a marked store" -> LoadEffect[backendTestMarked, "MarkedStore", "GridValue"],
      "a table without loads" -> LoadEffect[Append[$BackendDefaults, "Name" -> "backendTestLiteral"], "Out", "Grid"]
    |>,
    <|
      "the same mode, a storage whose row has no mark" -> None,
      "a storage without a key, where All is marked" -> "Value",
      "a storage the mode has no row for" -> None,
      "a mode the table lacks" -> None,
      "the mode of a marked store" -> None,
      "a table without loads" -> None
    |>,
    TestID -> "LoadEffect-GivenARowWithoutTheMark-IsNone"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a mark is inert and merged like any formatter: a backend that extends another inherits the marked row, *)
    (* and one that states a formatter of its own for the row and leaves the mark out has a load that does nothing *)
    DefineBackend["backendTestMarks", KeyDrop[backendTestMarked, "Name"]];
    DefineBackend["backendTestMarksOwnRow", <|
      "Extends" -> "backendTestMarks",
      "Load" -> <|"LoadsTheValue" -> <|"GridValue" -> backendTestMark["own"]|>|>
    |>];
    <|
      "the mark as a value" -> (LoadsValue[backendTestMarkedFormatter] === LoadsValue[backendTestMarkedFormatter] && Head[Barrier[backendTestMarkedFormatter]] === Barrier),
      "the row as registered" -> LoadEffect[ResolveBackend["backendTestMarks"], "LoadsTheValue", "GridValue"],
      "the row an extending backend restates without the mark" -> LoadEffect[ResolveBackend["backendTestMarksOwnRow"], "LoadsTheValue", "GridValue"],
      "a row it inherits" -> LoadEffect[ResolveBackend["backendTestMarksOwnRow"], "EndsWithABarrier", "GridValue"]
    |>,
    <|
      "the mark as a value" -> True,
      "the row as registered" -> "Value",
      "the row an extending backend restates without the mark" -> None,
      "a row it inherits" -> "Barrier"
    |>,
    TestID -> "LoadEffect-GivenAnExtendingBackend-TheMarkIsMergedWithItsRow"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a marked load is rendered by its formatter, as one without a mark is: it gives the lines of the formatter, *)
    (* which is handed the statement without "Base", and the mark asks nothing of the variable *)
    Module[{handed = {}, keep, loadsTheValue, endsWithABarrier, declaresOnly, table},
      keep = Function[given, AppendTo[handed, given]; {"kept " <> given["Mode"] <> " " <> given["Component", "Name"]}];
      loadsTheValue = backendTestLoad["LoadsTheValue", "GridValue", backendTestMatrix, backendTestMatrixComponent, backendTestMatrix];
      endsWithABarrier = backendTestLoad["EndsWithABarrier", "GridValue", backendTestMatrix, backendTestMatrixComponent, None];
      declaresOnly = backendTestLoad["DeclaresOnly", "GridValue", backendTestMatrix, backendTestMatrixComponent, None];
      table = <|
        "Name" -> "backendTestLiteral",
        "Load" -> <|
          "LoadsTheValue" -> <|"GridValue" -> LoadsValue[keep]|>,
          "EndsWithABarrier" -> <|"GridValue" -> Barrier[keep]|>,
          "DeclaresOnly" -> <|"GridValue" -> Declares[keep]|>
        |>
      |>;
      <|
        "lines" -> Render[table, {loadsTheValue, endsWithABarrier, declaresOnly}],
        "handed without Base" -> (handed === {KeyDrop[loadsTheValue, "Base"], KeyDrop[endsWithABarrier, "Base"], KeyDrop[declaresOnly, "Base"]}),
        "problems" -> {
          FormatterProblem[table, "Load", "LoadsTheValue", loadsTheValue["Variable"], None],
          FormatterProblem[table, "Load", "EndsWithABarrier", endsWithABarrier["Variable"], None],
          FormatterProblem[table, "Load", "DeclaresOnly", declaresOnly["Variable"], None]
        }
      |>
    ],
    <|
      "lines" -> {"kept LoadsTheValue backendTestG23", "kept EndsWithABarrier backendTestG23", "kept DeclaresOnly backendTestG23"},
      "handed without Base" -> True,
      "problems" -> {None, None, None}
    |>,
    TestID -> "Render-GivenAMarkedLoad-AppliesItsFormatterWithoutBase"
  ]
];

(* ========================================= *)
(* Test: the formatters of the backends in codes/, each on a literal statement *)
(* ========================================= *)

(*
  A backend file is one DefineBackend call, and ResolveBackend reads it when
  its name is first asked for: nothing here loads CarpetXGPU, CarpetXGPUBlocks,
  AMReX or Nmesh.
*)

(* The loads of CarpetXGPU, which CarpetXGPUBlocks extends: a mode, and under it its storages *)
backendTestCarpetXGPULoadKeys =
  <|"In" -> {"Grid", "Tile", "GridValue", "TileValue"}, "Out" -> {"Grid", "Tile"}, "Pointer" -> {"GridValue", "TileValue"}, "Derivs" -> {"Temp"}, "Temp" -> {"Temp"}|>;

(* What each load of a backend does to a value at the point, for the loads that do anything: {mode, storage} -> effect *)
backendTestLoadEffects[name_String] :=
  With[{table = ResolveBackend[name]},
    DeleteCases[
      Association[
        Catenate[
          KeyValueMap[
            Function[{mode, storages}, ({mode, #} -> LoadEffect[table, mode, #])& /@ Keys[storages]],
            table["Load"]
          ]
        ]
      ],
      None
    ]
  ];

AppendTo[$AllTests,
  VerificationTest[
    With[{table = ResolveBackend["CarpetXGPUBlocks"]},
      ValueLoadRole[table, #, "GridValue"]& /@ {"In", "InAgain", "Again", "Second", "Unknown"}
    ],
    {None, "Mutable", "Reload", None, None},
    TestID -> "ValueLoadRole-OnlyMutableDeclarationsAndReloadsHaveRoles"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the keys of a table are the loads the backend accepts: a mode, and under it a storage *)
    (* CarpetXGPUBlocks has every load of CarpetXGPU, and six of its own *)
    Map[Keys, ResolveBackend[#]["Load"]]& /@ {"CarpetXGPU", "CarpetXGPUBlocks", "AMReX", "Nmesh"},
    {
      backendTestCarpetXGPULoadKeys,
      Join[
        backendTestCarpetXGPULoadKeys,
        <|
          "First" -> {"GridValue"}, "Second" -> {"GridValue"}, "Stencil" -> {"Temp"}, "Dissipation" -> {"Temp"},
          "InAgain" -> {"GridValue"}, "Again" -> {"GridValue"}
        |>
      ],
      <|"In" -> {"Grid"}, "Out" -> {"Grid"}|>,
      <|"In" -> {"Grid"}, "Out" -> {"Grid"}, "MoreInOut" -> {"Grid"}, "Temp" -> {"Temp"}|>
    },
    TestID -> "Backends-LoadKeys"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the loads that bring a value into scope, the one that ends with a barrier and the ones that declare a *)
    (* temporary and assign nothing say so where they are registered: the value loads and the declaration of *)
    (* CarpetXGPU, which CarpetXGPUBlocks inherits with their mark, three of its own, and the declaration of Nmesh *)
    AssociationMap[backendTestLoadEffects, {"CarpetXGPU", "CarpetXGPUBlocks", "AMReX", "Nmesh"}],
    <|
      "CarpetXGPU" -> <|{"In", "GridValue"} -> "Value", {"In", "TileValue"} -> "Value", {"Temp", "Temp"} -> "Declaration"|>,
      "CarpetXGPUBlocks" -> <|
        {"In", "GridValue"} -> "Value", {"In", "TileValue"} -> "Value", {"Temp", "Temp"} -> "Declaration",
        {"Second", "GridValue"} -> "Barrier",
        {"InAgain", "GridValue"} -> "Value",
        {"Again", "GridValue"} -> "Value"
      |>,
      "AMReX" -> <||>,
      "Nmesh" -> <|{"Temp", "Temp"} -> "Declaration"|>
    |>,
    TestID -> "Backends-WhatALoadDoes"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the loads that read a relation say so where they are registered, and no other load does *)
    Map[
      Function[name, DeleteCases[Map[Cases[#, Requires[relation_, _] :> relation]&, ResolveBackend[name]["Load"]], {}]],
      {"CarpetXGPU", "CarpetXGPUBlocks", "AMReX", "Nmesh"}
    ],
    {
      <|"Derivs" -> {"DerivativeOf"}|>,
      <|"Derivs" -> {"DerivativeOf"}, "Stencil" -> {"DerivativeOf"}, "Dissipation" -> {"DissipationOf"}|>,
      <||>,
      <|"Out" -> {"TimeDerivativeOf"}|>
    },
    TestID -> "Backends-LoadsThatRequireARelation"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPUBlocks names the loads of a field by what each is for, and each name is a mode of its loads. *)
    (* No other backend takes what a field has from stencils, so none states "Field" *)
    With[{blocks = ResolveBackend["CarpetXGPUBlocks"]},
      <|
        "CarpetXGPUBlocks" -> blocks["Field"],
        "each mode it names is a load of the backend" -> SubsetQ[Keys[blocks["Load"]], {"First", "Second", "Stencil", "Dissipation"}],
        "the backends that state Field" -> Select[{"CarpetXGPU", "CarpetXGPUBlocks", "AMReX", "Nmesh"}, KeyExistsQ[ResolveBackend[#], "Field"]&]
      |>
    ],
    <|
      "CarpetXGPUBlocks" -> <|"Stencils" -> {"First", "Second"}, "Derivative" -> "Stencil", "Dissipation" -> "Dissipation"|>,
      "each mode it names is a load of the backend" -> True,
      "the backends that state Field" -> {"CarpetXGPUBlocks"}
    |>,
    TestID -> "Backends-TheLoadsOfAField"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the stores are the defaults, except that CarpetXGPU and AMReX declare a temporary const *)
    #["Store"]& /@ ResolveBackend /@ {"CarpetXGPU", "AMReX", "Nmesh"},
    {
      <|"Out" -> <|All -> Assign|>, "AddTo" -> <|All -> AddAssign|>, "Begin" -> <|"Temp" -> DeclareAssignPlain|>, "Temp" -> <|All -> DeclareAssign|>|>,
      <|"Out" -> <|All -> Assign|>, "AddTo" -> <|All -> AddAssign|>, "Begin" -> <|"Temp" -> DeclareAssignPlain|>, "Temp" -> <|All -> DeclareAssign|>|>,
      <|"Out" -> <|All -> Assign|>, "AddTo" -> <|All -> AddAssign|>, "Begin" -> <|"Temp" -> DeclareAssignPlain|>, "Temp" -> <|All -> DeclareAssignPlain|>|>
    },
    TestID -> "Backends-Stores"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the stores of CarpetXGPUBlocks are those of CarpetXGPU and one key: "Out" for a grid function *)
    With[{blocks = ResolveBackend["CarpetXGPUBlocks"]["Store"], base = ResolveBackend["CarpetXGPU"]["Store"]},
      <|
        "keys" -> Map[Keys, blocks],
        "every other formatter is the one of CarpetXGPU" -> (MapAt[KeyDrop["Grid"], blocks, Key["Out"]] === base),
        "the key is a formatter of its own" -> (blocks["Out", "Grid"] =!= base["Out", All])
      |>
    ],
    <|
      "keys" -> <|"Out" -> {All, "Grid"}, "AddTo" -> {All}, "Begin" -> {"Temp"}, "Temp" -> {All}|>,
      "every other formatter is the one of CarpetXGPU" -> True,
      "the key is a formatter of its own" -> True
    |>,
    TestID -> "CarpetXGPUBlocks-Stores"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPU: a grid function is read from gf_<variable> at the index of the layout rule, in and out alike; *)
    (* a scalar has no index *)
    Render[
      ResolveBackend["CarpetXGPU"],
      {
        backendTestLoad["In", "Grid", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["Out", "Grid", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["In", "Grid", backendTestScalar, backendTestScalarComponent, None]
      }
    ],
    {
      "const auto backendTestG23 = gf_backendTestG[4];",
      "const auto backendTestG23 = gf_backendTestG[4];",
      "const auto backendTestW = gf_backendTestW;"
    },
    TestID -> "CarpetXGPU-GridLoad"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPU: a tile is read from tl_<variable>; a derivative stored on a tile has the two indices of the rule *)
    Render[
      ResolveBackend["CarpetXGPU"],
      {
        backendTestLoad["In", "Tile", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["Out", "Tile", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["In", "Tile", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix]
      }
    ],
    {
      "const auto backendTestG23 = tl_backendTestG[4].ptr;",
      "const auto backendTestG23 = tl_backendTestG[4].ptr;",
      "const auto backendTestDG213 = tl_backendTestDG[2][1].ptr;"
    },
    TestID -> "CarpetXGPU-TileLoad"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPU: the pointer of a component of a value storage is copied under p_<name>, from gf_<variable> or *)
    (* tl_<variable> at the index of the layout rule, and its value is read through it at the index its "Expr" has *)
    Render[
      ResolveBackend["CarpetXGPU"],
      {
        backendTestLoad["Pointer", "GridValue", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["Pointer", "GridValue", backendTestScalar, backendTestScalarComponent, None],
        backendTestLoad["Pointer", "TileValue", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix],
        backendTestLoad["In", "GridValue", backendTestMatrix, Append[backendTestMatrixComponent, "Expr" -> backendTestG23[[ijk]]], None],
        backendTestLoad["In", "TileValue", backendTestDMatrix, Append[backendTestDMatrixComponent, "Expr" -> backendTestDG213[[ijk5]]], backendTestMatrix]
      }
    ],
    {
      "const auto p_backendTestG23 = gf_backendTestG[4];",
      "const auto p_backendTestW = gf_backendTestW;",
      "const auto p_backendTestDG213 = tl_backendTestDG[2][1].ptr;",
      "const auto backendTestG23 = p_backendTestG23[ijk];",
      "const auto backendTestDG213 = p_backendTestDG213[ijk5];"
    },
    TestID -> "CarpetXGPU-ValueLoads"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPU: a derivative that is not stored is computed from the component at its "BaseSlot"; *)
    (* its order is the "Order" of its variable, and the directions are the "Directions" of the component *)
    Render[
      ResolveBackend["CarpetXGPU"],
      {
        backendTestLoad["Derivs", "Temp", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix],
        backendTestLoad["Derivs", "Temp", backendTestDDScalar, backendTestDDScalarComponent, backendTestScalar]
      }
    ],
    {
      "const auto backendTestDG213 = calcderivs1_2(backendTestG13, p.i, p.j, p.k);",
      "const auto backendTestDDW12 = calcderivs2_12(backendTestW, p.i, p.j, p.k);"
    },
    TestID -> "CarpetXGPU-DerivLoad"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPU: a temporary is declared by its bare name *)
    Render[ResolveBackend["CarpetXGPU"], {backendTestLoad["Temp", "Temp", backendTestMatrix, backendTestMatrixComponent, None]}],
    {"auto backendTestG23;"},
    TestID -> "CarpetXGPU-Declare"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPUBlocks: the stencils of one component of a field at the point are the local st_<name>, taken *)
    (* from its pointer p_<name> at the point, with first derivatives only or with the second too *)
    Render[
      ResolveBackend["CarpetXGPUBlocks"],
      {
        backendTestLoad["First", "GridValue", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["Second", "GridValue", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["Second", "GridValue", backendTestScalar, backendTestScalarComponent, None]
      }
    ],
    {
      "const auto st_backendTestG23 = stencils.first(p_backendTestG23 + ijk);",
      "const auto st_backendTestG23 = stencils.second(p_backendTestG23 + ijk);",
      "const auto st_backendTestW = stencils.second(p_backendTestW + ijk);"
    },
    TestID -> "CarpetXGPUBlocks-Stencils"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPUBlocks: a derivative is a member of the stencils of the component at its "BaseSlot": one d per *)
    (* order of its variable, and the "Directions" of the component. d_2 G_13 is d2 of st_G13 *)
    Render[
      ResolveBackend["CarpetXGPUBlocks"],
      {
        backendTestLoad["Stencil", "Temp", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix],
        backendTestLoad["Stencil", "Temp", backendTestDDScalar, backendTestDDScalarComponent, backendTestScalar]
      }
    ],
    {
      "const auto backendTestDG213 = st_backendTestG13.d2;",
      "const auto backendTestDDW12 = st_backendTestW.dd12;"
    },
    TestID -> "CarpetXGPUBlocks-DerivativeFromStencils"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPUBlocks: the dissipation of a component is the member diss of the stencils of the component at *)
    (* its "BaseSlot". The dissipation of G_13 is diss of st_G13 *)
    Render[
      ResolveBackend["CarpetXGPUBlocks"],
      {backendTestLoad["Dissipation", "Temp", backendTestDissMatrix, backendTestDissMatrixComponent, backendTestMatrix]}
    ],
    {"const auto backendTestDissG13 = st_backendTestG13.diss;"},
    TestID -> "CarpetXGPUBlocks-DissipationFromStencils"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPUBlocks: the value of a component is read through its pointer at the index its "Expr" has. "In" *)
    (* is the load of CarpetXGPU and declares the local const, "InAgain" declares it so that it can be loaded *)
    (* again, and "Again" loads it again *)
    With[{valueComponent = Append[backendTestMatrixComponent, "Expr" -> backendTestG23[[ijk]]]},
      Render[
        ResolveBackend["CarpetXGPUBlocks"],
        {
          backendTestLoad["In", "GridValue", backendTestMatrix, valueComponent, None],
          backendTestLoad["InAgain", "GridValue", backendTestMatrix, valueComponent, None],
          backendTestLoad["Again", "GridValue", backendTestMatrix, valueComponent, None]
        }
      ]
    ],
    {
      "const auto backendTestG23 = p_backendTestG23[ijk];",
      "auto backendTestG23 = p_backendTestG23[ijk];",
      "backendTestG23 = p_backendTestG23[ijk];"
    },
    TestID -> "CarpetXGPUBlocks-ValueLoads"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPUBlocks: a store to a grid function is under `store`, and writes a value it reads by its bare *)
    (* name. A sum is declared with "Begin", by the type alone and not const, and "AddTo" adds to it; "Out" for *)
    (* a temporary is the assignment of the defaults *)
    With[{table = ResolveBackend["CarpetXGPUBlocks"]},
      <|
        "Out, to the grid" -> Render[table, {backendTestStatement["Out", "Grid"]}],
        "Out, to the grid, reading a value" ->
          Render[table, {Join[backendTestStatement["Out", "Grid"], <|"RHS" -> backendTestW[[backendTestIjk]]^2, "Reads" -> {backendTestRead["backendTestW"]}|>]}],
        "Begin" -> Render[table, {backendTestStatement["Begin", "Temp"]}],
        "AddTo" -> Render[table, {backendTestStatement["AddTo", "Temp"]}],
        "Out, to a temporary" -> Render[table, {backendTestStatement["Out", "Temp"]}]
      |>
    ],
    <|
      "Out, to the grid" -> {"if (store)", "backendTestV1[backendTestIjk]", "=", "backendTestA*backendTestB + backendTestD", ";", ""},
      "Out, to the grid, reading a value" -> {"if (store)", "backendTestV1[backendTestIjk]", "=", "Power(backendTestW,2)", ";", ""},
      "Begin" -> {"vreal", "backendTestV1[backendTestIjk]", "=", "backendTestA*backendTestB + backendTestD", ";", ""},
      "AddTo" -> {"backendTestV1[backendTestIjk]", "+=", "backendTestA*backendTestB + backendTestD", ";", ""},
      "Out, to a temporary" -> {"backendTestV1[backendTestIjk]", "=", "backendTestA*backendTestB + backendTestD", ";", ""}
    |>,
    TestID -> "CarpetXGPUBlocks-Stores-OnAStatement"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* AMReX: a variable is read from the array of its name, in and out alike *)
    Render[
      ResolveBackend["AMReX"],
      {
        backendTestLoad["In", "Grid", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["Out", "Grid", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["In", "Grid", backendTestScalar, backendTestScalarComponent, None]
      }
    ],
    {
      "auto &backendTestG23 = backendTestG[4];",
      "auto &backendTestG23 = backendTestG[4];",
      "auto &backendTestW = backendTestW;"
    },
    TestID -> "AMReX-GridLoad"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Nmesh: an evolved variable is read from vlu at its index in the project: one letter per slot, *)
    (* "t" for a spacetime index and "x" for a spatial one, and the slot of the component after the first *)
    Render[
      ResolveBackend["Nmesh"],
      {
        backendTestLoad["In", "Grid", backendTestMatrix, First[backendTestMatrix["Components"]], None],
        backendTestLoad["In", "Grid", backendTestMatrix, backendTestMatrixComponent, None],
        backendTestLoad["In", "Grid", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix],
        backendTestLoad["In", "Grid", backendTestScalar, backendTestScalarComponent, None]
      }
    ],
    {
      "double *backendTestG11 = Vard(node, Vind(vlu,backendTestProject->i_backendTestGtt));",
      "double *backendTestG23 = Vard(node, Vind(vlu,backendTestProject->i_backendTestGtt+4));",
      "double *backendTestDG213 = Vard(node, Vind(vlu,backendTestProject->i_backendTestDGxtt+8));",
      "double *backendTestW = Vard(node, Vind(vlu,backendTestProject->i_backendTestW));"
    },
    TestID -> "Nmesh-InLoad"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Nmesh: a right-hand side is read from vlr at the index of the variable it is the time derivative of *)
    Render[
      ResolveBackend["Nmesh"],
      {backendTestLoad["Out", "Grid", backendTestDtMatrix, backendTestDtMatrixComponent, backendTestMatrix]}
    ],
    {"double *backendTestDtG23 = Vard(node, Vind(vlr,backendTestProject->i_backendTestGtt+4));"},
    TestID -> "Nmesh-OutLoad"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Nmesh: any other variable of the node is read at its own index, and a temporary is declared double *)
    Render[
      ResolveBackend["Nmesh"],
      {
        backendTestLoad["MoreInOut", "Grid", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix],
        backendTestLoad["MoreInOut", "Grid", backendTestScalar, backendTestScalarComponent, None],
        backendTestLoad["Temp", "Temp", backendTestMatrix, backendTestMatrixComponent, None]
      }
    ],
    {
      "double *backendTestDG213 = Vard(node, ibackendTestDGxtt+8);",
      "double *backendTestW = Vard(node, ibackendTestW);",
      "double backendTestG23;"
    },
    TestID -> "Nmesh-MoreInOutLoadAndDeclare"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a load formatter reads its statement and nothing else: the settings in the context play no part *)
    ResetContext[];
    SetProject["fromTheContext"];
    SetGridPointIndex["[[fromTheContext]]"];
    Render[
      ResolveBackend["Nmesh"],
      {backendTestLoad["In", "Grid", backendTestMatrix, backendTestMatrixComponent, None]}
    ],
    {"double *backendTestG23 = Vard(node, Vind(vlu,backendTestProject->i_backendTestGtt+4));"},
    TestID -> "LoadFormatter-ReadsOnlyItsStatement"
  ]
];

ResetContext[];

(* What Render gives one statement through a backend in codes/, or $Failed if it stops *)
backendTestRender[name_String, statement_Association] :=
  Catch[Render[ResolveBackend[name], {statement}], GeneratoFailure];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPU has no load for a mode it lacks, and none for a temporary that is read like a grid function *)
    {
      backendTestRender["CarpetXGPU", backendTestLoad["MoreInOut", "Grid", backendTestMatrix, backendTestMatrixComponent, None]],
      backendTestRender["CarpetXGPU", backendTestLoad["In", "Temp", backendTestMatrix, backendTestMatrixComponent, None]]
    },
    {$Failed, $Failed},
    {Render::EStorage, Render::EStorage},
    TestID -> "CarpetXGPU-NoLoadForModeOrStorage-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPU: "Pointer" is a load of the value storages only, and "Out" is none of theirs *)
    {
      backendTestRender["CarpetXGPU", backendTestLoad["Pointer", "Grid", backendTestMatrix, backendTestMatrixComponent, None]],
      backendTestRender["CarpetXGPU", backendTestLoad["Out", "TileValue", backendTestMatrix, backendTestMatrixComponent, None]]
    },
    {$Failed, $Failed},
    {Render::EStorage, Render::EStorage},
    TestID -> "CarpetXGPU-PointerIsForAValueStorageAndOutIsNot-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* CarpetXGPUBlocks: the stencils and the loads of a value are of a grid function bound as a value storage, *)
    (* "Stencil" reads the relation of a derivative, and "Dissipation" the one of a dissipation *)
    <|
      "First, of a grid function that is no value storage" ->
        backendTestRender["CarpetXGPUBlocks", backendTestLoad["First", "Grid", backendTestMatrix, backendTestMatrixComponent, None]],
      "Again, of a tile" ->
        backendTestRender["CarpetXGPUBlocks", backendTestLoad["Again", "TileValue", backendTestMatrix, backendTestMatrixComponent, None]],
      "Stencil, of a variable that declares no DerivativeOf" ->
        backendTestRender["CarpetXGPUBlocks", backendTestLoad["Stencil", "Temp", backendTestMatrix, backendTestMatrixComponent, None]],
      "Dissipation, of a derivative, which declares no DissipationOf" ->
        backendTestRender["CarpetXGPUBlocks", backendTestLoad["Dissipation", "Temp", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix]]
    |>,
    <|
      "First, of a grid function that is no value storage" -> $Failed,
      "Again, of a tile" -> $Failed,
      "Stencil, of a variable that declares no DerivativeOf" -> $Failed,
      "Dissipation, of a derivative, which declares no DissipationOf" -> $Failed
    |>,
    {Render::EStorage, Render::EStorage, Render::ERelation, Render::ERelation},
    TestID -> "CarpetXGPUBlocks-NoLoadForStorageOrRelation-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* AMReX loads a grid variable and nothing else: it has no tile *)
    {
      backendTestRender["AMReX", backendTestLoad["In", "Tile", backendTestMatrix, backendTestMatrixComponent, None]],
      backendTestRender["AMReX", backendTestLoad["Out", "Tile", backendTestMatrix, backendTestMatrixComponent, None]]
    },
    {$Failed, $Failed},
    {Render::EStorage, Render::EStorage},
    TestID -> "AMReX-NoTileLoad-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* neither does it compute a derivative or declare a temporary *)
    {
      backendTestRender["AMReX", backendTestLoad["Derivs", "Temp", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix]],
      backendTestRender["AMReX", backendTestLoad["Temp", "Temp", backendTestMatrix, backendTestMatrixComponent, None]]
    },
    {$Failed, $Failed},
    {Render::EStorage, Render::EStorage},
    TestID -> "AMReX-NoDerivsOrTempLoad-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Nmesh computes no derivative and has no tile *)
    {
      backendTestRender["Nmesh", backendTestLoad["Derivs", "Temp", backendTestDMatrix, backendTestDMatrixComponent, backendTestMatrix]],
      backendTestRender["Nmesh", backendTestLoad["In", "Tile", backendTestMatrix, backendTestMatrixComponent, None]]
    },
    {$Failed, $Failed},
    {Render::EStorage, Render::EStorage},
    TestID -> "Nmesh-NoDerivsOrTileLoad-Stops"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the loads that read a relation stop at a variable that does not declare it *)
    {
      backendTestRender["CarpetXGPU", backendTestLoad["Derivs", "Temp", backendTestMatrix, backendTestMatrixComponent, None]],
      backendTestRender["Nmesh", backendTestLoad["Out", "Grid", backendTestMatrix, backendTestMatrixComponent, None]]
    },
    {$Failed, $Failed},
    {Render::ERelation, Render::ERelation},
    TestID -> "Backends-LoadWithoutItsRelation-Stops"
  ]
];

(* ========================================= *)
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["BackendTests.wl completed."]];
