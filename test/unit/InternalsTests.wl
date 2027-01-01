(* ::Package:: *)

(* InternalsTests.wl *)
(* What each file of src/, codes/ and module/ reads is what the file states, or the row of its directory in tool/Internals.wl, and agent_docs/generato-internals.md is what the tool writes *)
(* A cell of a backend table is a formatter with one mark or none, and a mark of a load is refused on a store *)
(* The "Field" of a table names modes of "Load", of the table or of the one it extends, and has no row *)

If[Environment["QUIET"] =!= "1", Print["Loading InternalsTests.wl..."]];

(*
  The tool loads nothing of Generato: it reads the sources as held
  expressions. It is a package of its own, and its context is kept off the
  context path here, so no name of it meets one of Generato or of a test.
*)
Block[{$ContextPath = $ContextPath},
  Get[FileNameJoin[{Environment["GENERATO"], "tool", "Internals.wl"}]]
];

(* ========================================= *)
(* Test: the sources are what the tables say *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* each problem is a line of text that names the file and the row, so a failure here reads as what to change *)
    GeneratoInternals`InternalsProblems[],
    {},
    TestID -> "Internals-SourcesAreWhatTheTablesSay"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a stale doc is rewritten with: wolframscript -script tool/Internals.wl --write *)
    ReadString[GeneratoInternals`InternalsDocFile[]] === GeneratoInternals`InternalsDoc[],
    True,
    TestID -> "Internals-DocIsWhatTheToolWrites"
  ]
];

(* ========================================= *)
(* Test: the check refuses what is not the sources *)
(* ========================================= *)

(*
  A file of src/ states what it reads: in its BeginPackage, or with none in
  the files it loads and the contexts it names. A directory has its row of
  $Reads. A test hands the check another row as the first argument, and
  another BeginPackage, or None for a file without one, as the second.
*)

AppendTo[$AllTests,
  VerificationTest[
    (* Emit.wl names GetQuietMode: a BeginPackage without the context is the name that became a private symbol with no message *)
    GeneratoInternals`InternalsProblems[GeneratoInternals`InternalsReads[], <|"Emit" -> {"Generato`Failure`"}|>],
    {"src/Emit.wl names GetQuietMode, which Context.wl exports, and the BeginPackage of src/Emit.wl does not read Context. Do without it, or add the arrow there."},
    TestID -> "Internals-RefusesANameWithoutAnArrow"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Emit.wl names nothing of Variable.wl: an arrow nothing is named along is refused *)
    GeneratoInternals`InternalsProblems[GeneratoInternals`InternalsReads[], <|"Emit" -> {"Generato`Failure`", "Generato`Context`", "Generato`Variable`"}|>],
    {"Emit.wl names nothing Variable.wl exports, and the BeginPackage of src/Emit.wl reads Variable. Take the arrow out."},
    TestID -> "Internals-RefusesAnArrowNothingIsNamedAlong"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a module names no storage: an arrow from module/ to Component.wl is one no file of it uses *)
    GeneratoInternals`InternalsProblems[Append[GeneratoInternals`InternalsReads[], "module/" -> {"Variable", "Component"}]],
    {"module/ names nothing Component.wl exports, and the row module/ of $Reads in tool/Internals.wl reads Component. Take the arrow out."},
    TestID -> "Internals-RefusesAnUnusedArrowOfADirectory"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the loader reads a file after the files it reads: a Context.wl that reads Variable.wl puts the two out of order *)
    GeneratoInternals`InternalsProblems[GeneratoInternals`InternalsReads[], <|"Context" -> {"Generato`Failure`", "Generato`Variable`"}|>],
    {
      "Context.wl names nothing Variable.wl exports, and the BeginPackage of src/Context.wl reads Variable. Take the arrow out.",
      "src/Generato.wl reads Context.wl before Variable.wl, which Context.wl reads."
    },
    TestID -> "Internals-RefusesALoadOrderAgainstTheArrows"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a row for a file that is not there, and a directory with no row *)
    GeneratoInternals`InternalsProblems[KeyDrop[Append[GeneratoInternals`InternalsReads[], "Gone" -> {}], "module/"]],
    {
      "No row of $Reads in tool/Internals.wl is for module/. Give it one: the nodes it reads.",
      "The row Gone of $Reads in tool/Internals.wl is for no file."
    },
    TestID -> "Internals-RefusesADirectoryWithoutARow"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* what a file reads is stated once: a row for a file whose BeginPackage states it is refused, though the two agree *)
    GeneratoInternals`InternalsProblems[Append[GeneratoInternals`InternalsReads[], "Emit" -> {"Context"}]],
    {"The row Emit of $Reads in tool/Internals.wl is for a file with a BeginPackage, which states what the file reads. Take the row out."},
    TestID -> "Internals-RefusesARowABeginPackageStates"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Driver.wl has no BeginPackage: it states the arrow in the context it names, so a row for it is the fact a second time *)
    GeneratoInternals`InternalsProblems[Append[GeneratoInternals`InternalsReads[], "Driver" -> {"Failure"}]],
    {"The row Driver of $Reads in tool/Internals.wl is for a file of src/, which states what it reads in the files it loads and the contexts it names. Take the row out."},
    TestID -> "Internals-RefusesARowAFileStates"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* an Emit.wl with no BeginPackage loads nothing, so GetQuietMode with no context is a new symbol and no message: the name Driver.wl gives by its context. The loader is then one package short *)
    GeneratoInternals`InternalsProblems[GeneratoInternals`InternalsReads[], <|"Emit" -> None|>],
    {
      "src/Emit.wl names GetQuietMode with no context, which Context.wl exports, and has not loaded Context.wl. Give the context, Generato`Context`, or load the file first.",
      "src/Emit.wl names Stop with no context, which Failure.wl exports, and has not loaded Failure.wl. Give the context, Generato`Failure`, or load the file first.",
      "src/Generato.wl reads Failure, Context, Variable, Component, Equation, Backend, Emit, Program and Stencil, and the packages of src/ are Backend, Component, Context, Equation, Failure, Program, Stencil and Variable. The loader reads each once."
    },
    TestID -> "Internals-RefusesANameWithNoContextBeforeItsFileIsLoaded"
  ]
];

(* ========================================= *)
(* Test: what a cell of a backend table may be *)
(* ========================================= *)

(*
  The tool reads a table held, so a formatter is a symbol with no definition
  and a mark is one too: the names below stand for those of a file of codes/,
  and are found by name whatever their context.
*)
AppendTo[$AllTests,
  VerificationTest[
    (* given a load marked with LoadsValue, Barrier or Declares, its row says what the load does, as the row of a formatter *)
    (* marked with Requires says the relation: {kind, mode, storage, formatter, relation, what the load does} *)
    GeneratoInternals`Private`TableRows[<|
      "Extends" -> "internalsTestBase",
      "Load" -> <|
        "In" -> <|"GridValue" -> LoadsValue[internalsTestValueLoad], "Grid" -> internalsTestGridLoad|>,
        "Start" -> <|"GridValue" -> LoadsValue[internalsTestStart, "Mutable"]|>,
        "Refresh" -> <|"GridValue" -> LoadsValue[internalsTestRefresh, "Reload"]|>,
        "Second" -> <|"GridValue" -> Barrier[internalsTestStencils]|>,
        "Derivs" -> <|"Temp" -> Requires["DerivativeOf", internalsTestDerivLoad]|>,
        "Temp" -> <|"Temp" -> Declares[internalsTestDeclare]|>
      |>,
      "Store" -> <|"Out" -> <|All -> internalsTestStore|>|>
    |>],
    {
      {"Load", "In", "GridValue", "internalsTestValueLoad", "", "loads the value"},
      {"Load", "In", "Grid", "internalsTestGridLoad", "", ""},
      {"Load", "Start", "GridValue", "internalsTestStart", "", "loads into a new mutable local"},
      {"Load", "Refresh", "GridValue", "internalsTestRefresh", "", "reloads a mutable local"},
      {"Load", "Second", "GridValue", "internalsTestStencils", "", "ends with a barrier"},
      {"Load", "Derivs", "Temp", "internalsTestDerivLoad", "DerivativeOf", ""},
      {"Load", "Temp", "Temp", "internalsTestDeclare", "", "declares, assigns nothing"},
      {"Store", "Out", "any", "internalsTestStore", "", ""}
    },
    TestID -> "Internals-GivenAMarkedLoad-ItsRowSaysWhatTheLoadDoes"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a mark says what a load does, so a store marked with one is no table the tool reads, and neither is a *)
    (* cell with two marks or with a mark the tool does not know *)
    <|
      "a store marked with LoadsValue" ->
        GeneratoInternals`Private`TableRows[<|"Store" -> <|"Out" -> <|All -> LoadsValue[internalsTestStore]|>|>|>],
      "a store marked with Barrier" ->
        GeneratoInternals`Private`TableRows[<|"Store" -> <|"Out" -> <|All -> Barrier[internalsTestStore]|>|>|>],
      "a load with two marks" ->
        GeneratoInternals`Private`TableRows[<|"Load" -> <|"In" -> <|"GridValue" -> LoadsValue[Barrier[internalsTestValueLoad]]|>|>|>],
      "a load with a mark that is none" ->
        GeneratoInternals`Private`TableRows[<|"Load" -> <|"In" -> <|"GridValue" -> internalsTestNoMark[internalsTestValueLoad]|>|>|>]
    |>,
    <|
      "a store marked with LoadsValue" -> $Failed,
      "a store marked with Barrier" -> $Failed,
      "a load with two marks" -> $Failed,
      "a load with a mark that is none" -> $Failed
    |>,
    TestID -> "Internals-GivenAMarkThatIsOfNoLoad-TheTableIsRefused"
  ]
];

(* ========================================= *)
(* Test: the "Field" of a backend table *)
(* ========================================= *)

(*
  The tables of two backends of codes/, by name, as the tool has them: a
  base with the load "In", and one that extends it with the loads of a
  field. A test hands the check these with another "Field" for the second.
*)
internalsTestBaseTable = <|"Load" -> <|"In" -> <|"GridValue" -> LoadsValue[internalsTestValueLoad]|>|>|>;

internalsTestFieldLoads = <|
  "First" -> <|"GridValue" -> internalsTestStencils|>,
  "Second" -> <|"GridValue" -> Barrier[internalsTestStencils]|>,
  "Stencil" -> <|"Temp" -> Requires["DerivativeOf", internalsTestDerivLoad]|>,
  "Dissipation" -> <|"Temp" -> Requires["DissipationOf", internalsTestDissLoad]|>
|>;

internalsTestFieldProblems[field_] :=
  GeneratoInternals`Private`FieldProblems[
    <|
      "internalsTestBase" -> internalsTestBaseTable,
      "internalsTestBlocks" -> <|"Extends" -> "internalsTestBase", "Load" -> internalsTestFieldLoads, "Field" -> field|>
    |>,
    "internalsTestBlocks",
    "codes/internalsTestBlocks.wl"
  ];

AppendTo[$AllTests,
  VerificationTest[
    (* given a table that states "Field", the key has no row: under it is no formatter, and the rows are those of the loads *)
    GeneratoInternals`Private`TableRows[<|
      "Load" -> <|"First" -> <|"GridValue" -> internalsTestStencils|>|>,
      "Field" -> <|"Stencils" -> {"First", "First"}|>
    |>],
    {{"Load", "First", "GridValue", "internalsTestStencils", "", ""}},
    TestID -> "Internals-GivenATableWithField-TheKeyHasNoRow"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a "Field" whose modes are loads of the table, or of the backend it extends, the check finds nothing; *)
    (* a table states what differs from the one it extends, so one role alone is a "Field" too *)
    <|
      "the three roles, each a load of the table" ->
        internalsTestFieldProblems[<|"Stencils" -> {"First", "Second"}, "Derivative" -> "Stencil", "Dissipation" -> "Dissipation"|>],
      "one role, a load of the backend it extends" ->
        internalsTestFieldProblems[<|"Dissipation" -> "In"|>]
    |>,
    <|
      "the three roles, each a load of the table" -> {},
      "one role, a load of the backend it extends" -> {}
    |>,
    TestID -> "Internals-GivenAFieldOfLoadModes-NoProblem"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a "Field" that names a mode the backend has no load of, the check names the mode *)
    internalsTestFieldProblems[<|"Stencils" -> {"First", "Second"}, "Derivative" -> "Stencil", "Dissipation" -> "Diss"|>],
    {"codes/internalsTestBlocks.wl: \"Field\" names the mode \"Diss\", and the backend has no \"Load\" mode of that name, in its table or in one it extends."},
    TestID -> "Internals-GivenAFieldThatNamesNoLoadMode-TheModeIsRefused"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* given a "Field" of another shape, the check says the shape: one mode for the stencils, a role that is none, *)
    (* and what is no association *)
    <|
      "one mode for the stencils" -> internalsTestFieldProblems[<|"Stencils" -> "First"|>],
      "a role that is none" -> internalsTestFieldProblems[<|"TimeDerivative" -> "Stencil"|>],
      "a list of modes" -> internalsTestFieldProblems[{"First", "Second"}]
    |>,
    With[{theShape = {"codes/internalsTestBlocks.wl: \"Field\" is not written out as role -> mode, where a role is \"Stencils\", with a list of two modes, or \"Derivative\" or \"Dissipation\", with one mode."}},
      <|
        "one mode for the stencils" -> theShape,
        "a role that is none" -> theShape,
        "a list of modes" -> theShape
      |>
    ],
    TestID -> "Internals-GivenAFieldOfAnotherShape-TheShapeIsRefused"
  ]
];
