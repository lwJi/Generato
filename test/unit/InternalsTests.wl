(* ::Package:: *)

(* InternalsTests.wl *)
(* What each file of src/, codes/ and module/ reads is what the file states, or the row of its directory in tool/Internals.wl, and agent_docs/generato-internals.md is what the tool writes *)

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
