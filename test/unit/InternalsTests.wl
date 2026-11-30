(* ::Package:: *)

(* InternalsTests.wl *)
(* What each file of src/, codes/ and module/ reads is what its BeginPackage or its row in tool/Internals.wl states, and agent_docs/generato-internals.md is what the tool writes *)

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
  A file with a BeginPackage states what it reads there, and any other node
  in its row of $Reads. A test hands the check another row as the first
  argument, and another BeginPackage as the second.
*)

AppendTo[$AllTests,
  VerificationTest[
    (* Emit.wl names GetQuietMode: a BeginPackage without the context is the name that became a private symbol with no message *)
    GeneratoInternals`InternalsProblems[GeneratoInternals`InternalsReads[], <|"Emit" -> {}|>],
    {"src/Emit.wl names GetQuietMode, GetPrintDate and GetPrintHeaderMacro, which Context.wl exports, and the BeginPackage of src/Emit.wl does not read Context. Do without it, or add the arrow there."},
    TestID -> "Internals-RefusesANameWithoutAnArrow"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Emit.wl names nothing of Failure.wl: an arrow nothing is named along is refused *)
    GeneratoInternals`InternalsProblems[GeneratoInternals`InternalsReads[], <|"Emit" -> {"Generato`Context`", "Generato`Failure`"}|>],
    {"Emit.wl names nothing Failure.wl exports, and the BeginPackage of src/Emit.wl reads Failure. Take the arrow out."},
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
    (* a row for a file that is not there, and a file with no BeginPackage and no row *)
    GeneratoInternals`InternalsProblems[KeyDrop[Append[GeneratoInternals`InternalsReads[], "Gone" -> {}], "Driver"]],
    {
      "No row of $Reads in tool/Internals.wl is for Driver.wl. Give it one: the nodes it reads.",
      "The row Gone of $Reads in tool/Internals.wl is for no file."
    },
    TestID -> "Internals-RefusesAFileWithoutARow"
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
