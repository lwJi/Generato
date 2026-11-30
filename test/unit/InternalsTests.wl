(* ::Package:: *)

(* InternalsTests.wl *)
(* The table of reads in tool/Internals.wl holds of src/, codes/ and module/, and agent_docs/generato-internals.md is what the tool writes *)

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
(* Test: the check refuses a table that is not the sources *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* Emit.wl names GetQuietMode, and its BeginPackage names the context: a row without the arrow is refused twice *)
    Select[
      GeneratoInternals`InternalsProblems[Append[GeneratoInternals`InternalsReads[], "Emit" -> {}]],
      StringStartsQ["src/Emit.wl"]
    ],
    {
      "src/Emit.wl: BeginPackage reads Context, and its row of $Reads in tool/Internals.wl is empty. A file reads what its row says: change the one that is wrong.",
      "src/Emit.wl names GetQuietMode, GetPrintDate and GetPrintHeaderMacro, which Context.wl exports, and Context is not in the row Emit of $Reads in tool/Internals.wl. Do without it, or add the arrow: to the row and to the BeginPackage of the file."
    },
    TestID -> "Internals-RefusesANameWithoutAnArrow"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Emit.wl names nothing of Failure.wl: an arrow nothing is named along is refused, and so is the BeginPackage that does not state it *)
    Select[
      GeneratoInternals`InternalsProblems[Append[GeneratoInternals`InternalsReads[], "Emit" -> {"Context", "Failure"}]],
      StringContainsQ["Emit.wl"]
    ],
    {
      "src/Emit.wl: BeginPackage reads Context, and its row of $Reads in tool/Internals.wl is Context and Failure. A file reads what its row says: change the one that is wrong.",
      "Emit.wl reads Failure by its row of $Reads in tool/Internals.wl and names nothing Failure.wl exports. Take the arrow out: of the row and of the BeginPackage of the file."
    },
    TestID -> "Internals-RefusesAnArrowNothingIsNamedAlong"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a module names no storage: an arrow from module/ to Component.wl is one no file of it uses *)
    GeneratoInternals`InternalsProblems[Append[GeneratoInternals`InternalsReads[], "module/" -> {"Variable", "Component"}]],
    {"module/ reads Component by its row of $Reads in tool/Internals.wl and names nothing Component.wl exports. Take the arrow out: of the row."},
    TestID -> "Internals-RefusesAnUnusedArrowOfADirectory"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the loader reads a file after the files it reads: a row that has Context.wl read Variable.wl puts the two out of order *)
    Select[
      GeneratoInternals`InternalsProblems[Append[GeneratoInternals`InternalsReads[], "Context" -> {"Failure", "Variable"}]],
      StringStartsQ["src/Generato.wl"]
    ],
    {"src/Generato.wl reads Context.wl before Variable.wl, which Context.wl reads."},
    TestID -> "Internals-RefusesALoadOrderAgainstTheArrows"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a row for a file that is not there, and a file without a row *)
    GeneratoInternals`InternalsProblems[KeyDrop[Append[GeneratoInternals`InternalsReads[], "Gone" -> {}], "Stencil"]][[1 ;; 2]],
    {
      "No row of $Reads in tool/Internals.wl is for Stencil.wl. Give it one: the nodes it reads.",
      "The row Gone of $Reads in tool/Internals.wl is for no file."
    },
    TestID -> "Internals-RefusesAFileWithoutARow"
  ]
];
