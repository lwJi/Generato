(* ::Package:: *)

(* EmitTests.wl *)
(* Unit tests for Generato`Emit module *)

If[Environment["QUIET"] =!= "1", Print["Loading EmitTests.wl..."]];

(* Load Generato which includes Emit *)
If[!MemberQ[$Packages, "Generato`Emit`"],
  Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]
];

SetVerbose[False];
SetPrintDate[False];

(* A sum long enough to be wrapped several times *)
emitLongSum = Sum[k Symbol["emitC" <> ToString[k]]^2, {k, 1, 40}];

(* ========================================= *)
(* Test: Emit *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a file is its header, the lines it was given and its footer; the name of the file is returned *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit.hxx"}];
    SetHeaderGuard[True];
    SetPrintDate[False];
    {
      Emit[tempFile, {"// first", "", "// second"}, GetConfiguration[]] === tempFile,
      result = ReadString[tempFile];
      DeleteFile[tempFile];
      result
    },
    {
      True,
      "/* test_emit.hxx */\n" <>
      "/* Produced with Generato */\n" <>
      "\n" <>
      "#ifndef TEST_EMIT_HXX\n" <>
      "#define TEST_EMIT_HXX\n" <>
      "\n" <>
      "// first\n" <>
      "\n" <>
      "// second\n" <>
      "\n" <>
      "#endif // #ifndef TEST_EMIT_HXX\n" <>
      "\n" <>
      "/* test_emit.hxx */\n"
    },
    TestID -> "Emit-HeaderLinesFooter"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* without the header macro, and with no lines, the file is its header and its footer; *)
    (* the second line is the one Driver.wl knows a generated file by *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_empty.c"}];
    SetHeaderGuard[False];
    SetPrintDate[False];
    Emit[tempFile, {}, GetConfiguration[]];
    result = ReadString[tempFile];
    DeleteFile[tempFile];
    result,
    "/* test_emit_empty.c */\n" <>
    "/* Produced with Generato */\n" <>
    "\n" <>
    "\n" <>
    "/* test_emit_empty.c */\n",
    TestID -> "Emit-NoLinesNoHeaderMacro"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the whitespace that ends a line is stripped, inside an entry of several lines too; *)
    (* an earlier file at the path is replaced, not appended to *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_strip.hxx"}];
    SetHeaderGuard[False];
    SetPrintDate[False];
    Emit[tempFile, {"// earlier"}, GetConfiguration[]];
    Emit[tempFile, {"const double ", "x \t", "=", "a +  \n  b", ";", "", "  indented"}, GetConfiguration[]];
    result = ReadString[tempFile];
    DeleteFile[tempFile];
    result,
    "/* test_emit_strip.hxx */\n" <>
    "/* Produced with Generato */\n" <>
    "\n" <>
    "const double\n" <>
    "x\n" <>
    "=\n" <>
    "a +\n" <>
    "  b\n" <>
    ";\n" <>
    "\n" <>
    "  indented\n" <>
    "\n" <>
    "/* test_emit_strip.hxx */\n",
    TestID -> "Emit-StripsTrailingWhitespaceAndReplaces"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the date is in the second line when it is asked for, after the text Driver.wl looks for *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_date.hxx"}];
    SetPrintDate[True];
    Emit[tempFile, {}, GetConfiguration[]];
    result = StringSplit[ReadString[tempFile], "\n"][[2]];
    DeleteFile[tempFile];
    SetPrintDate[False];
    StringMatchQ[result, "/* Produced with Generato on " ~~ DigitCharacter.. ~~ "/" ~~ DigitCharacter.. ~~ "/" ~~ DigitCharacter.. ~~ " */"],
    True,
    TestID -> "Emit-DateInTheSecondLine"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a wrapped right-hand side keeps its line breaks and its indent;
       only the space CText leaves before each break is stripped *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_wrapped.hxx"}];
    SetHeaderGuard[False];
    SetPrintDate[False];
    Emit[tempFile, {CText[emitLongSum]}, GetConfiguration[]];
    result = ReadString[tempFile];
    DeleteFile[tempFile];
    {
      StringContainsQ[CText[emitLongSum], " \n  "],
      StringContainsQ[result, "\n\n" <> StringReplace[CText[emitLongSum], " \n" -> "\n"] <> "\n\n"]
    },
    {True, True},
    TestID -> "Emit-KeepsWrappedLines"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the configuration is the one Emit is handed: a key set after the copy was taken changes nothing *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_handed.hxx"}];
    SetHeaderGuard[False];
    SetPrintDate[False];
    emitConfig = GetConfiguration[];
    SetHeaderGuard[True];
    Emit[tempFile, {}, emitConfig];
    result = ReadString[tempFile];
    DeleteFile[tempFile];
    result,
    "/* test_emit_handed.hxx */\n" <>
    "/* Produced with Generato */\n" <>
    "\n" <>
    "\n" <>
    "/* test_emit_handed.hxx */\n",
    TestID -> "Emit-ReadsTheConfigurationItIsHanded"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a file that cannot be opened stops the run, and nothing is written *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "generato_no_such_directory", "test_emit.hxx"}];
    {
      Catch[Emit[tempFile, {"// x"}, GetConfiguration[]]; "NoThrow", GeneratoFailure],
      FileExistsQ[tempFile]
    },
    {$Failed, False},
    {Emit::EOpen},
    TestID -> "Emit-StopsAtAFileItCannotOpen"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a call of another shape stops the run: without the configuration it would be inert, and write nothing *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_shape.hxx"}];
    {
      Catch[Emit[tempFile, {"// x"}]; "NoThrow", GeneratoFailure],
      FileExistsQ[tempFile]
    },
    {$Failed, False},
    {Emit::EArguments},
    TestID -> "Emit-StopsAtACallOfAnotherShape"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a configuration without a key Emit reads is another shape: the text would not be a string, and would be written as it is *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_keys.hxx"}];
    (* a run that failed here left the file, and it is not what this run wrote *)
    If[FileExistsQ[tempFile], DeleteFile[tempFile]];
    Function[emitConfig,
      {
        Catch[Emit[tempFile, {"// x"}, emitConfig]; "NoThrow", GeneratoFailure],
        FileExistsQ[tempFile]
      }
    ] /@ {<||>, KeyDrop[GetConfiguration[], "QuietMode"]},
    {{$Failed, False}, {$Failed, False}},
    {Emit::EArguments, Emit::EArguments},
    TestID -> "Emit-StopsAtAConfigurationWithoutItsKeys"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a line that is not a string is another shape: it would be turned into text with no message *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_lines.hxx"}];
    (* a run that failed here left the file, and it is not what this run wrote *)
    If[FileExistsQ[tempFile], DeleteFile[tempFile]];
    {
      Catch[Emit[tempFile, {"// x", {"// nested"}}, GetConfiguration[]]; "NoThrow", GeneratoFailure],
      FileExistsQ[tempFile]
    },
    {$Failed, False},
    {Emit::EArguments},
    TestID -> "Emit-StopsAtALineThatIsNotAString"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* the mark Driver.wl knows a generated file by is the start of the second line Emit writes, with the date and without it *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_mark.hxx"}];
    emitMark =
      First[
        StringCases[
          ReadString[FileNameJoin[{Environment["GENERATO"], "src", "Driver.wl"}]],
          "$GeneratedMark = \"" ~~ mark : Shortest[__] ~~ "\";" :> mark
        ]
      ];
    Function[date,
      SetPrintDate[date];
      Emit[tempFile, {}, GetConfiguration[]];
      result = StringSplit[ReadString[tempFile], "\n"][[2]];
      DeleteFile[tempFile];
      StringStartsQ[result, emitMark]
    ] /@ {False, True},
    {True, True},
    TestID -> "Emit-SecondLineStartsWithTheMarkOfTheDriver"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* Emit is the one write of the package: nothing else in it writes, holds a line or evaluates a main content *)
    Names["Generato`Emit`*"],
    {"Emit"},
    TestID -> "Emit-IsTheOneWrite"
  ]
];

(* ========================================= *)
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["EmitTests.wl completed."]];
