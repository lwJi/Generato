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
    (* given a configuration without "CheckOnly", Emit stops and writes nothing: it could not tell a check from a write, and would do neither with no message *)
    ResetContext[];
    tempFile = FileNameJoin[{$TemporaryDirectory, "test_emit_keys_checkonly.hxx"}];
    (* a run that failed here left the file, and it is not what this run wrote *)
    If[FileExistsQ[tempFile], DeleteFile[tempFile]];
    {
      Catch[Emit[tempFile, {"// x"}, KeyDrop[GetConfiguration[], "CheckOnly"]]; "NoThrow", GeneratoFailure],
      FileExistsQ[tempFile]
    },
    {$Failed, False},
    {Emit::EArguments},
    TestID -> "Emit-StopsAtAConfigurationWithoutCheckOnly"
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
(* Test: Emit under "CheckOnly" - it compares where it would write, and writes nothing there *)
(* ========================================= *)

(* The lines a check is made with, and the same lines with the second one changed *)
emitCheckLines = {"// first", "// second", "// third"};

emitCheckLinesWithSecondChanged = {"// first", "// changed", "// third"};

(* A date no write of a test gives: a file that still has it was not written again *)
emitDateNoWriteGives = {2000, 1, 1, 0, 0, 0};

(*
  What a call of Emit prints and returns, with the context as the caller
  left it: <|"Printed" -> one string per Print call, "Returned" -> the
  value, or "Stopped" where the run was stopped|>.
*)
SetAttributes[emitPrintedAndReturned, HoldFirst];

emitPrintedAndReturned[call_] :=
  Module[{printed = {}, returned},
    returned = Block[{Print = (AppendTo[printed, StringJoin[##]]&)}, Catch[call, GeneratoFailure, "Stopped"&]];
    <|"Printed" -> printed, "Returned" -> returned|>
  ];

emitFileThatIsWhatEmitWrites = FileNameJoin[{$TemporaryDirectory, "test_emit_check_same.hxx"}];

AppendTo[$AllTests,
  VerificationTest[
    (* given a file that is what Emit writes for the lines, a check prints the row of the file, returns its name and does not write the file again *)
    ResetContext[];
    SetHeaderGuard[False];
    SetPrintDate[False];
    Emit[emitFileThatIsWhatEmitWrites, emitCheckLines, GetConfiguration[]];
    SetFileDate[emitFileThatIsWhatEmitWrites, emitDateNoWriteGives, "Modification"];
    emitDateBeforeTheCheck = FileDate[emitFileThatIsWhatEmitWrites, "Modification"];
    SetCheckOnly[True];
    emitCheck = emitPrintedAndReturned[Emit[emitFileThatIsWhatEmitWrites, emitCheckLines, GetConfiguration[]]];
    emitDateWasKept = FileDate[emitFileThatIsWhatEmitWrites, "Modification"] === emitDateBeforeTheCheck;
    DeleteFile[emitFileThatIsWhatEmitWrites];
    {emitCheck, emitDateWasKept},
    {
      <|"Printed" -> {emitFileThatIsWhatEmitWrites <> "  same"}, "Returned" -> emitFileThatIsWhatEmitWrites|>,
      True
    },
    TestID -> "Emit-CheckOnly-Same"
  ]
];

emitFileWithSecondLineChanged = FileNameJoin[{$TemporaryDirectory, "test_emit_check_differs.hxx"}];

AppendTo[$AllTests,
  VerificationTest[
    (* given a file whose second line is not the one Emit writes, a check stops the run, prints no row and leaves the file with the line it had *)
    ResetContext[];
    SetHeaderGuard[False];
    SetPrintDate[False];
    Emit[emitFileWithSecondLineChanged, emitCheckLinesWithSecondChanged, GetConfiguration[]];
    emitTextBeforeTheCheck = ReadString[emitFileWithSecondLineChanged];
    SetFileDate[emitFileWithSecondLineChanged, emitDateNoWriteGives, "Modification"];
    emitDateBeforeTheCheck = FileDate[emitFileWithSecondLineChanged, "Modification"];
    SetCheckOnly[True];
    emitCheck = emitPrintedAndReturned[Emit[emitFileWithSecondLineChanged, emitCheckLines, GetConfiguration[]]];
    emitFileWasLeftAlone =
      ReadString[emitFileWithSecondLineChanged] === emitTextBeforeTheCheck &&
      FileDate[emitFileWithSecondLineChanged, "Modification"] === emitDateBeforeTheCheck;
    DeleteFile[emitFileWithSecondLineChanged];
    {emitCheck, StringContainsQ[emitTextBeforeTheCheck, "// changed"], emitFileWasLeftAlone},
    {<|"Printed" -> {}, "Returned" -> "Stopped"|>, True, True},
    {Emit::EDiffers},
    TestID -> "Emit-CheckOnly-Differs"
  ]
];

emitFileThatIsNotThere = FileNameJoin[{$TemporaryDirectory, "test_emit_check_nofile.hxx"}];

AppendTo[$AllTests,
  VerificationTest[
    (* given no file where Emit would write, a check stops the run, prints no row and makes no file *)
    ResetContext[];
    SetHeaderGuard[False];
    SetPrintDate[False];
    (* a run that failed here left the file, and then there is one *)
    If[FileExistsQ[emitFileThatIsNotThere], DeleteFile[emitFileThatIsNotThere]];
    SetCheckOnly[True];
    emitCheck = emitPrintedAndReturned[Emit[emitFileThatIsNotThere, emitCheckLines, GetConfiguration[]]];
    {emitCheck, FileExistsQ[emitFileThatIsNotThere]},
    {<|"Printed" -> {}, "Returned" -> "Stopped"|>, False},
    {Emit::EDiffers},
    TestID -> "Emit-CheckOnly-NoFile"
  ]
];

(* The line the message of a file that differs names: the texts are what a write gives and what the file holds *)
emitFirstLineCases = {
  <|"Case" -> "the second line of three is changed", "Written" -> "a\nb\nc\n", "Found" -> "a\nX\nc\n", "FirstLineThatDiffers" -> 2|>,
  <|"Case" -> "a line is put before the first", "Written" -> "a\nb\n", "Found" -> "X\na\nb\n", "FirstLineThatDiffers" -> 1|>,
  <|"Case" -> "a line is added after the last of two", "Written" -> "a\nb\n", "Found" -> "a\nb\nX\n", "FirstLineThatDiffers" -> 3|>,
  <|"Case" -> "the last line of three is missing", "Written" -> "a\nb\nc\n", "Found" -> "a\nb\n", "FirstLineThatDiffers" -> 3|>,
  <|"Case" -> "the newline that ends the second and last line is missing", "Written" -> "a\nb\n", "Found" -> "a\nb", "FirstLineThatDiffers" -> 3|>
};

AppendTo[$AllTests,
  VerificationTest[
    (* given two texts that differ, the line named is the first at which they do, and the line after the last they share where one is the start of the other *)
    Association[(#["Case"] -> Generato`Emit`Private`FirstLineThatDiffers[#["Written"], #["Found"]])& /@ emitFirstLineCases],
    Association[(#["Case"] -> #["FirstLineThatDiffers"])& /@ emitFirstLineCases],
    TestID -> "Emit-CheckOnly-FirstLineThatDiffers"
  ]
];

emitFileWithALineNotInASCII = FileNameJoin[{$TemporaryDirectory, "test_emit_check_bytes.hxx"}];

(* A stream spells a character that is not ASCII out, so the file Emit writes for this line does not hold the character *)
emitLineNotInASCII = "// \[Alpha]";

AppendTo[$AllTests,
  VerificationTest[
    (* given a file Emit wrote for a line that is not ASCII, a check says same: the file is held to the bytes a write gives, not to the characters of the text *)
    ResetContext[];
    SetHeaderGuard[False];
    SetPrintDate[False];
    Emit[emitFileWithALineNotInASCII, {emitLineNotInASCII}, GetConfiguration[]];
    emitFileHoldsTheCharacter = StringContainsQ[ByteArrayToString[ReadByteArray[emitFileWithALineNotInASCII], "UTF-8"], emitLineNotInASCII];
    SetCheckOnly[True];
    emitCheck = emitPrintedAndReturned[Emit[emitFileWithALineNotInASCII, {emitLineNotInASCII}, GetConfiguration[]]];
    DeleteFile[emitFileWithALineNotInASCII];
    {emitFileHoldsTheCharacter, emitCheck},
    {
      False,
      <|"Printed" -> {emitFileWithALineNotInASCII <> "  same"}, "Returned" -> emitFileWithALineNotInASCII|>
    },
    TestID -> "Emit-CheckOnly-HoldsTheFileToTheBytesOfAWrite"
  ]
];

(* ========================================= *)
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["EmitTests.wl completed."]];
