(* ::Package:: *)

(* Generato`Emit`, the one write: the text of a file, whole, and then written once *)

(* (c) Liwei Ji, 11/2026 *)

BeginPackage["Generato`Emit`", {"Generato`Failure`", "Generato`Context`"}];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Emit`, {2026, 11, 27}"];
  System`Print["------------------------------------------------------------"];
];

Emit::usage = "Emit[filename, lines, config] writes the file once: the header, the lines and the footer, with the whitespace that ends a line removed. lines is a list of strings, and config is the user configuration, as GetConfiguration[] returns it, read for \"HeaderGuard\", \"PrintDate\", \"QuietMode\" and \"CheckOnly\". It returns filename, and stops the run if the file cannot be opened or the call has another shape. Nothing else writes output, so a file exists only when its last line has been built. Where config has \"CheckOnly\" set it writes nothing to filename: it prints the line \"filename  same\" if the file there is what it would write, and stops the run with Emit::EDiffers if it is not, or if there is no file.";

Begin["`Private`"];

(*
  FileText - the whole text of a file: its header, the lines it was given
  and its footer, with the whitespace that ends a line removed and the
  newline that ends the file. It reads the name of the file, the lines and
  the configuration it is handed, and the date if the configuration asks
  for it; it writes nothing.
  An entry of the lines may hold several lines, as a wrapped right-hand side
  does, so the whitespace is removed from the joined text, at each of its
  line ends. The second line is how Driver.wl knows a generated file.
*)
FileText[name_String, lines_List, config_Association] :=
  With[
    {
      guarded = config["HeaderGuard"],
      headerGuard = StringReplace[ToUpperCase[name], Except[LetterCharacter | DigitCharacter] -> "_"]
    },
    StringDelete[
      StringRiffle[
        Join[
          {
            "/* " <> name <> " */",
            "/* Produced with Generato" <>
              If[config["PrintDate"],
                " on " <> DateString[{"Month", "/", "Day", "/", "Year"}]
                ,
                ""
              ] <> " */",
            ""
          },
          If[guarded, {"#ifndef " <> headerGuard, "#define " <> headerGuard, ""}, {}],
          lines,
          {""},
          If[guarded, {"#endif // #ifndef " <> headerGuard, ""}, {}],
          {"/* " <> name <> " */"}
        ],
        "\n"
      ],
      RegularExpression["(?m)[^\\S\\n]+$"]
    ] <> "\n"
  ];

(*
  WriteText - the text, through a stream opened at the path: the one way a
  text becomes the bytes of a file. It returns whether the path could be
  opened. The bytes are not the characters of the text where one is not
  ASCII: the stream spells such a character out.
*)
WriteText[path_String, text_String] :=
  With[{stream = Quiet[OpenWrite[path]]},
    If[Head[stream] === OutputStream,
      WriteString[stream, text];
      Close[stream];
      True
      ,
      False
    ]
  ];

(* The bytes of a file as a string, one character per byte, or None if there is no file to read *)
BytesOf[file_String] :=
  If[FileType[file] === File,
    Replace[Quiet[ReadByteArray[file]], {bytes_ByteArray :> ByteArrayToString[bytes, "ISO8859-1"], EndOfFile -> "", _ -> None}]
    ,
    None
  ];

(*
  WrittenBytes - the bytes a write of the text gives. They are read back
  from a file WriteText wrote, so a comparison holds a file to what Emit
  writes and not to a second statement of it. The file is one of the
  system's temporary directory, made and removed here.
*)
WrittenBytes[text_String] :=
  Module[{scratch = CreateFile[], bytes},
    If[!TrueQ[WriteText[scratch, text]],
      Stop[Emit::EOpen, scratch]
    ];
    bytes = BytesOf[scratch];
    DeleteFile[scratch];
    bytes
  ];

(*
  The number of the first line at which two texts differ. Where one text is
  the start of the other, it is the line after the last they share.
*)
FirstLineThatDiffers[written_String, found_String] :=
  With[{writtenLines = StringSplit[written, "\n", All], foundLines = StringSplit[found, "\n", All]},
    With[{shared = Min[Length[writtenLines], Length[foundLines]]},
      First[FirstPosition[MapThread[SameQ, {Take[writtenLines, shared], Take[foundLines, shared]}], False, {shared + 1}]]
    ]
  ];

(*
  CompareFile - what Emit does in place of the write under "CheckOnly": the
  file that is there is held to the bytes a write of the text gives. A file
  that is what the run would write gets one line, and any other ends the run
  as every failure does, so the driver exits 1. Nothing is written where the
  file goes, and the line is printed in quiet mode too: it is the answer.
*)
CompareFile[outputfile_String, text_String] :=
  Module[{found = BytesOf[outputfile], written},
    If[found === None,
      Stop[Emit::EDiffers, outputfile, "there is no file"]
    ];
    written = WrittenBytes[text];
    If[written =!= found,
      Stop[Emit::EDiffers, outputfile, "line " <> ToString[FirstLineThatDiffers[written, found]] <> " differs"]
    ];
    System`Print[outputfile, "  same"];
    outputfile
  ];

(*
  Emit - the one writer.
  The text is whole before the file is opened, so a run that stops while its
  lines are being built writes nothing. A file that cannot be opened stops
  the run: left unchecked, the script would run to its end, write nothing
  and report success. The configuration is the copy Generate hands on, so no
  key is read a second time. The pattern says what can be written: lines
  that are strings and a configuration that holds the four keys read here,
  so the text is a string before the file is opened. Under "CheckOnly" the
  text is compared where it would be written, which is the one place that
  has all of it.
*)
Emit[
  outputfile_String,
  lines : {___String},
  config : KeyValuePattern[{"HeaderGuard" -> True | False, "PrintDate" -> True | False, "QuietMode" -> True | False, "CheckOnly" -> True | False}]
] :=
  With[{text = FileText[FileNameTake[outputfile], lines, config], quiet = config["QuietMode"]},
    If[config["CheckOnly"],
      CompareFile[outputfile, text]
      ,
      If[!quiet,
        System`Print["Writing to \"", outputfile, "\"...\n"]
      ];
      If[FileExistsQ[outputfile] && !quiet,
        System`Print["\"", outputfile, "\" already exists, replacing it ...\n"]
      ];
      If[!WriteText[outputfile, text],
        Stop[Emit::EOpen, outputfile]
      ];
      If[!quiet,
        System`Print["Done generating \"", outputfile, "\"\n"]
      ];
      outputfile
    ]
  ];

(*
  Left undefined, a call of another shape would be inert: the script would
  run to its end, write nothing and report success. A configuration without
  its keys is another shape too: its text would not be a string, and would
  be written as it is.
*)
Emit[arguments___] :=
  Stop[Emit::EArguments, StringTake[ToString[{arguments}, InputForm], UpTo[200]]];

Emit::EOpen = "The output file \"`1`\" cannot be opened for writing. Nothing was written.";

Emit::EDiffers = "`1` is not what its script generates: `2`. Nothing was written.";

Emit::EArguments = "Emit takes the name of the output file, its lines, a list of strings, and the user configuration, as GetConfiguration[] returns it: Emit[filename, lines, config]. It was given the arguments `1`.";

Protect[Emit];

End[];

EndPackage[];
