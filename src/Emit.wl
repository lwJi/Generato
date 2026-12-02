(* ::Package:: *)

(* Generato`Emit`, the one write: the text of a file, whole, and then written once *)

(* (c) Liwei Ji, 11/2026 *)

BeginPackage["Generato`Emit`", {"Generato`Failure`", "Generato`Context`"}];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Emit`, {2026, 11, 27}"];
  System`Print["------------------------------------------------------------"];
];

Emit::usage = "Emit[filename, lines, config] writes the file once: the header, the lines and the footer, with the whitespace that ends a line removed. lines is a list of strings, and config is the user configuration, as GetConfiguration[] returns it, read for \"HeaderGuard\", \"PrintDate\" and \"QuietMode\". It returns filename, and stops the run if the file cannot be opened or the call has another shape. Nothing else writes output, so a file exists only when its last line has been built.";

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
  Emit - the one writer.
  The text is whole before the file is opened, so a run that stops while its
  lines are being built writes nothing. A file that cannot be opened stops
  the run: left unchecked, the script would run to its end, write nothing
  and report success. The configuration is the copy Generate hands on, so no
  key is read a second time. The pattern says what can be written: lines
  that are strings and a configuration that holds the three keys read here,
  so the text is a string before the file is opened.
*)
Emit[
  outputfile_String,
  lines : {___String},
  config : KeyValuePattern[{"HeaderGuard" -> True | False, "PrintDate" -> True | False, "QuietMode" -> True | False}]
] :=
  Module[{text = FileText[FileNameTake[outputfile], lines, config], quiet = config["QuietMode"], stream},
    If[!quiet,
      System`Print["Writing to \"", outputfile, "\"...\n"]
    ];
    If[FileExistsQ[outputfile] && !quiet,
      System`Print["\"", outputfile, "\" already exists, replacing it ...\n"]
    ];
    stream = Quiet[OpenWrite[outputfile]];
    If[Head[stream] =!= OutputStream,
      Stop[Emit::EOpen, outputfile]
    ];
    WriteString[stream, text];
    Close[stream];
    If[!quiet,
      System`Print["Done generating \"", outputfile, "\"\n"]
    ];
    outputfile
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

Emit::EArguments = "Emit takes the name of the output file, its lines, a list of strings, and the user configuration, as GetConfiguration[] returns it: Emit[filename, lines, config]. It was given the arguments `1`.";

Protect[Emit];

End[];

EndPackage[];
