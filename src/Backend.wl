(* ::Package:: *)

(* Generato`Backend`, a backend is one registered table of formatters, and Render turns statements into lines *)

(* (c) Liwei Ji, 11/2026 *)

BeginPackage["Generato`Backend`", {"Generato`Failure`", "Generato`Context`"}];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Backend`, {2026, 11, 27}"];
  System`Print["------------------------------------------------------------"];
];

CText::usage = "CText[expr] returns expr as C text, wrapped at 78 columns with no trailing newline. A line Wolfram continues with a backslash is joined to its continuation, so no line of the text ends with one, and such a line is longer than the width.";

RHSText::usage = "RHSText[statement] returns the right-hand side of a Store statement as C text: CText of its \"RHS\", with each component of its \"Reads\" written by its bare name. \"Reads\" are the component records of the value storages the right-hand side reads, each a local of its \"Name\" where the statement stands: its \"Local\" is put where the right-hand side holds its \"Expr\", in the right-hand side held, so the terms and the factors keep their order. A statement without \"Reads\" gives CText of its \"RHS\".";

DefineBackend::usage = "DefineBackend[name, table] registers a backend under name. table states what differs from what the backend builds on: the backend table[\"Extends\"] names, or $BackendDefaults. A formatter is at table[kind][mode][storage], where kind is \"Load\" or \"Store\" and storage is \"Grid\", \"Tile\", \"Temp\", \"GridValue\", \"TileValue\" or All for any; the keys of a table are what the backend accepts. A backend that reads what a field has at the point from its stencils also states table[\"Field\"], which names modes of \"Load\" and no formatter: \"Stencils\" is the two modes of the stencils of a component, without and with its second derivatives, and \"Derivative\" and \"Dissipation\" are the modes of what is read from them. Registering has no effect on output, and a name registered again replaces the earlier table. A file in the codes directory of Generato is one such call, read when the name is resolved: a script that reads the file itself, as the last line of a script once did, stops the run.";

ResolveBackend::usage = "ResolveBackend[name] returns the table of a backend, merged key by key, down to the storage, with the backend it extends or with $BackendDefaults. The table carries \"Name\" -> name. A name that is not registered is looked for in the codes directory of Generato: the file name.wl there is loaded, and it must register the name. It stops the run if the name is not registered and there is no such file.";

AcceptedModes::usage = "AcceptedModes[table, kind] returns the modes a resolved backend table accepts for a kind of statement, \"Load\" or \"Store\": the keys of table[kind].";

FindFormatter::usage = "FindFormatter[table, kind, mode, storage] returns the formatter a resolved backend table has for a kind of statement, a mode and the storage of a variable: the one at table[kind][mode][storage], or at All if the storage has no key. If there is none it returns Missing[\"NoFormatter\", storages], with the storages the table has a formatter for under the kind and the mode.";

Render::usage = "Render[table, statements] returns the lines of a list of statements. A string is a line and passes through; a statement record is handed to the formatter at table[kind][mode][storage of its variable], or at All if the storage has no key. It stops the run if the table has no such formatter, or if the formatter is marked with Requires and the variable of the statement does not declare the relation or the variable the relation names is not bound. A formatter that is not marked with Requires is handed the statement without \"Base\", also one marked with LoadsValue or Barrier.";

Requires::usage = "Requires[relation, formatter] is a formatter in a backend table that reads a relation the variable declares: relation is \"DerivativeOf\", \"TimeDerivativeOf\", \"DissipationOf\" or \"SumOf\". Render hands formatter a statement only if its variable declares the relation and the statement has the record of the variable the relation names as \"Base\", and stops the run at one that does not. A formatter that is not marked is handed the statement without \"Base\", so it cannot read it.";

LoadsValue::usage = "LoadsValue[formatter] is a formatter in a backend table, at a key of \"Load\", that reads the value of a component of a value storage into the local of its name: the component is in scope after the statement, so Generate places no load of it after one. LoadsValue[formatter, \"Mutable\"] declares a mutable local and LoadsValue[formatter, \"Reload\"] requires one for the same component. Both load the value.";

ValueLoadRole::usage = "ValueLoadRole[table, mode, storage] returns the local role of a value load, \"Mutable\" or \"Reload\", or None where the formatter states neither.";

Declares::usage = "Declares[formatter] is a formatter in a backend table, at a key of \"Load\", that declares the local of a component of a temporary and assigns nothing to it: the component has no value after the statement, so it is in scope where a Store assigns it and not where this load stands. Render applies formatter as it applies one that is not marked.";

Barrier::usage = "Barrier[formatter] is a formatter in a backend table, at a key of \"Load\", whose lines end with a barrier, a place where the threads of a kernel wait for each other: a value that was loaded before it and is read after it is kept across it. Render applies formatter as it applies one that is not marked.";

LoadEffect::usage = "LoadEffect[table, mode, storage] returns what the load a resolved backend table has for a mode and the storage of a variable does to a value at the point: \"Value\" if its formatter is marked with LoadsValue, \"Barrier\" if it is marked with Barrier, \"Declaration\" if it is marked with Declares, and None for any other formatter and where the table has no such load.";

FormatterProblem::usage = "FormatterProblem[table, kind, mode, variable, base] returns what stands between a variable record and the formatter a resolved backend table has for a kind of statement, a mode and the storage of the variable, as {tag, arguments...} for the message Render::tag, or None if there is nothing. tag is \"EStorage\" if the table has no such formatter, \"ERelation\" if the formatter is marked with Requires and the variable does not declare the relation, and \"EBase\" if it declares it and base, the record of the variable the relation names, is not a record. Render stops at a problem; a check before anything is computed collects it.";

$BackendDefaults::usage = "$BackendDefaults is the table every backend builds on: the \"Store\" formatters for the modes \"Out\", \"AddTo\" and \"Temp\", for any storage, and for \"Begin\", for a temporary. It holds no \"Load\" formatter: no two backends load a component with the same text.";

Assign::usage = "Assign[statement] is a \"Store\" formatter: the component, \"=\", the right-hand side, \";\".";

AddAssign::usage = "AddAssign[statement] is a \"Store\" formatter: the component, \"+=\", the right-hand side, \";\".";

DeclareAssignPlain::usage = "DeclareAssignPlain[statement] is a \"Store\" formatter: the temporary type and the component as an equation refers to it, \"=\", the right-hand side, \";\".";

DeclareAssign::usage = "DeclareAssign[statement] is a \"Store\" formatter: \"const\", the temporary type and the bare name of the component, \"=\", the right-hand side, \";\".";

IndexSuffix::usage = "IndexSuffix[variable, component] returns the index a component has in the storage of its variable, as C text: \"\" for a scalar, \"[v]\" for its slot v, and \"[c][d]\" for a derivative, where c is the slot of the component it differentiates and d the slot of its direction, or \"[d]\" when the variable it differentiates is a scalar. A formatter calls it on the \"Variable\" and \"Component\" of its statement.";

BaseComponent::usage = "BaseComponent[component, base] returns the component record of base that a component of one of its derivatives differentiates: the one at the \"BaseSlot\" of the component. base is the record the relation of its variable names.";

Begin["`Private`"];

(*
  CText - the one helper that turns an expression into C text.
  The goldens hold right-hand sides in the layout Put gives CForm[expr]: a
  long expression is broken over lines no longer than 77 characters, and a
  continuation line is indented by two spaces. InputForm at PageWidth 78
  gives the same text, and the newline that ends it is removed.
  Where what comes next does not fit the width and Wolfram breaks no line
  there, it ends the line with a backslash and goes on at the first column
  of the next: before a closing parenthesis, before a + of a sum, and inside
  a number or a name longer than a line. The two lines are joined, as the C
  preprocessor joins them, and not broken without the backslash, which would
  cut such a number in two. Wolfram fills the line it goes on at up to the
  width again, so a line that was continued is longer than 77 characters,
  and can be near twice that.
*)
CText[expr_] :=
  StringDelete[ToString[CForm[expr], InputForm, PageWidth -> 78], "\\\n" | ("\n" ~~ EndOfString)];

Protect[CText];

(*
  A statement is what crosses from core to a backend, one per component:

    <|"Kind" -> "Store", "Mode" -> "Temp",
      "Variable" -> <|"Head" -> vU, "Name" -> "vU", "Storage" -> "Temp", ...|>,
      "Component" -> <|"Name" -> "vU1", "Expr" -> vU1, "Slot" -> 0, ...|>,
      "Base" -> None,
      "RHS" -> MDD11 uU1 + MDD12 uU2 + MDD13 uU3,
      "Config" -> <|"TempVariableType" -> "vreal", ...|>|>

  "Kind" is "Load", which brings a component into scope, or "Store", which
  writes its equation; only a "Store" has "RHS", and one whose right-hand
  side reads components of a value storage has "Reads", their records
  (PlaceValueLoads in Program.wl). "Variable" and "Component"
  are the records binding wrote, "Base" is the record of the variable a
  declared relation names, or None if the variable declares none or the one
  it names is not bound, and "Config" is the user configuration. Only a
  formatter marked with Requires is handed "Base": Render takes the key out
  of the statement it hands any other.
  A formatter is a function from one statement to its lines. It reads its
  argument and nothing else: it calls no getter and writes nothing, so it is
  tested by calling it on a literal record.

  The lines of an equation are one token each, which is the layout of the
  goldens: the left-hand side, the operator, the right-hand side, ";", and
  an empty line. A declaration prints the bare "Name"; an assignment prints
  "Expr", which carries the point index of the storage.

  RHSText is the one statement of how a right-hand side becomes text, and
  every formatter of a Store writes it. A component of a value storage is
  in a right-hand side as its "Expr", gam11[[ijk]], which is what the
  right-hand side is simplified and ordered with, and it is a local of its
  "Name" where the statement stands. So its "Local", the symbol gam11, is
  put where its "Expr" stands, in the right-hand side held: nothing is
  evaluated again, so the terms and the factors stay in the order of the
  right-hand side that reads the grid function, which is not the order
  Wolfram gives the bare symbols.
      CText of the right-hand side    dlnW1*beta1[ijk]
      RHSText                         dlnW1*beta1
      CText of the bare symbols       beta1*dlnW1
  The lines are those CText breaks the text it writes into, so the text is
  that of the right-hand side with the indices, less the indices, token for
  token and not line for line.
*)
RHSText[statement_Association] :=
  CText[HoldForm[Evaluate[statement["RHS"]]] /. (Verbatim[#["Expr"]] -> #["Local"]&) /@ Lookup[statement, "Reads", {}]];

Protect[RHSText];

Assign[statement_Association] :=
  {CText[statement["Component", "Expr"]], "=", RHSText[statement], ";", ""};

AddAssign[statement_Association] :=
  {CText[statement["Component", "Expr"]], "+=", RHSText[statement], ";", ""};

DeclareAssignPlain[statement_Association] :=
  {statement["Config", "TempVariableType"], CText[statement["Component", "Expr"]], "=", RHSText[statement], ";", ""};

DeclareAssign[statement_Association] :=
  {"const " <> statement["Config", "TempVariableType"], statement["Component", "Name"], "=", RHSText[statement], ";", ""};

Protect[Assign, AddAssign, DeclareAssignPlain, DeclareAssign];

(*
  IndexSuffix - the layout rule: where a component is in the storage of its variable.

    v = the component's slot
    c = the slot of the component it differentiates, d = the slot of its
    direction

    no DerivativeOf:   ""  for a scalar, [v] otherwise
    DerivativeOf:      [d] for the derivative of a scalar, [c][d] otherwise

  c and d are fields of the component record, "BaseSlot" and
  "DirectionSlot", which the binding writes when it reads the components
  of a derivative as directions times components (ComponentSplits in
  Component.wl). Nothing here takes a slot apart.
  A derivative of a scalar is one whose slots are all derivative slots,
  which its own record says: the rule reads no other record, so the
  variable a derivative names need not be bound for it to be laid out.
  A time derivative has the components of its variable and is laid out like
  it, so TimeDerivativeOf plays no part here.
*)
IndexSuffix[variable_Association, component_Association] :=
  If[variable["Relation"] =!= "DerivativeOf",
    If[variable["Slots"] === {},
      ""
      ,
      "[" <> ToString[component["Slot"]] <> "]"
    ]
    ,
    If[Length[variable["Slots"]] == variable["Order"],
      "[" <> ToString[component["DirectionSlot"]] <> "]"
      ,
      "[" <> ToString[component["BaseSlot"]] <> "][" <> ToString[component["DirectionSlot"]] <> "]"
    ]
  ];

Protect[IndexSuffix];

(*
  BaseComponent - the component a derivative component differentiates:
  dgamt123 differentiates gamt23. The component record names it by its
  slot, "BaseSlot", and a slot counts the components of base from 0.
*)
BaseComponent[component_Association, base_Association] :=
  base["Components"][[component["BaseSlot"] + 1]];

Protect[BaseComponent];

(*
  $BackendDefaults - what a backend builds on when it extends no other.
  The table is keyed by the kind of a statement, its mode and the storage
  of its variable, and All stands for any storage.
  "Begin" declares a sum with its first terms, and "AddTo" adds to it. It
  is a mode of its own, though it is written as "Temp" is here: a backend
  may declare a temporary const, as CarpetXGPU does, and a sum that is
  added to is not. It is for a temporary and no other storage: a
  declaration of a grid function is no C code, so an equation that is set
  in parts for one, with no temporary to sum it in, has no formatter and
  does not generate.
*)
$BackendDefaults = <|
  "Store" -> <|
    "Out" -> <|All -> Assign|>,
    "AddTo" -> <|All -> AddAssign|>,
    "Begin" -> <|"Temp" -> DeclareAssignPlain|>,
    "Temp" -> <|All -> DeclareAssignPlain|>
  |>
|>;

Protect[$BackendDefaults];

(*
  The backends of Generato are the files of codes/, beside src/: the file
  <name>.wl there is one DefineBackend call that registers <name>. This is
  the one place that says where they are.
*)
$CodesDirectory = FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "codes"}];

BackendFile[name_String] :=
  FileNameJoin[{$CodesDirectory, name <> ".wl"}];

(*
  The registry: name -> table as DefineBackend was given it. It is private
  to this file; DefineBackend is its one writer and ResolveBackend its one
  reader, through RegisteredTable.

  A file of codes/ is read by RegisteredTable and by nothing else, and
  $ReadingBackendFile is True for as long as it reads one. A script used to
  end with the Import of such a file, which started the write. The file
  starts nothing now, so a script that still reads one and hands no program
  to Generate would run to its end, write nothing and report success: the
  DefineBackend call of a file of codes/ that a script is reading stops the
  run instead. Import lets the throw of Stop pass.
*)
$Backends = <||>;

$ReadingBackendFile = False;

(*
  Whether a file being read is the one RegisteredTable would read for its name.
  The two are compared as AbsoluteFileName gives them, with every link followed:
  a script names the file through GENERATO, which may be a link.
*)
BackendFileQ[file_String] :=
  With[{backend = BackendFile[FileBaseName[file]]},
    FileExistsQ[file] && FileExistsQ[backend] && AbsoluteFileName[file] === AbsoluteFileName[backend]
  ];

DefineBackend[name_String, table_Association] :=
  Module[{},
    If[!$ReadingBackendFile && BackendFileQ[$InputFileName],
      Stop[DefineBackend::EImport, FileNameTake[$InputFileName], name]
    ];
    $Backends[name] = table;
  ];

DefineBackend::EImport = "The script read the backend file codes/`1` of Generato. The Import of a backend file was removed. Name the backend in Generate[\"`2`\", file, program], which reads the file. See README, \"Porting a script\".";

Protect[DefineBackend];

(*
  MergeTables - a table over the one it builds on, key by key.
  Where both hold a table under a key the two are merged in turn, which
  ends at a formatter, so stating one storage of one mode leaves every
  other key of the base in place. Anywhere else the later value stands.
*)
MergeTables[base_Association, table_Association] :=
  Merge[{base, table}, If[MatchQ[#, {_Association, _Association}], MergeTables @@ #, Last[#]]&];

(*
  RegisteredTable - the table DefineBackend was given under a name, or None.
  A name that is not registered may be a backend of Generato whose file has
  not been read yet, so the file is read and the name is looked up again. A
  script selects a backend by its name and imports no file; one it registers
  itself is found first.
*)
RegisteredTable[name_String] :=
  Module[{file = BackendFile[name]},
    If[!KeyExistsQ[$Backends, name] && FileExistsQ[file],
      Block[{$ReadingBackendFile = True}, Get[file]];
      If[!KeyExistsQ[$Backends, name],
        Stop[ResolveBackend::EFile, name, file]
      ]
    ];
    Lookup[$Backends, name, None]
  ];

ResolveBackend[name_String] :=
  ResolveBackend[name, {}];

(* extending: the names on the way here, so a backend that extends itself stops *)
ResolveBackend[name_String, extending_List] :=
  Module[{table = RegisteredTable[name], base},
    If[table === None,
      Stop[ResolveBackend::EUnknown, name, Keys[$Backends], BackendFile[name]]
    ];
    If[MemberQ[extending, name],
      Stop[ResolveBackend::ECycle, name, Append[extending, name]]
    ];
    base =
      If[KeyExistsQ[table, "Extends"],
        ResolveBackend[table["Extends"], Append[extending, name]]
        ,
        $BackendDefaults
      ];
    Append[MergeTables[base, KeyDrop[table, "Extends"]], "Name" -> name]
  ];

ResolveBackend::EUnknown = "No backend is registered as \"`1`\", and Generato has no file `3` for it. DefineBackend[name, table] registers one; registered are `2`.";

ResolveBackend::EFile = "The file `2` does not register a backend named \"`1`\". The file of a backend is one DefineBackend[\"`1`\", table] call.";

ResolveBackend::ECycle = "Backend \"`1`\" extends itself: `2`.";

Protect[ResolveBackend];

(*
  What a table accepts is what it has keys for. AcceptedModes and
  FindFormatter are the one statement of how a key is looked up: Render
  reads a formatter through them, and so does whoever checks a program
  before anything is rendered.
*)
AcceptedModes[table_Association, kind_String] :=
  Keys[Lookup[table, kind, <||>]];

(* The formatter for a storage: the one at its key, or the one for any storage *)
FindFormatter[table_Association, kind_String, mode_String, storage_] :=
  With[{bystorage = Lookup[Lookup[table, kind, <||>], mode, <||>]},
    Lookup[bystorage, storage, Lookup[bystorage, All, Missing["NoFormatter", Keys[bystorage]]]]
  ];

Protect[AcceptedModes, FindFormatter];

(*
  Requires - a formatter that reads a relation says so where it is registered:

    "Derivs" -> <|"Temp" -> Requires["DerivativeOf", derivLoad]|>

  The mark is the value at the key, so a table states which of its modes
  need a relation and core names no mode for it. A statement whose
  variable does not declare the relation never reaches the formatter:
  Render stops the run with the rule to add (FormatterProblem below). A
  relation is never read out of a name.

  The mark is also the one place the variable a relation names is asked
  for. A statement carries its record as "Base", or None when that variable
  is not bound, and only a marked formatter reads it: Render stops at a
  statement without the record before it applies one. A formatter that is
  not marked is handed the statement without the key, so it cannot read a
  record that is there in one run and missing in the next, and it prints a
  derivative whose variable is declared and not bound.
*)
(*
  FormatterProblem - what stands between a variable and its formatter, as
  {tag, arguments...} for the message of that tag, or None. It is the one
  statement of what a table asks of a variable: Render stops at it, and
  whoever checks a program before anything is computed collects it.
*)
FormatterProblem[table_Association, kind_, mode_, variable_Association, base_] :=
  Replace[
    FindFormatter[table, kind, mode, variable["Storage"]]
    ,
    {
      Missing["NoFormatter", storages_List] :>
        {
          "EStorage", table["Name"], kind, mode, variable["Head"], variable["Storage"],
          If[storages === {}, "The mode has no formatter.", "The mode is for " <> StringRiffle["\"" <> ToString[#] <> "\""& /@ storages, ", "] <> " storage."]
        },
      Requires[relation_String, _] /; variable["Relation"] =!= relation :>
        {"ERelation", variable["Head"], relation, kind, mode, table["Name"]},
      Requires[relation_String, _] /; !AssociationQ[base] :>
        {"EBase", variable["Head"], relation, variable["Base"], kind, mode, table["Name"]},
      _ -> None
    }
  ];

Render::EStorage = "Backend \"`1`\" has no `2` mode \"`3`\" for `4`, which is bound as \"`5`\" storage. `6`";

Render::ERelation = "`1` declares no `2`, which the `3` mode \"`4`\" of backend \"`5`\" reads. Add `2` -> v to its declaration, where v is the variable it names.";

Render::EBase = "`1` declares `2` -> `3`, which the `4` mode \"`5`\" of backend \"`6`\" reads, and `3` is not bound. Bind `3` with GridTensors, TileTensors or TempTensors.";

Protect[Requires, FormatterProblem];

(*
  LoadsValue, Barrier - a load says what it does to a value at the point
  where it is registered, as Requires says what a formatter reads:

    "In"     -> <|"GridValue" -> LoadsValue[valueLoad]|>
    "Second" -> <|"GridValue" -> Barrier[stencilsSecond]|>

  A load marked with LoadsValue reads the value of a component of a value
  storage into its local, so the component is in scope after it. A load
  marked with Barrier ends with a barrier, across which a value that is
  read later is kept. Both are facts of the text the formatter writes, so
  the table states them on the row, and core names no mode for either: it
  asks LoadEffect of a statement's mode and the storage of its variable.
  A value load can also say whether it declares a mutable local or
  assigns to one. Either counts as a load for placement and barriers.
  A load marked with Declares declares the local of a temporary and
  assigns nothing, so it is no load of a value: the temporary has one
  where a Store assigns it. Without the mark a load of a temporary is
  taken to read its value, as a derivative is read from its stencils.
  A formatter has one mark or none, and a mark other than Requires asks
  nothing of a variable: FormatterProblem above answers None for it.
*)
LoadEffect[table_Association, mode_, storage_] :=
  Replace[
    FindFormatter[table, "Load", mode, storage],
    {LoadsValue[_] | LoadsValue[_, "Mutable" | "Reload"] -> "Value", Barrier[_] -> "Barrier", Declares[_] -> "Declaration", _ -> None}
  ];

ValueLoadRole[table_Association, mode_, storage_] :=
  Replace[FindFormatter[table, "Load", mode, storage], {LoadsValue[_, role : "Mutable" | "Reload"] :> role, _ -> None}];

Protect[LoadsValue, Barrier, Declares, LoadEffect, ValueLoadRole];

(* A formatter marked with Requires is handed the statement, and any other the statement without "Base": its other marks say what it does, and it is applied as one without *)
ApplyFormatter[Requires[_, formatter_], statement_Association] :=
  formatter[statement];

ApplyFormatter[LoadsValue[formatter_, "Mutable" | "Reload"] | (LoadsValue | Barrier | Declares)[formatter_], statement_Association] :=
  formatter[KeyDrop[statement, "Base"]];

ApplyFormatter[formatter_, statement_Association] :=
  formatter[KeyDrop[statement, "Base"]];

RenderStatement[table_Association, line_String] :=
  {line};

RenderStatement[table_Association, statement_Association] :=
  Module[{kind = statement["Kind"], mode = statement["Mode"], variable = Lookup[statement, "Variable", <||>], lines},
    Replace[
      FormatterProblem[table, kind, mode, variable, statement["Base"]],
      {tag_String, arguments___} :> Stop[MessageName[Render, tag], arguments]
    ];
    lines = ApplyFormatter[FindFormatter[table, kind, mode, variable["Storage"]], statement];
    If[!MatchQ[lines, {___String}],
      Stop[Render::ELines, table["Name"], kind, mode, StringTake[ToString[lines, InputForm], UpTo[200]]]
    ];
    lines
  ];

RenderStatement[table_Association, statement_] :=
  Stop[Render::EStatement, StringTake[ToString[statement, InputForm], UpTo[200]]];

Render[table_Association, statements_List] :=
  Join @@ (RenderStatement[table, #]& /@ statements);

Render::ELines = "The \"`2`\" formatter of backend \"`1`\" for the mode \"`3`\" returned `4`, which is not a list of lines.";

Render::EStatement = "`1` is not a statement. A statement is a line of text or a record with \"Kind\", \"Mode\" and \"Variable\".";

Protect[Render];

End[];

EndPackage[];
