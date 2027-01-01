(* ::Package:: *)

(* Internals.wl, what each file of src/, codes/ and module/ reads: the table, the check of it, and the writer of agent_docs/generato-internals.md *)

(* (c) Liwei Ji, 11/2026 *)

(*
  wolframscript -script tool/Internals.wl            prints what differs, and exits 1 if anything does
  wolframscript -script tool/Internals.wl --write    writes agent_docs/generato-internals.md

  Nothing of Generato or of xAct is loaded. A file is read as held
  expressions, into a context of its own with only System` on the context
  path, so every symbol a file names without a context is a symbol of that
  context with no definition: a name, which is all that is asked of it.

  The tables below are the part that is written by hand. $Reads is the rule
  for the two directories, where nothing in a file states it, and the rest
  is the prose of the doc; every name the prose gives is checked against the
  sources, so a renamed function is a problem and not a stale sentence.
  Everything else in the doc is read off the sources.
*)

BeginPackage["GeneratoInternals`"];

InternalsReads::usage = "InternalsReads[] returns the rows of reads that are written in tool/Internals.wl: a directory whose files a script reads, to the files of src/ it reads. A file of src/ states its row itself, and has none here.";

InternalsProblems::usage = "InternalsProblems[] returns what in src/, codes/ and module/ differs from the tables of tool/Internals.wl, one line of text per problem, or {} if nothing does.\nInternalsProblems[reads] checks the sources against other written rows.\nInternalsProblems[reads, packages] checks them as if the BeginPackage of each file of packages, the stem of a file of src/ to a list of contexts, named those contexts, or as if the file had no BeginPackage, where its stem goes to None.";

InternalsDoc::usage = "InternalsDoc[] returns the text of agent_docs/generato-internals.md, as the tables and the sources give it.";

InternalsDocFile::usage = "InternalsDocFile[] returns the path of agent_docs/generato-internals.md.";

Begin["`Private`"];

$ThisFile = ExpandFileName[$InputFileName];

$Root = ParentDirectory[DirectoryName[$ThisFile]];

InternalsDocFile[] :=
  FileNameJoin[{$Root, "agent_docs", "generato-internals.md"}];

(*
  $Reads - the rule, where no file states it. A node is the stem of a file
  of src/, or a directory whose files are read while a script runs. A node
  reads the nodes of its row and no other, and a row is stated once, where
  the file has to state it to name a symbol of another file at all:
  - a file with a BeginPackage states its row there, as the contexts it
    names;
  - a file of src/ with none reads the files it loads with Get and the
    files whose context it names. A name it gives without a context is of
    a file it has loaded by then;
  - a directory has its row here. Its files are read with every package on
    the context path, so nothing in them states what they read.
  A node with a BeginPackage or a row here names a symbol another file
  exports only if that file is in its row, and names at least one symbol
  of every file in its row. A new arrow is a new context in a BeginPackage
  or in a name, or a new entry here, which is the place to ask whether the
  design rules allow it.
*)
$Reads = <|
  "codes/" -> {"Backend"},
  "module/" -> {"Variable"}
|>;

InternalsReads[] := $Reads;

(* The directories that are nodes, and how deep their files are *)
$Directories = <|"codes/" -> 1, "module/" -> Infinity|>;

(*
  $Owns - what each node owns, in the order the doc lists them. A name in
  backticks is checked: some file must name it.
*)
$Owns = {
  "Failure" -> "`Stop`, the one way a run fails: a message with text, then a throw tagged `GeneratoFailure`, which `Driver.wl` catches.",
  "Context" -> "the user configuration and nothing else: a key is one `defineConfig` call, which makes its getter and its setter.",
  "Variable" -> "declare. A var spec becomes a variable record, whole (`ParseVar`, with the shape a relation gives it), and a declaration (`DefineTensor`) gives xAct its tensor and stores it. What names a declared variable reads the head of its var (`VarHead`) and no record, and whether a var is a var spec is an answer (`VarProblem`) that `VarHead` and `ParseVar` stop at; the one store of the records, what is asked of it (`BoundQ`, `BaseRecord`, `RelatedVariables`, `BoundVariables`, `BoundValues`) and the index-letter rule (`Is3DAbstractIndex`) are here.",
  "Component" -> "bind. A variable, declared here if it is not yet, gets its storage, its chart and one record per independent component, and xAct gets the value of each component. A value storage (`GridValues`, `TileValues`) is a grid or a tile whose value at the point is a local: its components keep the symbol of the local. It keeps no store: a binding is written through `RecordBinding`, and the one thing asked here is a component of a bound variable (`FindComponent`).",
  "Equation" -> "the equations and their right-hand sides. The one store of the equations is here, with its one writer (`SetRules`, which `SetEQN` and `SetEQNDelayed` call) and what is asked of it: whether one is set (`EquationSetQ`), its symbol (`RHSOf`), the right-hand side of one component (`ComputeRHSValue`) and the equation read from right to left (`ContractionRule`). An equation that `SetEQN` is given a stage table for is set in parts, each term at the last of the stages of what it reads: the parts are a second store, which shares no key with the first, with its one writer (`SetParts`) and what is asked of it: the stages of an equation (`EquationStages`), the equations that have parts (`StagedEquations`) and the value of one part of one component (`ComputePartValue`). `OpenParts` is the one grammar of what a right-hand side may hold. It reads no record and no key of the configuration: the chart, the suffix name, whether to simplify and the values are arguments.",
  "Backend" -> "what a backend is: the registry (`DefineBackend`, `ResolveBackend`), the lookup of a formatter, the marks a table puts on one (`Requires`, `LoadsValue`, `Barrier`, `Declares`) with what is asked of them (`FormatterProblem`, `LoadEffect`, `ValueLoadRole`), the formatters, the text of a right-hand side (`RHSText`) and the layout rule (`IndexSuffix`) that backends share, and `Render`, which turns statements into lines. It is the one place that says where `codes/` is, and it names no backend.",
  "Emit" -> "the one write: the text of a file is whole (`FileText`: its header, the lines `Emit` is given and its footer, from the configuration `Emit` is handed) before the file is opened, and a file that cannot be opened stops the run. The second line of the header is how `Driver.wl` knows a generated file. Under `\"CheckOnly\"` nothing is written where the file goes: the file that is there is held to the bytes a write of the text gives (`CompareFile`), and one that differs, or is not there, stops the run.",
  "Program" -> "the program as a value, whose nodes `Load`, `Store`, `Contribution` and `Field` are inert, and the three things a script asks of it: `Generate`, which writes the file and is drawn above, `StageTable`, which returns the stage table of a program, and `OrderedStages`, which returns the stages a script keeps by name in the order it states and stops unless that order names every stage once. A stage of the kernel is an element of a program, a block: a rule from its name to its nodes, or an association of such rules. `ProgramBlocks` keeps each block as a pair of its name and nodes. A `Contribution` without a stage gets the name of its block. `ExpandParts` replaces `Contribution[All]` within each block before binding. `ReloadProblems` checks that each reload follows a mutable declaration of its component. `StageTable` reads the same blocks, the table of the backend and the records, and no equation: it returns the heads that first come into scope at each stage, without those `Dropped` names, which is the stage table `SetEQN` is given. A `Contribution` node stores one part of an equation that is set in parts, and binds to a Store node: the place of its stage among the stages of the equation says which variable it assigns to, with which mode, and whether the sum so far is added (`PartPlace`), and the variable an equation is summed in is the one that declares `SumOf` of its head. The parts the program stores of each component are held to the stages of its equation with the nodes (`PartProblems`). A `Field` node stands for the loads of one component of a field and of what is read from its stencils, and `ExpandField` puts them in its place before a node is bound: the variables are those that declare a relation to the field, and the modes are those the table of the backend names under `\"Field\"`. Once the right-hand sides are evaluated the statements of each node are held to the order of the nodes (`ReadProblems`): what a node stores or loads is read after that node, and a sum after its last part. Lowering ends with the loads of the value storages, each put before the first statement that reads its component (`PlaceValueLoads`). What the statements then keep across the barriers of the backend (`KeptAcrossBarriers`) is held to what the script states on the call, and a program that keeps anything else stops before it is rendered. It writes no text of the target code, and the names of the removed surface stay defined here, each only to stop the run (`RemovedName`).",
  "Stencil" -> "finite-difference stencils: their sample points, their coefficients, and the names of grid functions at stencil points.",
  "Driver" -> "what the Generato wrapper runs, one kernel per script. `RunScript` removes the file an earlier run of the script generated (`ClearStaleOutput`), unless the wrapper was given `--check` and set `GENERATO_CHECK`, runs the script and catches every ending, and the exit status is 1 at any ending but the end of the script. Nothing else in `src/` ends the kernel, and it loads no other file of `src/`: the script does.",
  "Generato" -> "the loader: it reads the files of `src/` in the order given under the stack, and sets the options of xAct.",
  "codes/" -> "one file per backend, and a file is one `DefineBackend` call and assigns no symbol. A formatter takes one statement, returns its lines and calls no getter. A table may also name the loads of a field, under `\"Field\"`. The tables are at the end of this file.",
  "module/" -> "reusable physics: tensors and equations. A file declares with `DefTensors` and names no storage, no backend and no output: the script that reads it binds the lists it returns."
};

(*
  $Records - the records a file builds: {node, what the record is, the
  functions that write its fields}. The fields of each function are read
  off its definitions.
*)
$Records = {
  {"Variable", "the variable record, one per declared variable", {"ParseVar", "RecordBinding"}},
  {"Component", "the component record, one per independent component of a bound variable", {"NewComponentRecord", "ComponentSplits"}},
  {"Program", "the bound node, a node as the check read it", {"ParseNode", "BindNode", "BindPart"}},
  {"Program", "the statement, what a formatter is handed", {"LoadStatement", "StoreStatement", "PartStatement", "PlaceValueLoads"}}
};

(* What xAct is given to hold, by the function of xAct that writes it *)
$xActWrites = {
  "DefTensor" -> "the tensor of a variable",
  "ComponentValue" -> "the value of each component of a bound variable, its C expression or 0, which is what xAct puts in the place of a component when a right-hand side is evaluated",
  "IndexSet" -> "the rules of an equation, on the symbol the store keeps for it",
  "IndexSetDelayed" -> "the rules of an equation whose right-hand side is held, on the symbol the store keeps for it"
};

(*
  $Flows - the runs the doc draws. A step is {number, from, to, what}:
  what is a list of symbols, each checked (from names it, and to exports it,
  or to is xAct), or a line of text, which is not checked. A node that is
  no file of src/ and no directory is one of $Outsiders.
*)
$Outsiders = <|"xAct" -> "xAct", "file" -> "the output file"|>;

$Flows = {
  <|
    "Title" -> "One Generate call",
    "Steps" -> {
      {1, "Program", "Backend", {"ResolveBackend"}},
      {2, "Backend", "codes/", "Get"},
      {2, "codes/", "Backend", {"DefineBackend"}},
      {3, "Program", "Backend", {"AcceptedModes", "FormatterProblem", "ValueLoadRole"}},
      {3, "Program", "Variable", {"RelatedVariables", "VarProblem", "VarHead", "DeclaredVariable", "BoundQ", "BaseRecord"}},
      {3, "Program", "Component", {"FindComponent"}},
      {3, "Program", "Equation", {"EquationSetQ", "EquationStages", "StagedEquations"}},
      {4, "Program", "Context", {"GetConfiguration"}},
      {4, "Program", "Variable", {"BoundValues", "BoundVariables"}},
      {5, "Program", "Equation", {"ComputeRHSValue", "ComputePartValue", "NonCParts"}},
      {5, "Program", "Backend", {"LoadEffect"}},
      {6, "Program", "Backend", {"Render"}},
      {6, "Backend", "codes/", "a formatter, on one statement"},
      {7, "Program", "Emit", {"Emit"}},
      {7, "Emit", "file", "the whole text, once"}
    },
    "Notes" -> {
      "1 and 2: a backend is selected by its name, and its file is read the first time the name is resolved",
      "3 is the check. Each block keeps its name while `Field` expands into loads and `Contribution[All]` expands into the parts left in that block. The blocks are flattened for binding against the backend and the records. Each reload requires an earlier mutable declaration of its component. All problems are reported before any equation is evaluated. A `Contribution` node is bound to the Store its place among the stages of its equation gives it, and the parts the program stores of each component are held to those stages: a part that is left out, stored twice or out of their order is a problem of the component",
      "4: the configuration, the values of the bound variables and the components of the value storages are read once",
      "5 is lowering: one statement per component, the same for every backend. A right-hand side is evaluated here, that of a part with the sum it carries, and the run stops at one that holds what is no C code. It stops too where a statement reads what a later node stores or loads, or a sum before its last part, and names the two nodes with their stages. A component of a value storage then gets its load, before the first statement that reads it, unless a load that the table marks with `LoadsValue` stands before. A load that the table marks with `Barrier` is a barrier, and the run stops if what the statements keep across the barriers is not what the option `KeptAcrossBarriers` of the call states",
      "6: `Render` hands a statement to the formatter at its kind, its mode and the storage of its variable, and a formatter reads nothing else",
      "7 is the only write, so a run that stops anywhere leaves no file"
    }
  |>
};

(* ------------------------------------------------------------------ *)
(* Reading the sources                                                 *)
(* ------------------------------------------------------------------ *)

$Scratch = "GeneratoInternals`Scratch`";

(* A statement that ends in ";" is read as CompoundExpression[statement, Null]: the statements are what is kept *)
Statements[Hold[CompoundExpression[statements___]]] :=
  Catenate[Statements /@ List @@ (Hold /@ Hold[statements])];

Statements[Hold[Null]] :=
  {};

Statements[held_Hold] :=
  {held};

ReadHeld[file_String] :=
  Block[{$Context = $Scratch, $ContextPath = {"System`"}},
    Catenate[Statements /@ ReadList[file, Hold[Expression]]]
  ];

ScratchQ[context_String] :=
  StringStartsQ[context, $Scratch];

(* The symbol of the scratch context a file names by name: it has no definition *)
ScratchSymbol[name_String] :=
  Symbol[$Scratch <> name];

(* Every symbol of an expression, as {context, name} *)
SymbolsIn[expr_] :=
  DeleteDuplicates[Cases[expr, s_Symbol :> {Context[s], SymbolName[Unevaluated[s]]}, {0, Infinity}, Heads -> True]];

(* The names an expression gives without a context *)
NamesIn[expr_] :=
  Cases[SymbolsIn[expr], {_?ScratchQ, name_} :> name];

(* The symbols an expression names by a context of Generato, as {context, name} *)
ExplicitIn[expr_] :=
  Cases[SymbolsIn[expr], {context_ /; StringStartsQ[context, "Generato`"], name_} :> {context, name}];

(* {context, needs} of the BeginPackage of a file, None if it has none, $Failed if it has two that differ *)
PackageIn[held_] :=
  Replace[
    DeleteDuplicates[Cases[held, HoldPattern[BeginPackage[context_String, needs : {___String} : {}]] :> {context, needs}, Infinity]],
    {{one_} :> one, {} -> None, _ -> $Failed}
  ];

(* The name a definition is of: the head of its left-hand side, if that is a symbol of the file *)
LhsName[Hold[Verbatim[Condition][lhs_, _]]] :=
  LhsName[Hold[lhs]];

LhsName[Hold[Verbatim[HoldPattern][lhs_]]] :=
  LhsName[Hold[lhs]];

LhsName[Hold[s_Symbol]] :=
  If[ScratchQ[Context[s]], SymbolName[Unevaluated[s]], None];

LhsName[Hold[s_Symbol[___]]] :=
  If[ScratchQ[Context[s]], SymbolName[Unevaluated[s]], None];

LhsName[_] :=
  None;

DefinitionName[Hold[(Set | SetDelayed)[lhs_, _]]] :=
  LhsName[Hold[lhs]];

DefinitionName[_] :=
  None;

(* The keys of the user configuration a file declares: its defineConfig calls *)
ConfigIn[held_] :=
  Cases[
    held,
    HoldPattern[Hold[h_Symbol[key_String, getter_Symbol, setter_Symbol, default_, _, _String]]] /; SymbolName[Unevaluated[h]] === "defineConfig" :>
      <|
        "Key" -> key,
        "Getter" -> SymbolName[Unevaluated[getter]],
        "Setter" -> SymbolName[Unevaluated[setter]],
        "Default" -> ToString[Unevaluated[default], InputForm]
      |>
  ];

ConfigCallQ[Hold[h_Symbol[_String, _Symbol, _Symbol, _, _, _String]]] :=
  SymbolName[Unevaluated[h]] === "defineConfig";

ConfigCallQ[_] :=
  False;

(*
  What a file is, as far as this tool asks. "Definitions" is name -> the
  held top-level definitions of the name, and "Loose" the top-level
  expressions that define nothing, which run as the file loads. "Exports"
  is what another file may name: a symbol with a usage, and the getter and
  the setter of a key.
*)
FileFacts[file_String] :=
  Module[{held = ReadHeld[file], grouped, config},
    grouped = GroupBy[held, DefinitionName];
    config = ConfigIn[held];
    <|
      "File" -> file,
      "Held" -> held,
      "Names" -> NamesIn[held],
      "Explicit" -> ExplicitIn[held],
      "Package" -> PackageIn[held],
      "Definitions" -> KeyDrop[grouped, None],
      "Loose" -> Select[Lookup[grouped, None, {}], !ConfigCallQ[#]&],
      "Config" -> config,
      "Exports" ->
        DeleteDuplicates[
          Join[
            Cases[held, HoldPattern[Hold[Set[MessageName[s_Symbol, "usage"], _]]] :> SymbolName[Unevaluated[s]]],
            Catenate[{#["Getter"], #["Setter"]}& /@ config]
          ]
        ]
    |>
  ];

(* The nodes: stem -> the file of src/, and directory -> its files *)
NodeFiles[] :=
  Join[
    Association[(FileBaseName[#] -> {#})& /@ FileNames["*.wl", FileNameJoin[{$Root, "src"}]]],
    Association[KeyValueMap[#1 -> FileNames["*.wl", FileNameJoin[{$Root, StringDrop[#1, -1]}], #2]&, $Directories]]
  ];

ReadFacts[] :=
  With[{nodes = NodeFiles[]},
    <|"Nodes" -> nodes, "Files" -> AssociationMap[FileFacts, Catenate[Values[nodes]]]|>
  ];

DirectoryQ0[node_String] :=
  KeyExistsQ[$Directories, node];

(* The stems of src/ *)
Stems[facts_] :=
  Select[Keys[facts["Nodes"]], !DirectoryQ0[#]&];

StemFacts[facts_, stem_String] :=
  facts["Files", First[facts["Nodes", stem]]];

ExportsOf[facts_, stem_String] :=
  StemFacts[facts, stem]["Exports"];

PackageContext[stem_String] :=
  "Generato`" <> stem <> "`";

(* The file as the doc and a message name it *)
ShownFile[facts_, file_String] :=
  With[{node = SelectFirst[Keys[facts["Nodes"]], MemberQ[facts["Nodes", #], file]&]},
    If[DirectoryQ0[node], node <> FileNameTake[file], FileNameTake[file]]
  ];

PathOf[facts_, file_String] :=
  With[{node = SelectFirst[Keys[facts["Nodes"]], MemberQ[facts["Nodes", #], file]&]},
    If[DirectoryQ0[node], node <> FileNameTake[file], "src/" <> FileNameTake[file]]
  ];

NodeShown[node_String] :=
  If[DirectoryQ0[node] || KeyExistsQ[$Outsiders, node], node, node <> ".wl"];

(* The files statements read with Get as they run, in their order: a Get inside a definition is not one *)
LoadsOf[held_List] :=
  Cases[held, HoldPattern[Hold[Get[file_String]]] :> FileBaseName[file]];

(* The files of src/ that Generato.wl reads, in its order *)
LoadOrder[facts_] :=
  If[KeyExistsQ[facts["Nodes"], "Generato"],
    LoadsOf[StemFacts[facts, "Generato"]["Held"]],
    {}
  ];

(*
  UsesOfFile - what a file names of each other file of src/: stem -> the
  exports of the stem it names, in the order the stem declares them. A name
  given by the context of a package counts like one given without.
*)
UsesOfFile[facts_, file_String] :=
  Module[{own = facts["Files", file], named},
    DeleteCases[
      Association[
        Function[stem,
          named = Join[own["Names"], Cases[own["Explicit"], {PackageContext[stem], name_} :> name]];
          stem -> Select[ExportsOf[facts, stem], MemberQ[named, #]&]
        ] /@ Select[Stems[facts], facts["Nodes", #] =!= {file}&]
      ],
      {}
    ]
  ];

UsesOfNode[facts_, node_String] :=
  Merge[UsesOfFile[facts, #]& /@ facts["Nodes", node], Union @@ #&];

(* The same, with the names of each stem in the order it declares them *)
OrderedUses[facts_, node_String] :=
  With[{uses = UsesOfNode[facts, node]},
    Association[
      Function[stem, stem -> Select[ExportsOf[facts, stem], Function[name, MemberQ[uses[stem], name]]]] /@
        Select[OrderedStems[facts], Function[stem, KeyExistsQ[uses, stem]]]
    ]
  ];

(* ------------------------------------------------------------------ *)
(* Text                                                                *)
(* ------------------------------------------------------------------ *)

Ticked[name_String] :=
  "`" <> name <> "`";

Listed[{}] := "";

Listed[{one_}] := one;

Listed[items_List] :=
  StringRiffle[Most[items], ", "] <> " and " <> Last[items];

(* ------------------------------------------------------------------ *)
(* The check                                                           *)
(* ------------------------------------------------------------------ *)

$TableText = "$Reads in tool/Internals.wl";

(* A context a BeginPackage names, as a node. "xAct" stands for the contexts of xAct, which only a BeginPackage states *)
NeedNode[context_String] :=
  Which[
    StringStartsQ[context, "xAct`"], "xAct",
    StringMatchQ[context, "Generato`" ~~ Except["`"].. ~~ "`"], StringTake[context, {10, -2}],
    True, context
  ];

(* A node whose file has a BeginPackage, which states what the file reads *)
PackageQ[facts_, node_String] :=
  MemberQ[Stems[facts], node] && StemFacts[facts, node]["Package"] =!= None;

(* The row of such a node: the nodes of the contexts its BeginPackage names *)
PackageRow[facts_, stem_String] :=
  Replace[StemFacts[facts, stem]["Package"], {{_, needs_List} :> DeleteDuplicates[NeedNode /@ needs], _ -> {}}];

(* The row of a file of src/ with no BeginPackage: the files it loads, and the files whose context it names *)
FileRow[facts_, stem_String] :=
  With[{own = StemFacts[facts, stem]},
    DeleteDuplicates[
      Join[
        LoadsOf[own["Held"]],
        Select[DeleteCases[Stems[facts], stem], MemberQ[own["Explicit"][[All, 1]], PackageContext[#]]&]
      ]
    ]
  ];

(* Every row: the written ones, and the one each file of src/ states *)
Rows[facts_, written_] :=
  Join[written, AssociationMap[If[PackageQ[facts, #], PackageRow[facts, #], FileRow[facts, #]]&, Stems[facts]]];

(* Where the row of a node is stated *)
Stated[facts_, node_String] :=
  Which[
    PackageQ[facts, node], "the BeginPackage of src/" <> node <> ".wl",
    MemberQ[Stems[facts], node], "src/" <> node <> ".wl",
    True, "the row " <> node <> " of " <> $TableText
  ];

(* A directory has a written row and a file of src/ has none, and a row reads files of src/, or xAct if a BeginPackage states it *)
RowProblems[facts_, written_] :=
  Join[
    ("No row of " <> $TableText <> " is for " <> # <> ". Give it one: the nodes it reads.")& /@ Complement[Select[Keys[facts["Nodes"]], DirectoryQ0], Keys[written]],
    ("The row " <> # <> " of " <> $TableText <> " is for no file.")& /@ Complement[Keys[written], Keys[facts["Nodes"]]],
    ("The row " <> # <> " of " <> $TableText <> " is for a file " <>
      If[PackageQ[facts, #],
        "with a BeginPackage, which states what the file reads",
        "of src/, which states what it reads in the files it loads and the contexts it names"
      ] <> ". Take the row out.")& /@ Intersection[Keys[written], Stems[facts]],
    Catenate[
      KeyValueMap[
        Function[{node, row},
          (# <> ", which " <> Stated[facts, node] <> " reads, is no file of src/.")& /@ Complement[row, Stems[facts], If[PackageQ[facts, node], {"xAct"}, {}]]
        ],
        Rows[facts, written]
      ]
    ]
  ];

(* A file of src/ with a BeginPackage is the package of its name *)
PackageProblems[facts_] :=
  Catenate[
    Function[stem,
      With[{package = StemFacts[facts, stem]["Package"], path = "src/" <> stem <> ".wl"},
        Which[
          package === $Failed,
            {path <> " has two BeginPackage calls that differ."}
          ,
          package =!= None && First[package] =!= PackageContext[stem],
            {path <> " is the package " <> First[package] <> ". A file of src/ is the package " <> PackageContext[stem] <> "."}
          ,
          True,
            {}
        ]
      ]
    ] /@ Stems[facts]
  ];

(* A node with a BeginPackage or a written row names the exports of the files of its row, and of no other *)
UseProblems[facts_, reads_] :=
  Catenate[
    Function[node,
      With[{row = DeleteCases[reads[node], "xAct"], stated = Stated[facts, node]},
        Join[
          Catenate[
            Function[file,
              KeyValueMap[
                Function[{stem, names},
                  If[MemberQ[row, stem],
                    Nothing,
                    PathOf[facts, file] <> " names " <> Listed[names] <> ", which " <> stem <> ".wl exports, and " <> stated <> " does not read " <> stem <> ". Do without it, or add the arrow there."
                  ]
                ],
                UsesOfFile[facts, file]
              ]
            ] /@ facts["Nodes", node]
          ],
          (NodeShown[node] <> " names nothing " <> # <> ".wl exports, and " <> stated <> " reads " <> # <> ". Take the arrow out.")& /@
            Complement[Intersection[row, Stems[facts]], Keys[UsesOfNode[facts, node]]]
        ]
      ]
    ] /@ Select[Intersection[Keys[facts["Nodes"]], Keys[reads]], DirectoryQ0[#] || PackageQ[facts, #]&]
  ];

(*
  A file of src/ with no BeginPackage names a symbol of another file
  without a context only after it has loaded that file, which puts the
  package on the context path. Before that the name is a new symbol of the
  context the file is read in, with no message. BareUses takes the
  statements in the order of the file: stem -> the exports of the stem
  that are named without a context where the stem is not loaded.
*)
BareUses[facts_, stem_String] :=
  Module[{loaded = {}, bare = <||>},
    Scan[
      Function[statement,
        With[{names = NamesIn[statement]},
          Scan[
            Function[other, bare[other] = Join[Lookup[bare, other, {}], names]],
            Complement[Stems[facts], loaded, {stem}]
          ]
        ];
        loaded = Join[loaded, LoadsOf[{statement}]]
      ],
      StemFacts[facts, stem]["Held"]
    ];
    DeleteCases[Association[KeyValueMap[#1 -> Select[ExportsOf[facts, #1], Function[name, MemberQ[#2, name]]]&, bare]], {}]
  ];

BareProblems[facts_] :=
  Catenate[
    Function[stem,
      KeyValueMap[
        ("src/" <> stem <> ".wl names " <> Listed[#2] <> " with no context, which " <> #1 <> ".wl exports, and has not loaded " <> #1 <> ".wl. Give the context, " <> PackageContext[#1] <> ", or load the file first.")&,
        BareUses[facts, stem]
      ]
    ] /@ Select[Stems[facts], !PackageQ[facts, #]&]
  ];

(*
  A name given by its context. A file with a BeginPackage, and a file a
  script reads, names another file through the context path, so it gives no
  context. A file of src/ with no BeginPackage states an arrow so: it may
  name its own context and the exports of a package.
*)
ExplicitProblems[facts_] :=
  Catenate[
    KeyValueMap[
      Function[{node, files},
        Catenate[
          Function[file,
            With[{own = facts["Files", file], path = PathOf[facts, file]},
              Function[{context, name},
                With[{stem = SelectFirst[Stems[facts], PackageContext[#] === context&]},
                  Which[
                    !DirectoryQ0[node] && context === PackageContext[node],
                      Nothing
                    ,
                    MissingQ[stem] || !MemberQ[ExportsOf[facts, stem], name],
                      path <> " names " <> context <> name <> ", which no file of src/ exports. A file names what another exports, and nothing private."
                    ,
                    DirectoryQ0[node] || own["Package"] =!= None,
                      path <> " names " <> name <> " by its context, " <> context <> ". Name it without: a file reads another through its BeginPackage, or as a script does."
                    ,
                    True,
                      Nothing
                  ]
                ]
              ] @@@ own["Explicit"]
            ]
          ] /@ files
        ]
      ],
      facts["Nodes"]
    ]
  ];

(* Generato.wl reads every package of src/ once, each after the files it reads *)
LoadProblems[facts_, reads_] :=
  Module[{order = LoadOrder[facts], packages},
    packages = Select[Stems[facts], StemFacts[facts, #]["Package"] =!= None&];
    Join[
      If[Sort[order] =!= Sort[packages],
        {"src/Generato.wl reads " <> Listed[order] <> ", and the packages of src/ are " <> Listed[packages] <> ". The loader reads each once."},
        {}
      ],
      Catenate[
        MapIndexed[
          Function[{stem, position},
            ("src/Generato.wl reads " <> stem <> ".wl before " <> # <> ".wl, which " <> stem <> ".wl reads.")& /@
              Complement[Intersection[Lookup[reads, stem, {}], Stems[facts]], Take[order, First[position] - 1]]
          ],
          order
        ]
      ]
    ]
  ];

(* A name is exported once *)
ExportProblems[facts_] :=
  KeyValueMap[
    (Listed[(# <> ".wl")& /@ #2] <> " both export " <> #1 <> ".")&,
    Select[GroupBy[Catenate[Function[stem, {#, stem}& /@ ExportsOf[facts, stem]] /@ Stems[facts]], First -> Last], Length[#] > 1&]
  ];

(*
  The table of a backend, as its file states it. A formatter is a name, or
  a name with one mark: Requires, with the relation it reads, or under
  "Load" one of $LoadEffects, which says what the load does to a value at
  the point. The table is held, so the names are symbols with no definition
  and the table evaluates to itself.
*)
BackendCalls[held_] :=
  With[{define = ScratchSymbol["DefineBackend"]},
    Cases[held, HoldPattern[define[name_String, table_]] :> {name, table}, Infinity]
  ];

(* The marks of a load, each with what the doc says a load so marked does *)
$LoadEffects = <|"LoadsValue" -> "loads the value", "Barrier" -> "ends with a barrier", "Declares" -> "declares, assigns nothing"|>;

(* {formatter, relation, what the load does} of a cell under a kind, or $Failed if it is none *)
FormatterCell[kind_String, formatter_Symbol] :=
  {SymbolName[formatter], "", ""};

FormatterCell[kind_String, mark_Symbol[relation_String, formatter_Symbol]] /; SymbolName[mark] === "Requires" :=
  {SymbolName[formatter], relation, ""};

FormatterCell["Load", mark_Symbol[formatter_Symbol]] /; KeyExistsQ[$LoadEffects, SymbolName[mark]] :=
  {SymbolName[formatter], "", $LoadEffects[SymbolName[mark]]};

FormatterCell["Load", mark_Symbol[formatter_Symbol, role : "Mutable" | "Reload"]] /; SymbolName[mark] === "LoadsValue" :=
  {SymbolName[formatter], "", If[role === "Mutable", "loads into a new mutable local", "reloads a mutable local"]};

FormatterCell[_, _] :=
  $Failed;

(* The keys of a table that are no kind of statement: under them is no formatter, and they have no row *)
$NoKind = {"Extends", "Field"};

(* {kind, mode, storage, formatter, relation, what the load does} for each formatter of a table, or $Failed if it is no literal table *)
TableRows[table_] :=
  If[
    AssociationQ[table] &&
    AllTrue[Keys[KeyDrop[table, $NoKind]], StringQ] &&
    AllTrue[KeyDrop[table, $NoKind], AssociationQ[#] && AllTrue[#, AssociationQ]&]
    ,
    With[
      {
        rows =
          Catenate[
            KeyValueMap[
              Function[{kind, modes},
                Catenate[
                  KeyValueMap[
                    Function[{mode, storages},
                      KeyValueMap[{kind, mode, If[#1 === All, "any", ToString[#1]], FormatterCell[kind, #2]}&, storages]
                    ],
                    modes
                  ]
                ]
              ],
              KeyDrop[table, $NoKind]
            ]
          ]
      },
      If[MemberQ[Last /@ rows, $Failed], $Failed, Flatten /@ rows]
    ]
    ,
    $Failed
  ];

(*
  The key "Field" of a table: the loads of a field, by what each is for. A
  role is a key of $FieldRoles, and what it names is modes of "Load" and no
  formatter: one mode, or two for the stencils of a component, without and
  with its second derivatives. A table states what differs from the one it
  extends, so it may state some of the roles.
  FieldModes is role -> the modes it names, <||> for a table without the
  key, or $Failed if the key is of another shape.
*)
$FieldRoles = <|"Stencils" -> {_String, _String}, "Derivative" -> _String, "Dissipation" -> _String|>;

FieldModes[table_] :=
  With[{field = If[AssociationQ[table], Lookup[table, "Field", <||>], $Failed]},
    If[AssociationQ[field] && AllTrue[Keys[field], KeyExistsQ[$FieldRoles, #]&] && AllTrue[Keys[field], MatchQ[field[#], $FieldRoles[#]]&],
      Flatten[{#}]& /@ field
      ,
      $Failed
    ]
  ];

(*
  The modes of "Load" a backend has: those its table states, and those of
  the backend it extends, which the merged table has too. tables is the
  name of each backend of codes/ to its table, and a name that is none of
  them has no mode here. extending is the names on the way, so a backend
  that extends itself ends.
*)
LoadModes[tables_Association, name_, extending_List : {}] :=
  With[{table = Lookup[tables, name, <||>]},
    If[!AssociationQ[table] || MemberQ[extending, name],
      {}
      ,
      Union[
        Replace[Lookup[table, "Load", <||>], {modes_Association :> Keys[modes], _ -> {}}],
        If[KeyExistsQ[table, "Extends"], LoadModes[tables, table["Extends"], Append[extending, name]], {}]
      ]
    ]
  ];

(* What the "Field" of the backend of a name is not: of the shape above, with every mode it names a mode of "Load" of the backend *)
FieldProblems[tables_Association, name_String, path_String] :=
  With[{field = FieldModes[tables[name]]},
    If[field === $Failed,
      {path <> ": \"Field\" is not written out as role -> mode, where a role is \"Stencils\", with a list of two modes, or \"Derivative\" or \"Dissipation\", with one mode."}
      ,
      (path <> ": \"Field\" names the mode \"" <> # <> "\", and the backend has no \"Load\" mode of that name, in its table or in one it extends.")& /@
        Complement[Union @@ Values[field], LoadModes[tables, name]]
    ]
  ];

DefaultsTable[facts_] :=
  If[KeyExistsQ[facts["Nodes"], "Backend"],
    First[
      Cases[StemFacts[facts, "Backend"]["Held"], HoldPattern[Hold[Set[s_Symbol, table_]]] /; SymbolName[Unevaluated[s]] === "$BackendDefaults" :> table],
      $Failed
    ],
    $Failed
  ];

(* The table of each backend of codes/, by its name: of each file that is one DefineBackend call *)
BackendTables[facts_] :=
  Association[
    Function[file,
      Replace[BackendCalls[facts["Files", file]["Held"]], {{{name_, table_}} :> name -> table, _ -> Nothing}]
    ] /@ Lookup[facts["Nodes"], "codes/", {}]
  ];

(* A file of codes/ is one DefineBackend call, of the name of the file and a table that is written out *)
BackendProblems[facts_] :=
  Join[
    If[TableRows[DefaultsTable[facts]] === $Failed, {"src/Backend.wl: $BackendDefaults is not set to a table that is written out, kind -> mode -> storage -> formatter."}, {}],
    Catenate[
      Function[file,
        With[{calls = BackendCalls[facts["Files", file]["Held"]], path = PathOf[facts, file]},
          Which[
            !MatchQ[calls, {{FileBaseName[file], _}}],
              {path <> " is not one DefineBackend[\"" <> FileBaseName[file] <> "\", table] call: it has " <> ToString[Length[calls]] <> If[calls === {}, "", ", for " <> Listed[calls[[All, 1]]]] <> "."}
            ,
            TableRows[calls[[1, 2]]] === $Failed,
              {path <> ": the table is not written out as kind -> mode -> storage -> formatter, where a formatter is a name, Requires[relation, name], or under \"Load\" LoadsValue[name], LoadsValue[name, \"Mutable\"], LoadsValue[name, \"Reload\"], Barrier[name] or Declares[name]."}
            ,
            True,
              FieldProblems[BackendTables[facts], FileBaseName[file], path]
          ]
        ]
      ] /@ Lookup[facts["Nodes"], "codes/", {}]
    ]
  ];

(* The names in backticks of a line of prose that are symbols, by their shape *)
TickedNames[text_String] :=
  Select[StringCases[text, "`" ~~ name : Except["`"].. ~~ "`" :> name], StringMatchQ[#, RegularExpression["[$A-Za-z][$A-Za-z0-9]*"]]&];

(* The tables of this file that are prose say what the sources say *)
ProseProblems[facts_] :=
  Module[{names = Union @@ (#["Names"]& /@ Values[facts["Files"]]), definedIn},
    definedIn[stem_, name_] := KeyExistsQ[facts["Nodes"], stem] && !DirectoryQ0[stem] && KeyExistsQ[StemFacts[facts, stem]["Definitions"], name];
    Join[
      If[Sort[Keys[$Owns]] =!= Sort[Keys[facts["Nodes"]]],
        {"$Owns in tool/Internals.wl has a row for " <> Listed[Sort[Keys[$Owns]]] <> ", and the nodes are " <> Listed[Sort[Keys[facts["Nodes"]]]] <> "."},
        {}
      ],
      Catenate[
        Function[{node, text},
          ("The row " <> node <> " of $Owns in tool/Internals.wl names " <> # <> ", which no file names.")& /@ Complement[TickedNames[text], names]
        ] @@@ $Owns
      ],
      Catenate[
        Function[{stem, what, builders},
          ("$Records in tool/Internals.wl: " <> # <> " is not defined in " <> stem <> ".wl.")& /@ Select[builders, !definedIn[stem, #]&]
        ] @@@ $Records
      ],
      Catenate[
        Function[flow,
          Join[
            Catenate[
              Function[{number, from, to, what},
                With[{step = "$Flows in tool/Internals.wl, \"" <> flow["Title"] <> "\", step " <> ToString[number] <> " from " <> from <> " to " <> to},
                  Join[
                    (step <> ": " <> # <> " is no node.")& /@ Select[{from, to}, !KeyExistsQ[facts["Nodes"], #] && !KeyExistsQ[$Outsiders, #]&],
                    If[ListQ[what],
                      Join[
                        If[KeyExistsQ[facts["Nodes"], from],
                          (step <> ": " <> NodeShown[from] <> " does not name " <> # <> ".")& /@ Complement[what, Union @@ (facts["Files", #]["Names"]& /@ facts["Nodes", from])],
                          {}
                        ],
                        Which[
                          to === "xAct", {},
                          MemberQ[Stems[facts], to], (step <> ": " <> to <> ".wl does not export " <> # <> ".")& /@ Complement[what, ExportsOf[facts, to]],
                          True, {step <> ": only a file of src/ or xAct is named a symbol of."}
                        ]
                      ],
                      {}
                    ]
                  ]
                ]
              ] @@@ flow["Steps"]
            ],
            ("$Flows in tool/Internals.wl, \"" <> flow["Title"] <> "\": a note names " <> # <> ", which no file names.")& /@ Complement[Union @@ (TickedNames /@ flow["Notes"]), names]
          ]
        ] /@ $Flows
      ],
      ("$xActWrites in tool/Internals.wl: no file names " <> # <> ".")& /@ Complement[Keys[$xActWrites], names]
    ]
  ];

InternalsProblems[] :=
  InternalsProblems[$Reads];

InternalsProblems[written_Association] :=
  InternalsProblems[written, <||>];

InternalsProblems[written_Association, packages_Association] :=
  Module[{facts = WithPackages[ReadFacts[], packages], reads},
    reads = Rows[facts, written];
    Join[
      RowProblems[facts, written],
      PackageProblems[facts],
      UseProblems[facts, reads],
      BareProblems[facts],
      ExplicitProblems[facts],
      LoadProblems[facts, reads],
      ExportProblems[facts],
      BackendProblems[facts],
      ProseProblems[facts]
    ]
  ];

(* The facts as if the BeginPackage of a file named other contexts, or as if the file had none: what a test hands the check, since a row a file states is in no table *)
WithPackages[facts_, packages_Association] :=
  Module[{doctored = facts},
    KeyValueMap[(doctored["Files", First[facts["Nodes", #1]], "Package"] = Replace[#2, needs_List :> {PackageContext[#1], needs}])&, packages];
    doctored
  ];

(* ------------------------------------------------------------------ *)
(* The doc                                                             *)
(* ------------------------------------------------------------------ *)

NodeId[node_String] :=
  ToLowerCase[StringDelete[node, "/"]];

NodeLabel[node_String] :=
  Lookup[$Outsiders, node, NodeShown[node]];

MermaidNode[node_String] :=
  NodeId[node] <> "[\"" <> NodeLabel[node] <> "\"]";

Fenced[lines_List] :=
  Join[{"```mermaid"}, lines, {"```"}];

(* The packages of src/ in load order, then the files of src/ that Generato.wl does not read *)
OrderedStems[facts_] :=
  With[{order = Select[LoadOrder[facts], MemberQ[Stems[facts], #]&]},
    Join[order, Complement[Stems[facts], order, {"Generato"}], Intersection[Stems[facts], {"Generato"}]]
  ];

(* The nodes of the stack: every node but the loader, which reads every file *)
StackNodes[facts_] :=
  Join[Select[Keys[facts["Nodes"]], DirectoryQ0], Reverse[DeleteCases[OrderedStems[facts], "Generato"]]];

StackSection[facts_, reads_] :=
  Module[{nodes = StackNodes[facts], order = LoadOrder[facts], entered, never, loader},
    entered = Union @@ (Keys[UsesOfNode[facts, #]]& /@ nodes);
    never = Select[order, !MemberQ[entered, #]&];
    loader = If[KeyExistsQ[facts["Nodes"], "Generato"], OrderedUses[facts, "Generato"], <||>];
    Join[
      {"## The stack", ""},
      Fenced[
        Join[
          {"flowchart TB"},
          ("  " <> MermaidNode[#])& /@ Select[nodes, DirectoryQ0],
          {"  subgraph src[\"src/\"]"},
          ("    " <> MermaidNode[#])& /@ Select[nodes, !DirectoryQ0[#]&],
          {"  end", "  " <> MermaidNode["xAct"]},
          Catenate[
            Function[node,
              Join[
                KeyValueMap[("  " <> NodeId[node] <> " -- \"" <> StringRiffle[#2, ", "] <> "\" --> " <> NodeId[#1])&, OrderedUses[facts, node]],
                If[MemberQ[Lookup[reads, node, {}], "xAct"], {"  " <> NodeId[node] <> " --> " <> NodeId["xAct"]}, {}]
              ]
            ] /@ nodes
          ]
        ]
      ],
      {
        "",
        "- an arrow is what a file reads, and its label is every symbol of the file it reads that it names. The check refuses a symbol named without an arrow, and an arrow nothing is named along",
        "- `Generato.wl` reads " <> Listed[Ticked[# <> ".wl"]& /@ order] <> ", in that order, each after the files it reads" <>
          If[Length[loader] > 0, ", and names " <> Listed[KeyValueMap[Listed[Ticked /@ #2] <> " of " <> Ticked[#1 <> ".wl"]&, loader]], ""],
        If[never === {}, Nothing, "- no arrow enters " <> Listed[Ticked[# <> ".wl"]& /@ never] <> ": a script names what " <> If[Length[never] == 1, "it exports", "they export"]],
        ""
      }
    ]
  ];

StepLabel[what_List] := StringRiffle[what, ", "];

StepLabel[what_String] := what;

FlowSection[facts_, flow_Association] :=
  Join[
    {"## " <> flow["Title"], ""},
    Fenced[
      Join[
        {"flowchart LR"},
        ("  " <> MermaidNode[#])& /@ DeleteDuplicates[Catenate[flow["Steps"][[All, 2 ;; 3]]]],
        Function[{number, from, to, what},
          "  " <> NodeId[from] <> " -- \"" <> ToString[number] <> " " <> StepLabel[what] <> "\" --> " <> NodeId[to]
        ] @@@ flow["Steps"]
      ]
    ],
    {""},
    ("- " <> #)& /@ flow["Notes"],
    {""}
  ];

(*
  A store is a symbol whose name starts with $ that a file sets as it
  loads. A definition writes it if it assigns it, a key of it, or appends
  to it, and reads it if it names it anywhere else. A store nothing writes
  is a constant, and has no line.
*)
StoreNames[held_] :=
  DeleteDuplicates[
    Cases[held, HoldPattern[Hold[Set[s_Symbol, _]]] /; ScratchQ[Context[s]] && StringStartsQ[SymbolName[Unevaluated[s]], "$"] :> SymbolName[Unevaluated[s]]]
  ];

StripWrites[held_, s_Symbol] :=
  held //. {
    HoldPattern[Set[s, value_]] :> value,
    HoldPattern[Set[s[keys___], value_]] :> {keys, value},
    HoldPattern[(AppendTo | PrependTo | AssociateTo)[s, value_]] :> value
  };

WritesQ[held_, s_Symbol] :=
  StripWrites[held, s] =!= held;

ReadsQ[held_, s_Symbol] :=
  !FreeQ[StripWrites[held, s], s];

StoreLine[facts_, stem_String, store_String] :=
  Module[{own = StemFacts[facts, stem], s = ScratchSymbol[store], definitions, writers, readers, others},
    definitions = KeyDrop[own["Definitions"], store];
    writers = Ticked /@ Keys[Select[definitions, WritesQ[#, s]&]];
    readers = Ticked /@ Keys[Select[definitions, ReadsQ[#, s]&]];
    (* a store another file may name is looked for in every file *)
    others = If[MemberQ[own["Exports"], store], Select[DeleteCases[Keys[facts["Files"]], own["File"]], MemberQ[facts["Files", #]["Names"], store]&], {}];
    writers = Join[writers, Ticked[ShownFile[facts, #]]& /@ Select[others, WritesQ[facts["Files", #]["Held"], s]&]];
    readers = Join[readers, Ticked[ShownFile[facts, #]]& /@ Select[others, ReadsQ[facts["Files", #]["Held"], s]&]];
    If[writers === {},
      Nothing,
      "  - keeps " <> Ticked[store] <> ", written by " <> Listed[writers] <> " and" <>
        If[readers === {}, " read by nothing", " read by " <> Listed[readers]]
    ]
  ];

(* The fields a definition writes: the keys of the associations it builds, and the keys it assigns *)
FieldsOf[definitions_List] :=
  DeleteDuplicates[
    Join[
      Catenate[
        Cases[definitions, HoldPattern[Association[rules___]] :> Cases[Hold[rules], HoldPattern[(Rule | RuleDelayed)[key_String, _]] :> key, {1}], Infinity]
      ],
      Cases[definitions, HoldPattern[Set[_Symbol[key_String], _]] :> key, Infinity]
    ]
  ];

RecordLine[facts_, stem_String, what_String, builders_List] :=
  "  - builds " <> what <> ": " <>
    StringRiffle[
      (Ticked[#] <> " writes " <> Listed[("`\"" <> # <> "\"`")& /@ FieldsOf[Lookup[StemFacts[facts, stem]["Definitions"], #, {}]]])& /@ builders,
      "; "
    ];

xActLines[facts_, stem_String] :=
  With[{definitions = StemFacts[facts, stem]["Definitions"]},
    Function[{write, what},
      With[{callers = Keys[Select[definitions, MemberQ[NamesIn[#], write]&]]},
        If[callers === {}, Nothing, "  - gives xAct " <> what <> ": " <> Ticked[write] <> ", called by " <> Listed[Ticked /@ callers]]
      ]
    ] @@@ $xActWrites
  ];

OwnsSection[facts_] :=
  Join[
    {
      "## What each file owns",
      "",
      "New code goes in the file that owns what it works on. Under a file are the state it keeps, with every function that writes or reads it, the records it builds, with the fields each function writes, and what it gives xAct to hold.",
      ""
    },
    Catenate[
      Function[{node, text},
        Join[
          {"- " <> Ticked[NodeShown[node]] <> ": " <> text},
          If[DirectoryQ0[node] || !KeyExistsQ[facts["Nodes"], node] || node === "Generato",
            {},
            Join[
              StoreLine[facts, node, #]& /@ StoreNames[StemFacts[facts, node]["Held"]],
              (RecordLine[facts, node, #2, #3]&) @@@ Select[$Records, First[#] === node&],
              xActLines[facts, node]
            ]
          ]
        ]
      ] @@@ $Owns
    ],
    {""}
  ];

(* Where a name is named: `f` and `g` in `File.wl`, per file, and the files that name it as they load *)
NamedBy[facts_, test_] :=
  Module[{inDefinitions, loose},
    inDefinitions =
      Function[file,
        With[{callers = Keys[Select[facts["Files", file]["Definitions"], test]]},
          If[callers === {}, Nothing, Listed[Ticked /@ callers] <> " in " <> Ticked[ShownFile[facts, file]]]
        ]
      ] /@ Keys[facts["Files"]];
    loose = Ticked[ShownFile[facts, #]]& /@ Select[Keys[facts["Files"]], test[facts["Files", #]["Loose"]]&];
    {inDefinitions, loose}
  ];

ConfigRow[facts_, key_Association] :=
  Module[{getter, statement, handed, cells},
    getter = NamedBy[facts, Function[held, MemberQ[NamesIn[held], key["Getter"]]]];
    statement = With[{name = key["Key"]}, NamedBy[facts, Function[held, !FreeQ[held, HoldPattern[_["Config", name]]]]]];
    handed = With[{name = key["Key"]}, NamedBy[facts, Function[held, !FreeQ[held, HoldPattern[config_Symbol[name]] /; SymbolName[Unevaluated[config]] === "config"]]]];
    cells =
      Join[
        First[getter],
        If[Last[getter] === {}, {}, {If[Length[Last[getter]] == 1, "as it loads: ", "as they load: "] <> StringRiffle[Last[getter], ", "]}],
        If[Catenate[statement] === {}, {}, {"from a statement: " <> StringRiffle[Catenate[statement], ", "]}],
        If[Catenate[handed] === {}, {}, {"from the configuration it is handed: " <> StringRiffle[Catenate[handed], ", "]}]
      ];
    "| `\"" <> key["Key"] <> "\"` | " <> Ticked[key["Default"]] <> " | " <> If[cells === {}, "nothing here", StringRiffle[cells, "; "]] <> " |"
  ];

ConfigSection[facts_] :=
  Join[
    {
      "## The configuration",
      "",
      "| Key | Default | Read by |",
      "|---|---|---|"
    },
    Catenate[Function[file, ConfigRow[facts, #]& /@ facts["Files", file]["Config"]] /@ Keys[facts["Files"]]],
    {
      "",
      "- a key is one `defineConfig` call in `Context.wl`, and its setter is its one writer",
      "- a key is read where the table says, by its getter. One that is read while a variable is declared or bound is fixed in the record, so setting it afterwards changes nothing for that variable",
      "- `Generate` copies the whole configuration into each statement, once, after the check, and hands the copy to `Emit`. A formatter reads a key from the statement and calls no getter, and what makes a statement or writes the file reads a key from the copy it is handed",
      ""
    }
  ];

(* A role of "Field" with the modes it names, as the table states it *)
FieldRoleText[role_String, modes_List] :=
  Ticked["\"" <> role <> "\" -> " <> If[Length[modes] == 1, "\"" <> First[modes] <> "\"", "{" <> StringRiffle[("\"" <> # <> "\"")& /@ modes, ", "] <> "}"]];

BackendSection[facts_] :=
  Module[{tables},
    tables =
      Join[
        {{"`$BackendDefaults`", DefaultsTable[facts]}},
        Function[file, {"\"" <> FileBaseName[file] <> "\"", First[BackendCalls[facts["Files", file]["Held"]], {"", $Failed}][[2]]}] /@ Lookup[facts["Nodes"], "codes/", {}]
      ];
    Join[
      {
        "## What each backend accepts",
        "",
        "| Backend | Kind | Mode | Storage | Formatter | Relation it requires | What the load does |",
        "|---|---|---|---|---|---|---|"
      },
      Catenate[
        Function[{name, table},
          With[{rows = TableRows[table]},
            If[rows === $Failed,
              {},
              ("| " <> name <> " | " <> #1 <> " | \"" <> #2 <> "\" | " <> #3 <> " | " <> Ticked[#4] <> " | " <> #5 <> " | " <> #6 <> " |"&) @@@ rows
            ]
          ]
        ] @@@ tables
      ],
      {
        "",
        "- a row is a formatter as the file of the backend states it, at kind, mode and storage. The keys of a table are what the backend accepts, and a node whose mode or storage has no key is a problem of the check",
        "- a table is merged over the one it builds on, key by key down to the storage: the backend its `\"Extends\"` names, or `$BackendDefaults`" <>
          With[{extending = Cases[tables, {name_, table_Association} /; KeyExistsQ[table, "Extends"] :> name <> " extends \"" <> ToString[table["Extends"]] <> "\""]},
            If[extending === {}, ". No backend extends another today", ". " <> Listed[extending]]
          ],
        "- a formatter marked with `Requires` reads a relation the variable declares, and only such a formatter is handed the record of the variable the relation names",
        "- a load marked with `LoadsValue` reads the value of a component of a value storage into its local, so `Generate` puts no load of the component after it. `ValueLoadRole` distinguishes a mutable declaration from a reload. A load marked with `Barrier` ends with a barrier, and the variables whose value a program keeps across the barriers of a variable are those the script states with `KeptAcrossBarriers`. A load marked with `Declares` declares the local of a temporary and assigns nothing, so the temporary is in scope where a `Store` assigns it. `LoadEffect` is how `src/` asks, and it names no mode for any of them",
        "- a table may state `\"Field\"`, which names modes of `\"Load\"` and no formatter: the two modes of the stencils of a component of a field, without and with its second derivatives, and the modes of a derivative and of the dissipation that are read from them. `ExpandField` puts the loads of a `Field` node in its place with these modes, so `src/` names none of them" <>
          With[{stating = Cases[tables, {name_, table_Association} /; !MatchQ[FieldModes[table], $Failed | <||>] :> name <> " states " <> Listed[KeyValueMap[FieldRoleText, FieldModes[table]]]]},
            If[stating === {}, ". No backend states it today", ". " <> StringRiffle[stating, "; "]]
          ]
      }
    ]
  ];

InternalsDoc[] :=
  With[{facts = ReadFacts[]},
    StringRiffle[
      Join[
        {
          "# Generato's internals",
          "",
          "`wolframscript -script tool/Internals.wl --write` writes this file, from the tables of `tool/Internals.wl` and from `src/`, `codes/` and `module/`, which it reads without loading them. `wolframscript -script tool/Internals.wl` is the check: it prints what in the sources differs from the tables, and says so if this file is not what it would write. `test/unit/InternalsTests.wl` runs both.",
          ""
        },
        StackSection[facts, Rows[facts, $Reads]],
        Catenate[FlowSection[facts, #]& /@ $Flows],
        OwnsSection[facts],
        ConfigSection[facts],
        BackendSection[facts]
      ],
      "\n"
    ] <> "\n"
  ];

(* ------------------------------------------------------------------ *)
(* Run as a script                                                     *)
(* ------------------------------------------------------------------ *)

CurrentDocQ[] :=
  FileExistsQ[InternalsDocFile[]] && ReadString[InternalsDocFile[]] === InternalsDoc[];

WriteDoc[] :=
  Module[{stream = OpenWrite[InternalsDocFile[], CharacterEncoding -> "UTF-8"]},
    WriteString[stream, InternalsDoc[]];
    Close[stream]
  ];

RunAsScript[arguments_List] :=
  Module[{problems = InternalsProblems[]},
    Scan[Print, problems];
    Which[
      !MatchQ[arguments, {} | {"--write"}],
        Print["Internals.wl takes no argument, or --write."];
        Exit[1]
      ,
      problems =!= {},
        Print[Length[problems], If[Length[problems] == 1, " problem", " problems"], ", and nothing was written."];
        Exit[1]
      ,
      arguments === {"--write"},
        WriteDoc[];
        Print["Wrote ", InternalsDocFile[]]
      ,
      !CurrentDocQ[],
        Print["agent_docs/generato-internals.md is not what the sources give. Write it: wolframscript -script tool/Internals.wl --write"];
        Exit[1]
      ,
      True,
        Print["The sources are what the tables say, and agent_docs/generato-internals.md is current."]
    ]
  ];

End[];

EndPackage[];

(* The file is the script that is run, and not one a test reads *)
If[Length[$ScriptCommandLine] > 0 && ExpandFileName[First[$ScriptCommandLine]] === GeneratoInternals`Private`$ThisFile,
  GeneratoInternals`Private`RunAsScript[Rest[$ScriptCommandLine]]
];
