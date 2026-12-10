(* ::Package:: *)

(* Generato`Program`, a program is a list of nodes, and Generate turns it into a file: check, lower, render, emit *)

(* (c) Liwei Ji, 11/2026 *)

BeginPackage["Generato`Program`", {"Generato`Failure`", "Generato`Context`", "Generato`Variable`", "Generato`Component`", "Generato`Equation`", "Generato`Backend`", "Generato`Emit`"}];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Program`, {2026, 11, 28}"];
  System`Print["------------------------------------------------------------"];
];

Load::usage = "Load[varlist, mode] is a node of a program: it brings the components of the variables of varlist into scope. mode is a string, a key the backend that Generate names has under \"Load\". Load[component, mode] is the node of one component, written in xAct's notation, say gam[{1, -cart}, {2, -cart}]: an independent component of a bound variable. A node is inert: building one generates nothing and changes no state.";

Store::usage = "Store[varlist, mode] is a node of a program: it writes the equations of the components of the variables of varlist. mode is a string, a key the backend that Generate names has under \"Store\". Store[component, mode] is the node of one component, written in xAct's notation, say gam[{1, -cart}, {2, -cart}]: an independent component of a bound variable. Store[varlist, mode, SuffixName -> suffix, ExtraReplaceRules -> rules] takes the suffix name the equations were set with, and rules applied to both sides of each equation. A right-hand side is evaluated in the chart its variable was bound in. A node is inert: building one generates nothing and changes no state.";

ExtraReplaceRules::usage = "ExtraReplaceRules -> rules, an option of Store, is a list of rules applied to the right-hand side of each equation and to what it assigns to. What a rule writes into a right-hand side is C code like the rest of it: a number, a declared constant or the C expression of a component.";

Generate::usage = "Generate[backend, file, program] writes file: the program, rendered by the backend named. program is a list whose elements are lines of text, Load and Store nodes, and lists of these, nested to any depth; it is flattened and read top to bottom. A component of a value storage, bound with GridValues or TileValues, is loaded with the mode \"In\" before the first Store that reads it, unless a Load with that mode stands before. Every node is checked before anything is computed: its shape, that each variable is bound, that a component given alone is an independent one, that the backend has a formatter for the kind of the node, its mode and the storage of each variable, that each variable declares the relation the formatter reads and the variable the relation names is bound, and that a Store has an equation. Every problem is reported with the position of its node in the flattened program, and then the run stops and nothing is written.";

LoadStatement::usage = "LoadStatement[config, mode, variable, component] returns the Load statement of one component: the record a backend formatter is handed. variable and component are the records binding wrote, and config is the user configuration.";

PlaceValueLoads::usage = "PlaceValueLoads[config, values, statements] returns the statements with the loads of the value components put in: before each Store statement, a Load statement with the mode \"In\" for every value component its right-hand side reads that no Load statement with that mode has brought into scope yet. A Store statement that reads value components gets \"Reads\", their records. values are the components of the value storages, as {variable record, component record} pairs: the loads before one statement are in their order.";

StoreStatement::usage = "StoreStatement[config, node, variable, component] returns the Store statement of one component. node is a bound Store node, read for its \"Mode\", \"Suffix\" and \"Rules\": the right-hand side is that of the equation set under the suffix name, evaluated in the \"Chart\" of the variable record, and the rules are applied to it and to what the equation assigns to. Where config has \"RealCoefficients\" set, every rational coefficient of the right-hand side is its machine real after that. config is the user configuration, as GetConfiguration[] returns it: without \"SimplifyEquation\" or \"RealCoefficients\" the right-hand side is a call that was left unevaluated, which lowering stops at.";

SetMainPrint::usage = "SetMainPrint was removed, and a call of it stops the run. Pass the program as a list to Generate.";

SetOutputFile::usage = "SetOutputFile was removed, and a call of it stops the run. Name the output file in Generate[backend, file, program].";

PrintInitializations::usage = "PrintInitializations was removed, and a call of it stops the run. Write a Load[varlist, mode] node in the program handed to Generate.";

PrintEquations::usage = "PrintEquations was removed, and a call of it stops the run. Write a Store[varlist, mode] node in the program handed to Generate.";

pr::usage = "pr was removed, and a call of it stops the run. A line of output is a string in the program handed to Generate.";

SetPVerbose::usage = "SetPVerbose was renamed, and a call of it stops the run. Call SetVerbose in its place.";

SetPrintHeaderMacro::usage = "SetPrintHeaderMacro was renamed, and a call of it stops the run. Call SetHeaderGuard in its place.";

SetSuffixUnprotected::usage = "SetSuffixUnprotected was renamed, and a call of it stops the run. Call SetUnprotectedSuffix in its place.";

SetCheckInputEquations::usage = "SetCheckInputEquations was renamed, and a call of it stops the run. Call SetDeclareOnly in its place.";

SetUseLetterForTensorComponent::usage = "SetUseLetterForTensorComponent was renamed, and a call of it stops the run. Call SetLetterIndices in its place.";

SetUseLetterForTensorComponet::usage = "SetUseLetterForTensorComponet was renamed, and a call of it stops the run. Call SetLetterIndices in its place.";

SetInterfaceWithNonCoordBasis::usage = "SetInterfaceWithNonCoordBasis was renamed, and a call of it stops the run. Call SetNoPointIndex in its place.";

Begin["`Private`"];

(*
  A program is a value. The script builds a list and hands it to Generate:

    Generate[backend, "file.hxx", {
      "",
      Load[EvolVarlist, "In"],
      "",
      Store[TempVarlist, "Temp"]
    }]

  A string is a line of output. A node is Load or Store with a varlist, a
  mode and options; it has no definition, so building one evaluates to
  itself. What a node means is decided by the backend Generate names: the
  mode is a key of its table, and the storage a formatter is looked up under
  is the one the variable was bound with.

  A node takes one component where it takes a varlist, written in xAct's
  notation:

    Store[dg[{3, -cart}, {0, -cart}, {1, -cart}], "Out"]

  That is how a script writes components in an order of its own, say from a
  Table, or some of them inside a branch of the C code. The component
  resolves through its head to a bound variable, and is the "Comp" of one
  of its records.

  The options of a node are named here once. They are read by name, so a
  script may write them as symbols of any context, or as strings. A Load
  takes none. No node names a chart: the components of a variable are in
  the chart it was bound in, which its record states.
*)
Options[Load] = {};

Options[Store] = {SuffixName -> "", ExtraReplaceRules -> {}};

Protect[Load, Store];

(* The kind of statement a node lowers to, by its head *)
$Kinds = <|Load -> "Load", Store -> "Store"|>;

OptionName[name_Symbol] := SymbolName[name];

OptionName[name_String] := name;

OptionName[_] := None;

(* The options of a node are ones its head takes, and those of a Store have the shape lowering reads *)
NodeOptionsQ[head_Symbol, options_List] :=
  SubsetQ[OptionName /@ Keys[Options[head]], OptionName /@ Keys[options]] &&
  (
    head =!= Store ||
    (
      StringQ[OptionValue[Store, options, SuffixName]] &&
      MatchQ[OptionValue[Store, options, ExtraReplaceRules], {(_Rule | _RuleDelayed)...}]
    )
  );

(* An expression as text for a message; it may be a whole varlist, so only its start is kept *)
ShortText[expr_] :=
  StringTake[ToString[expr, InputForm], UpTo[200]];

QuotedList[names_List] :=
  StringRiffle["\"" <> ToString[#] <> "\""& /@ names, ", "];

SuffixText[""] := "";

SuffixText[suffix_String] := " with SuffixName \"" <> suffix <> "\"";

(*
  A statement is what crosses to a backend, one per component: Backend.wl
  says what its fields are. These two functions are its one writer, and
  lowering a node is what calls them. One field is added after: "Reads",
  which a Store gets where the value loads are placed (PlaceValueLoads
  below).

  A statement is self-contained: it carries the records and a copy of the
  user configuration, and a Store its evaluated right-hand side, so the
  formatter that gets it reads nothing else. Whether a right-hand side is
  simplified is a key of that configuration, read here and handed on, and
  so is whether its rational coefficients are machine reals.

  A Store statement is made of the bound node and one component of one of
  its variables. The node says which equation, by its suffix name, and the
  record of the variable in which chart. The replace rules of the node are
  applied here and nowhere else, to both sides: to the right-hand side as
  the equation gave it, and to what the equation assigns to, the "Expr" of
  the statement's copy of the component record. The "Name" a declaration
  prints is not rewritten, and neither is an answer that is no right-hand
  side, a Missing (ComputeRHSValue in Equation.wl).

  RealCoefficients is the last step that makes a right-hand side: with the
  key "RealCoefficients" set, a rational that is a factor of a product
  becomes its machine real, in every product of the right-hand side, also
  one inside a sum that is itself a factor. CForm writes a rational
  coefficient as a division by a real, and as a real factor only where it
  is negative and stands first, and a C compiler keeps a division by 3: the
  quotient is not the product with a third to the last digit. The machine
  real is a factor wherever it stands, so the text has one form and no
  division:
      x/3                  x/3.                   0.3333333333333333*x
      k - (g t)/3          k - (g*t)/3.           k - 0.3333333333333333*g*t
      (a (b/3 + c))/2      (a*(b/3. + c))/2.      0.5*a*(0.3333333333333333*b + c)
  No other product is read: an integer, a negative power (a/w is a/w), and
  a rational that is no factor of a product, which CForm writes as a real
  already: Power(x,0.3333333333333333) for x^(1/3), and 0.5 + x for
  1/2 + x. A product in an exponent is a product like any other: x^(n/2)
  is Power(x,0.5*n) where it was Power(x,n/2.), a real exponent in both.
  A real takes the exact numbers of its product with it, since the kernel
  multiplies a real with Pi or Sqrt[2] and not with a declared constant.
  So a number beside a rational is part of the one real, and the same
  number in a product without a rational is written as before:
      (16 Pi x)/3          (16*Pi*x)/3.           16.755160819145562*x
      16 Pi x              16*Pi*x                16*Pi*x
      x/Sqrt[2]            x/Sqrt(2)              x/Sqrt(2)
      (k x)/3              (k*x)/3.               0.3333333333333333*k*x
  It comes after the rules of the node, so a rule written against a
  rational still finds it, and no formatter knows the key: each writes the
  right-hand side it is handed. What is not one expression is passed on as
  it is, for the guard of lowering to stop at.
  The key is True or False, as its setter takes it. A configuration without
  it gives no right-hand side: the call is left as it is, like that of
  ComputeRHSValue without "SimplifyEquation", and the guard stops at it.
*)
RealCoefficients[True, expr_] :=
  Replace[expr, Times[coefficient_Rational, rest__] :> Times[N[coefficient], rest], {0, Infinity}];

RealCoefficients[True | False, expr___] :=
  expr;

LoadStatement[config_Association, mode_String, variable_Association, component_Association] :=
  <|
    "Kind" -> "Load",
    "Mode" -> mode,
    "Variable" -> variable,
    "Component" -> component,
    "Base" -> BaseRecord[variable],
    "Config" -> config
  |>;

StoreStatement[config_Association, node_Association, variable_Association, component_Association] :=
  With[{rewrite = ReplaceAll[node["Rules"]]},
    <|
      "Kind" -> "Store",
      "Mode" -> node["Mode"],
      "Variable" -> variable,
      "Component" -> MapAt[rewrite, component, "Expr"],
      "Base" -> BaseRecord[variable],
      "RHS" ->
        Replace[
          ComputeRHSValue[variable["Chart"], component["Comp"], node["Suffix"], config["SimplifyEquation"]],
          value : Except[_Missing] :> RealCoefficients[config["RealCoefficients"], rewrite[value]]
        ],
      "Config" -> config
    |>
  ];

Protect[LoadStatement, StoreStatement];

(*
  Binding a node: the one reading of a node. A node is read once, against
  the backend and the records binding wrote, and becomes either its
  problems or a bound node: its kind, mode, suffix name and rules,
  and what it is about as {variable record, component records} pairs.
  Lowering reads a bound node and looks nothing up, so what the check found
  is what is lowered, and nothing that can be known before a right-hand
  side is evaluated is found after one.

  A problem is {tag, position, arguments...}: the message Generate::tag and
  what it is given. position is the place of the node in the flattened
  program, counted from 1. A node may have several problems, and one per
  variable of its varlist.
*)

(*
  Whether a head is a variable that is declared and not bound. Such a
  variable has no values, so a component of it that an evaluated right-hand
  side still holds is no C code; lowering asks this of what it stops at, to
  say which binding is missing (ComponentStatement below). It is not asked
  of the text of an equation: an equation may name a variable and transform
  it away, or name it in a branch that is not taken, so what it reads is
  known once it is evaluated.
*)
DeclaredUnboundQ[head_Symbol] :=
  With[{variable = DeclaredVariable[head]},
    AssociationQ[variable] && !BoundQ[variable]
  ];

DeclaredUnboundQ[_] :=
  False;

(* A node as a record, its options read once, or None if it is no node. subject: a varlist, or one component, which like a varlist is an expression with a symbol for its head *)
ParseNode[(head : Load | Store)[subject : _Symbol[___], mode_String, options : (_Rule | _RuleDelayed)...]] /; NodeOptionsQ[head, {options}] :=
  <|
    "Kind" -> $Kinds[head],
    "Mode" -> mode,
    "Subject" -> subject,
    "Suffix" -> If[head === Store, OptionValue[Store, {options}, SuffixName], ""],
    "Rules" -> If[head === Store, OptionValue[Store, {options}, ExtraReplaceRules], {}]
  |>;

ParseNode[_] :=
  None;

(*
  What a node is about, one element per variable: {variable record,
  component records}, or Problem[tag, arguments...] where it names none. A
  var of a varlist names its variable by its head and stands for all of its
  components. One component names its variable by its head too, and must be
  one of its independent components: the mirror of a symmetric pair is
  none, and neither is the tensor with its abstract indices.

  Whether a var is a var spec is asked of Variable.wl, which answers
  (VarProblem) and stops nothing, like every other question of the check.
  The answer is the message ParseVar would stop with, so the problem says
  it: its text is that of ParseVar, with each argument cut short.
*)
VarProblemText[tag_String, arguments___] :=
  ToString[StringForm[MessageName[ParseVar, tag], Sequence @@ (ShortText /@ {arguments})]];

Subjects[varlist_List] :=
  Function[var,
    Replace[
      VarProblem[var]
      ,
      {
        {tag_String, arguments___} :> Problem["EVar", ShortText[var], VarProblemText[tag, arguments]],
        None :>
          With[{variable = DeclaredVariable[VarHead[var]]},
            If[BoundQ[variable],
              {variable, variable["Components"]}
              ,
              Problem["EUnbound", VarHead[var]]
            ]
          ]
      }
    ]
  ] /@ varlist;

Subjects[comp_] :=
  With[{variable = DeclaredVariable[Head[comp]]},
    {
      Which[
        !BoundQ[variable], Problem["EUnbound", Head[comp]],
        MissingQ[FindComponent[variable, comp]], Problem["EComponent", ShortText[comp], Head[comp]],
        True, {variable, {FindComponent[variable, comp]}}
      ]
    }
  ];

(*
  The problems of one variable of a node: the backend can format it
  (FormatterProblem in Backend.wl, which is also what Render stops at), and
  a Store has an equation (EquationSetQ in Equation.wl). That is asked per
  variable: a component that no rule of the equation matches is found when
  the equation is evaluated.
*)
SubjectProblems[table_Association, node_Association, modeknown_, Problem[problem__]] :=
  {{problem}};

SubjectProblems[table_Association, node_Association, modeknown_, {variable_Association, components_List}] :=
  Join[
    If[modeknown, DeleteCases[{FormatterProblem[table, node["Kind"], node["Mode"], variable, BaseRecord[variable]]}, None], {}],
    If[node["Kind"] === "Store" && !EquationSetQ[variable["Head"], node["Suffix"]], {{"EEquation", variable["Head"], SuffixText[node["Suffix"]]}}, {}]
  ];

BindNode[table_Association, line_String, position_Integer] :=
  line;

BindNode[table_Association, node_, position_Integer] :=
  Module[{parsed = ParseNode[node], modes, modeknown, subjects, problems},
    If[parsed === None,
      Return[Problems[{{"ENode", position, ShortText[node]}}]]
    ];
    modes = AcceptedModes[table, parsed["Kind"]];
    modeknown = MemberQ[modes, parsed["Mode"]];
    subjects = Subjects[parsed["Subject"]];
    problems =
      Join[
        If[modeknown,
          {}
          ,
          {{"EMode", table["Name"], parsed["Kind"], parsed["Mode"], If[modes === {}, "It has no " <> parsed["Kind"] <> " mode.", "It accepts " <> QuotedList[modes] <> "."]}}
        ],
        Join @@ (SubjectProblems[table, parsed, modeknown, #]& /@ subjects)
      ];
    If[problems === {},
      Join[parsed, <|"Position" -> position, "Subjects" -> subjects|>]
      ,
      Problems[Insert[#, position, 2]& /@ problems]
    ]
  ];

(* The problems of a node alone *)
NodeProblems[table_Association, node_, position_Integer] :=
  Replace[BindNode[table, node, position], {Problems[problems_List] :> problems, _ -> {}}];

ReportProblem[{tag_String, arguments___}] :=
  Message[MessageName[Generate, tag], arguments];

(*
  Every problem is one message. The kernel stops printing a message name
  after its third use in a run and says so with General::stop; that is
  switched off while the problems are reported, so the fourth problem of a
  kind is printed like the first.
*)
ReportProblems[problems_List] :=
  With[{suppressing = Head[General::stop] =!= $Off},
    Off[General::stop];
    WithCleanup[
      Scan[ReportProblem, problems]
      ,
      If[suppressing, On[General::stop]]
    ]
  ];

(*
  Lowering: a bound node becomes its statements, one per component record,
  in the order binding gave them. A line of text is passed on as it is. The
  same statements are made for every backend; the right-hand sides are
  evaluated here, which is where the time of a large program goes, so it
  starts after every node is bound.

  A right-hand side may hold what is no C code (NonCParts in Equation.wl). It
  is left in the right-hand side as it is, and what an equation reads is
  not known before it is evaluated, so the run stops here, at the first
  one. This is the one place the question is asked. It is asked against
  values, the C expressions of the components of the bound variables
  (BoundValues in Variable.wl), which like the configuration are read once.

  What the guard finds is told apart once, for the message:
  - Missing["NoRule"], which is what ComputeRHSValue answers where the
    variable has an equation and no rule of it matches the component
    (Generate::ENoRule);
  - a variable that is declared and not bound, whose components have no
    value (Generate::EUnboundRead, which names the binding that is
    missing);
  - anything else (Generate::ENoValue): a component of a tensor defined
    outside Generato that was given no value, a tensor on an index the
    left-hand side does not name, a derivative, an expression Wolfram left
    unevaluated, or a symbol nothing declared.
  A statement is returned only where the guard answers {}. An answer of any
  other shape stops the run too: a right-hand side that is a Sequence,
  which a replace rule may write, is not one expression, and the guard is
  left unevaluated on it.
*)
ComponentStatement[config_Association, values_Association, node_Association, variable_Association, component_Association] :=
  If[node["Kind"] === "Load",
    LoadStatement[config, node["Mode"], variable, component]
    ,
    With[{statement = StoreStatement[config, node, variable, component]},
      Replace[
        NonCParts[statement["RHS"], values]
        ,
        {
          {} :> statement,
          {part_, ___} :>
            Which[
              part === Missing["NoRule"],
                Stop[Generate::ENoRule, node["Position"], ShortText[component["Comp"]], variable["Head"], SuffixText[node["Suffix"]]]
              ,
              DeclaredUnboundQ[Head[part]],
                Stop[Generate::EUnboundRead, node["Position"], variable["Head"], SuffixText[node["Suffix"]], Head[part]]
              ,
              True,
                Stop[Generate::ENoValue, node["Position"], ShortText[component["Comp"]], ShortText[part]]
            ],
          _ :> Stop[Generate::ENoValue, node["Position"], ShortText[component["Comp"]], ShortText[{statement["RHS"]}]]
        }
      ]
    ]
  ];

NodeStatements[config_Association, values_Association, line_String] :=
  {line};

NodeStatements[config_Association, values_Association, node_Association] :=
  Join @@
    Function[{variable, components},
      Function[component,
        PrintVerbose["    ", node["Kind"], " ", component["Comp"], "..."];
        ComponentStatement[config, values, node, variable, component]
      ] /@ components
    ] @@@ node["Subjects"];

(*
  Placing the value loads: the last step of lowering. A component of a
  value storage is a local of its bare name, which a Load statement
  declares, and no node of the program has to say where: the load is put
  before the first Store statement whose right-hand side reads the
  component. Where a load stands decides how long the value is held, and
  the C compiler cannot move a load across a store it cannot prove
  independent, so a value is loaded where it is first read and not before.

  The statements are walked in order, with the value components in scope:
  - a Load statement of a value component with the mode of the value load
    brings it into scope where it stands. That is how a script loads a
    component itself, say before a branch of the C code that would close
    over the load;
  - a Store statement gets, before it, a Load statement for each value
    component its right-hand side reads that is not in scope, in the order
    of values: the order the variables were bound in, and within a variable
    the order of its components. The statement keeps the records of the
    value components it reads as "Reads", which is what the formatter of
    its right-hand side writes bare (RHSText in Backend.wl).
  A value component is one whose record keeps the symbol of its local,
  "Local" (NewComponentRecord in Component.wl), and what a right-hand side
  reads is asked of the right-hand side as it was evaluated: it holds the
  "Expr" of the component.

  The statement that is put is the one a node would have made, so its
  formatter is the one the table has for a Load, this mode and the storage
  of the variable, and Render stops at a backend that has none. The mode is
  named here, once: it is the one mode core names.
*)
$ValueLoadMode = "In";

ValueComponents[] :=
  Catenate[Function[variable, {variable, #}& /@ Select[variable["Components"], KeyExistsQ[#, "Local"]&]] /@ BoundVariables[]];

PlaceValueLoads[config_Association, {}, statements_List] :=
  statements;

PlaceValueLoads[config_Association, values : {{_Association, _Association}..}, statements_List] :=
  Module[{inscope = <||>},
    Join @@
      Function[statement,
        Which[
          StringQ[statement],
            {statement}
          ,
          statement["Kind"] === "Load",
            If[statement["Mode"] === $ValueLoadMode && KeyExistsQ[statement["Component"], "Local"],
              inscope[statement["Component", "Comp"]] = True
            ];
            {statement}
          ,
          True,
            With[{reads = Select[values, !FreeQ[statement["RHS"], Verbatim[#[[2]]["Expr"]]]&]},
              If[reads === {},
                {statement}
                ,
                With[{new = Select[reads, !KeyExistsQ[inscope, #[[2]]["Comp"]]&]},
                  Scan[(inscope[#[[2]]["Comp"]] = True)&, new];
                  Append[
                    LoadStatement[config, $ValueLoadMode, #1, #2]& @@@ new,
                    Join[statement, <|"Reads" -> reads[[All, 2]]|>]
                  ]
                ]
              ]
            ]
        ]
      ] /@ statements
  ];

Protect[PlaceValueLoads];

(*
  Generate - the one entry point: resolve the backend, bind every node,
  then lower, render and write. Nothing is computed before every node is
  bound, and nothing is written before the last line is rendered, so a run
  that stops anywhere leaves no file. The configuration is read once and
  copied into each statement and handed to the write, and the values of the
  bound variables are read once, for the guard on each right-hand side.
  The components of the value storages are read once too, for their loads.
*)
Generate[backend_String, file_String, program_List] :=
  Module[{table = ResolveBackend[backend], bound, problems, config, values},
    bound = MapIndexed[BindNode[table, #1, First[#2]]&, Flatten[program]];
    problems = Join @@ Cases[bound, Problems[list_List] :> list];
    If[problems =!= {},
      ReportProblems[problems];
      Stop[Generate::EProblems, Length[problems], If[Length[problems] == 1, "problem", "problems"]]
    ];
    config = GetConfiguration[];
    values = BoundValues[];
    Emit[file, Render[table, PlaceValueLoads[config, ValueComponents[], Join @@ (NodeStatements[config, values, #]& /@ bound)]], config]
  ];

(* Left undefined, a call of another shape would be inert: the script would run to its end, write nothing and report success *)
Generate[arguments___] :=
  Stop[Generate::EArguments, ShortText[{arguments}]];

Generate::EArguments = "Generate takes the name of a backend, the name of the output file and the program, a list: Generate[backend, file, program]. It was given the arguments `1`.";

Generate::ENode = "Node `1`: `2` is not a part of a program. A program is made of lines of text, Load[varlist, mode] and Store[varlist, mode] nodes, and lists of these. A node takes one component in place of a varlist. Load takes no option; Store takes SuffixName, a string, and ExtraReplaceRules, a list of rules.";

Generate::EVar = "Node `1`: `2` is not a var spec: `3` A node takes a varlist as GridTensors, TileTensors or TempTensors returned it, or a part of one, or one component that is not in a list.";

Generate::EComponent = "Node `1`: `2` is not an independent component of the bound variable `3`. A component is written in xAct's notation, with a number and a chart on each slot, and the mirror of a symmetric pair is not independent.";

Generate::EUnbound = "Node `1`: variable `2` is not bound. Bind it with GridTensors, TileTensors or TempTensors before the program is generated.";

Generate::EBase = "Node `1`: `2` declares `3` -> `4`, which the `5` mode \"`6`\" of backend \"`7`\" reads, and `4` is not bound. Bind `4` with GridTensors, TileTensors or TempTensors.";

Generate::EMode = "Node `1`: backend \"`2`\" has no `3` mode \"`4`\". `5`";

Generate::EStorage = "Node `1`: backend \"`2`\" has no `3` mode \"`4`\" for `5`, which is bound as \"`6`\" storage. `7`";

Generate::ERelation = "Node `1`: `2` declares no `3`, which the `4` mode \"`5`\" of backend \"`6`\" reads. Add `3` -> v to its declaration, where v is the variable `2` is a derivative of.";

Generate::EEquation = "Node `1`: no equation is set for `2``3`.";

Generate::EProblems = "`1` `2` in the program, nothing was generated.";

Generate::ENoRule = "Node `1`: the equation set for `3``4` gives the component `2` no right-hand side: no rule of it matches the component.";

Generate::EUnboundRead = "Node `1`: the equation set for `2``3` reads `4`, which is declared and not bound, so its components have no value. Bind `4` with GridTensors, TileTensors or TempTensors before the program is generated.";

Generate::ENoValue = "Node `1`: the right-hand side of `2` holds `3`, which is no C code. A tensor that is still there has no value: a variable has values once it is bound, with GridTensors, TileTensors or TempTensors, a tensor defined outside Generato once ComponentValue gives it them, and a tensor on an index the left-hand side does not name has none. A derivative has none either: declare a variable with DerivativeOf and read that. A symbol is a name of the C code once DefConstantSymbol declares it. Anything else is an expression that was left unevaluated, or a function no C text is written for.";

Protect[Generate];

(*
  The names of the surface a script had before its program was a value.
  Left undefined, a call of one would be inert: an old script would run to
  its end, write nothing and report success. So each stays defined, only to
  stop the run and say what to write in its place. A script's Import of a
  backend file, the last of that surface, is stopped by DefineBackend in
  Backend.wl.

  SetMainPrint holds its argument, as it did: the main content of an old
  script is print calls, and the message the script gets is the one of
  SetMainPrint.
*)
SetAttributes[SetMainPrint, HoldAll];

RemovedName[name_Symbol, pointer_String] := (
  MessageName[name, "ERemoved"] = SymbolName[name] <> " was removed. " <> pointer <> " See README, \"Porting a script\".";
  name[___] := Stop[MessageName[name, "ERemoved"]];
  Protect[name];
);

RemovedName[SetMainPrint, "Pass the program as a list to Generate."];

RemovedName[SetOutputFile, "Name the output file in Generate[backend, file, program]."];

RemovedName[PrintInitializations, "Write a Load[varlist, mode] node in the program handed to Generate."];

RemovedName[PrintEquations, "Write a Store[varlist, mode] node in the program handed to Generate."];

RemovedName[pr, "A line of output is a string in the program handed to Generate."];

(*
  The setters that were renamed. An old name is no setter: it stops the run
  like the rest of the removed surface, and says the name to call. Left
  undefined it would be inert, and the script would generate with the
  default of the key. SetUseLetterForTensorComponet is the spelling the
  setter had at first, which scripts still call.
*)
RemovedName[SetPVerbose, "Call SetVerbose in its place."];

RemovedName[SetPrintHeaderMacro, "Call SetHeaderGuard in its place."];

RemovedName[SetSuffixUnprotected, "Call SetUnprotectedSuffix in its place."];

RemovedName[SetCheckInputEquations, "Call SetDeclareOnly in its place."];

RemovedName[SetUseLetterForTensorComponent, "Call SetLetterIndices in its place."];

RemovedName[SetUseLetterForTensorComponet, "Call SetLetterIndices in its place."];

RemovedName[SetInterfaceWithNonCoordBasis, "Call SetNoPointIndex in its place."];

End[];

EndPackage[];
