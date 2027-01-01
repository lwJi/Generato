(* ::Package:: *)

(* Generato`Program`, a program is a list of nodes, and Generate turns it into a file: check, lower, render, emit *)

(* (c) Liwei Ji, 11/2026 *)

BeginPackage["Generato`Program`", {"Generato`Failure`", "Generato`Context`", "Generato`Variable`", "Generato`Component`", "Generato`Equation`", "Generato`Backend`", "Generato`Emit`"}];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Program`, {2026, 11, 28}"];
  System`Print["------------------------------------------------------------"];
];

Load::usage = "Load[varlist, mode] is a node of a program: it brings the components of the variables of varlist into scope. mode is a string, a key the backend that Generate names has under \"Load\". An element of varlist names a bound variable: it is a var spec, as a binding returned it, or the head of the variable, so Load[{gamt, exKh}, mode] is the node of those two, in that order. Load[head, mode] is the node of the one variable. Load[component, mode] is the node of one component, written in xAct's notation, say gam[{1, -cart}, {2, -cart}]: an independent component of a bound variable. A node is inert: building one generates nothing and changes no state.";

Store::usage = "Store[varlist, mode] is a node of a program: it writes the equations of the components of the variables of varlist. mode is a string, a key the backend that Generate names has under \"Store\". An element of varlist names a bound variable: it is a var spec, as a binding returned it, or the head of the variable, so Store[{GtDDD, Gt}, mode] is the node of those two, in that order. Store[head, mode] is the node of the one variable. Store[component, mode] is the node of one component, written in xAct's notation, say gam[{1, -cart}, {2, -cart}]: an independent component of a bound variable. Store[varlist, mode, SuffixName -> suffix, ExtraReplaceRules -> rules] takes the suffix name the equations were set with, and rules applied to both sides of each equation. A right-hand side is evaluated in the chart its variable was bound in. A node is inert: building one generates nothing and changes no state.";

Field::usage = "Field[component] is a node of a program for a backend that takes what a field has at the point from its stencils: it stands for the Load nodes of one component of a field and of everything that is read from the stencils of that component. component is written in xAct's notation, say gamt[{1, -cart}, {2, -cart}]: an independent component of a bound variable. Generate expands the node before it checks the program, into the nodes ExpandField returns: the load of the stencils, then the loads of the components that differentiate the component, of every bound variable that declares DerivativeOf the field, and then of its dissipation, the component of a bound variable that declares DissipationOf the field. The modes of these loads are the ones the backend states under \"Field\" in its table. Field[component, nodes] puts nodes, a list of nodes, right after the load of the stencils: the loads of the values at the point that the statements up to the next field read. A node is inert: building one generates nothing and changes no state.";

ExpandField::usage = "ExpandField[table, node] returns the nodes a Field node stands for, as a list. table is the resolved table of the backend, and table[\"Field\"] names the Load modes: \"Stencils\" is the two modes of the stencils of a component, without and with its second derivatives, and \"Derivative\" and \"Dissipation\" are the modes of what is read from them. The nodes of Field[component, nodes] are, in this order: the Load of component with the mode of the stencils, the second where a bound variable declares DerivativeOf the field at order 2 and the first otherwise; nodes, with each Field node among them expanded; a Load with \"Derivative\" of each component that differentiates component, of each bound variable that declares DerivativeOf the field, the variables by their order and the components in the order of their records, one per direction; and a Load with \"Dissipation\" of the component at the slot of component, of each bound variable that declares DissipationOf the field. Where component is no independent component of a bound variable, nothing is read from its stencils: the Load of the stencils is the one node, with nodes, and the check of Generate reports it. Any other node is returned as it is, in a list, and so is a Field node where table has no \"Field\", which the check of Generate reports with Generate::EField.";

Contribution::usage = "Contribution[head, stage] is a node of a program: it stores one part of the equation that SetEQN set in parts for the bound variable head, the part at the stage stage, a string, for every component of the variable. Contribution[component, stage] is the node of one component, written in xAct's notation, say dtgamt[{1, -cart}, {2, -cart}]: an independent component of a bound variable. Contribution[head, stage, SuffixName -> suffix] takes the suffix name the equation was set with. Contribution[head] and Contribution[component] name no stage, and are nodes in a stage of a program, name -> nodes: the part is the one at that stage, so a stage that is renamed or moved changes no node in it. They take SuffixName too, and a Contribution that names a stage keeps it there. Contribution[All] is a node in a stage too, and takes no option: it stands for the Contribution nodes of every part at that stage that no other Contribution of the stage stores. They are of the equations in the order they were set in parts, each with the suffix name it was set with, and of the components of each in the order of its variable, so a stage that names one component of a variable leaves the others to it, and a stage where no part is left gets no node. A program in which no equation that is set in parts has a part at any stage that has Contribution[All] is a problem: its nodes would store nothing. The node names no mode: where the part stands among the stages of its equation decides what it assigns to and how. Where a bound variable declares SumOf -> head, the equation is summed in that variable: its first part declares the sum, a part between adds to it, and the last part is written to the component of head with the sum, with the Store mode \"Out\". Where none does, the equation is summed in head itself, a temporary: its first part declares it and every other part adds to it. Generate checks, with the nodes, that the program stores the parts of every component of every equation that is set in parts, each once and in the order of its stages. A node is inert: building one generates nothing and changes no state.";

ExtraReplaceRules::usage = "ExtraReplaceRules -> rules, an option of Store, is a list of rules applied to the right-hand side of each equation and to what it assigns to. What a rule writes into a right-hand side is C code like the rest of it: a number, a declared constant or the C expression of a component.";

Generate::usage = "Generate[backend, file, program] writes file: the program, rendered by the backend named. program is a list whose elements are lines of text, Load, Store, Contribution and Field nodes, and lists of these, nested to any depth; it is flattened and read top to bottom, and a Field node is the Load nodes it stands for, where it stands. An element may also be a stage of the kernel, name -> nodes: name is a string and nodes a list of lines, nodes and lists of these, which stand where the stage stands, and a Contribution among them that names no stage stores the part at the stage name. Contribution[All] among them is the Contribution nodes of the parts at that stage that no other Contribution of the stage stores, where it stands. An association of stages is its rules, in order. A script that keeps its stages by name and their order as a list hands over OrderedStages[stages, order], the stages in that order. A stage holds no stage, and a stage is one block of nodes: two stages of one name are a problem of the program. A component of a value storage, bound with GridValues or TileValues, is loaded with the mode \"In\" before the first Store that reads it, unless a Load stands before whose formatter the backend marks with LoadsValue: one that reads the value into its local. Every node is checked before anything is computed: its shape, that each variable is bound, that a component given alone is an independent one, that the backend has a formatter for the kind of the node, its mode and the storage of each variable, that each variable declares the relation the formatter reads and the variable the relation names is bound, that a reload follows a mutable declaration of its component, that a Store has an equation, and that a Contribution names a stage of an equation that is set in parts. The parts are checked with the nodes: the program stores the parts of every component of every equation that is set in parts, each once and in the order of its stages. Every problem is reported, one of a node with the position of the node in the flattened program, where the nodes a Field node or Contribution[All] stands for are counted and not the node itself, and the nodes of a stage where the stage stands, and then the run stops and nothing is written. Once the right-hand sides are evaluated, and before a load is placed, the reads are checked: what a node of the program stores or loads is read after that node. A Store that reads a component of a temporary before the first node that stores or loads it, a component that parts are added to before its last part, or a value at the point before the first Load of the script that reads it into its local, with no line of text but a blank one between the two, is a problem: one per variable, reported with the position of both nodes and the stage each stands in, and then the run stops and nothing is written. A value that no node loads is not held to this, and neither is what no node of the program stores or loads. Generate[backend, file, program, KeptAcrossBarriers -> kept] also states what the program keeps across its barriers, and stops, and writes nothing, at a program that keeps anything else. With KeptAcrossBarriers -> Automatic the call states nothing: the file is written whatever the program keeps, and what it keeps is printed, on one line, as the option.";

KeptAcrossBarriers::usage = "KeptAcrossBarriers -> kept, an option of Generate, states the variables whose value at the point the program keeps across the barriers of a variable: kept is an association from the head of a variable to a list of heads, <|W -> {gamt, alpha}|>. A barrier is a Load whose formatter the backend marks with Barrier, and it is a barrier of the variable of that Load. A component of a value storage is kept across it when a Load that the backend marks with LoadsValue stands before it, one of the script or one Generate placed, and a Store after it reads the component with no such Load between. A variable kept does not name is stated to keep nothing, and kept is empty unless the script gives it: a program that keeps a value across a barrier and states none stops. KeptAcrossBarriers -> Automatic states nothing and nothing is compared: Generate writes the file whatever the program keeps, and prints what it keeps as the option, on one line, KeptAcrossBarriers -> <|W -> {gamt, alpha}|>. That is for a kernel that is not timed yet, and the line is the one to put in the script once it is.\nKeptAcrossBarriers[table, statements] returns what a list of statements keeps, in the form of the option: the head of the variable of each barrier to the heads of the variables that have a component kept across one of its barriers, in the order their values are first loaded. table is the resolved table of the backend, which says what each Load statement does, and statements are those PlaceValueLoads returns: a Store statement reads the components of its \"Reads\".";

StageTable::usage = "StageTable[backend, program] returns the stage table of a program, the association Stages -> of SetEQN takes: the name of each stage of program, in the order of the program, to the heads of the bound variables that first come into scope in it, in the order of the program. backend names the backend and program is the list Generate is handed, so a stage is name -> nodes, an element of it. A component comes into scope at the first node that brings it there: a Load of a component of a value storage whose formatter the backend marks with LoadsValue, a Load of a component of a temporary, which is what a Field node has for a derivative and for a dissipation, unless the backend marks its formatter with Declares, and a Store of a component of a temporary. A variable is at the stage of the node where the last of its components comes into scope, and a node that stands in no stage counts for the next stage, even if it is empty. A temporary with missing components is in no stage. A variable of a value storage that no node loads is at the first stage: Generate loads it where it is first read. A variable that a Contribution names and no bound variable declares SumOf of is summed in itself, so it is whole after its last part: it is at the stage of the last Contribution that names it. Anything else is in no stage: a variable of a grid that is stored, the temporary an equation is summed in, and what comes into scope after the last stage. StageTable reads the backend and the bound variables and no equation, so a script calls it before it sets the equations that are set in parts. An element that is no node, and a node of a variable that is not bound, bring nothing into scope: Generate reports them for the same program. A program without a stage stops the run, and so does one with two stages of one name. StageTable[backend, program, Dropped -> heads] leaves the variables heads names out of the table.";

Dropped::usage = "Dropped -> heads, an option of StageTable, is a list of the heads of the variables that are left out of the stage table: Dropped -> {ddgamt, ddbeta}. A dropped variable is in scope and the kernel does not keep it, say a second derivative that is contracted right after the stencils of its field are taken, so an equation that is set in parts and still reads it stops where it is set. A head that the program brings into scope at no stage stops the run: that is what a misspelt name is.";

OrderedStages::usage = "OrderedStages[stages, order] returns the stages of a kernel in the order a script states: stages is a list of rules from the name of each stage, a string, to its nodes, order is a list of names, and the answer is the rules of the stages in that order, an element of a program. Two stages of one name stop the run. stages may be an association too, and the answer is then the association in that order: an association keeps one block per name, so it cannot be held to this, and a script writes the list. order names every stage of stages once. A name that no stage has, a stage that order leaves out and a name that is there more than once stop the run, all of them in one message: a program without one of its stages would generate all the same, as a kernel that never stores what that stage stores. It reads the names and nothing else, so what is no node among the nodes of a stage is reported by Generate. A script that takes some of its stages on purpose hands over their rules, or an association of them.";

LoadStatement::usage = "LoadStatement[config, mode, variable, component] returns the Load statement of one component: the record a backend formatter is handed. variable and component are the records binding wrote, and config is the user configuration.";

PlaceValueLoads::usage = "PlaceValueLoads[config, table, values, statements] returns the statements with the loads of the value components put in: before each Store statement, a Load statement with the mode \"In\" for every value component its right-hand side reads that no Load statement has brought into scope yet. A Load statement brings its component into scope if table, the resolved table of the backend, marks the formatter of its mode and of the storage of its variable with LoadsValue. A Store statement that reads value components gets \"Reads\", their records. values are the components of the value storages, as {variable record, component record} pairs: the loads before one statement are in their order.";

StoreStatement::usage = "StoreStatement[config, node, variable, component] returns the Store statement of one component. node is a bound Store node, read for its \"Mode\", \"Suffix\" and \"Rules\": the right-hand side is that of the equation set under the suffix name, evaluated in the \"Chart\" of the variable record, and the rules are applied to it and to what the equation assigns to. Where config has \"RealCoefficients\" set, every rational coefficient of the right-hand side is its machine real after that. config is the user configuration, as GetConfiguration[] returns it: without \"SimplifyEquation\" or \"RealCoefficients\" the right-hand side is a call that was left unevaluated, which lowering stops at.";

PartStatement::usage = "PartStatement[config, node, variable, component] returns the Store statement of one part of the equation of one component. node is a bound Contribution node, read for its \"Mode\", \"Suffix\", \"Stage\", \"Target\" and \"Carried\": the statement assigns to the component of \"Target\" that is of component, which is component itself where \"Target\" is variable, with the mode of the node, and its right-hand side is the part at the stage, evaluated in the \"Chart\" of the variable record, plus the component of \"Carried\" that is of component where \"Carried\" is a record and not None. Where config has \"RealCoefficients\" set, every rational coefficient of the right-hand side is its machine real after that. config is the user configuration, as for StoreStatement.";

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

  A varlist names its variables, and a variable is named by its head. An
  element of a varlist is a var spec, which is how a binding returned it,
  or the head alone, and a node takes one head where it takes a varlist:

    Load[{gamt, exKh, exAt}, "In"]
    Store[invgamt, "Temp"]

  That is how a script names some of the variables of a list it bound: by
  what they are, and not by where they stand in the list, so a list that
  gets a variable more or less moves no node that does not name it. The
  statements are in the order the node names the variables in.

  A node takes one component where it takes a varlist, written in xAct's
  notation:

    Store[dg[{3, -cart}, {0, -cart}, {1, -cart}], "Out"]

  That is how a script writes components in an order of its own, say from a
  Table, or some of them inside a branch of the C code. The component
  resolves through its head to a bound variable, and is the "Comp" of one
  of its records.

  A third node, Field, stands for Load nodes: those of one component of a
  field and of what is read from its stencils, for a backend that takes the
  derivatives of a field so. It is inert like the two, and Generate puts
  the Load nodes in its place before anything is checked (ExpandField
  below):

    Field[gamt[{1, -cart}, {2, -cart}]]
    Field[Theta[], {Load[W[], "Again"]}]

  A fourth node, Contribution, stores one part of an equation that was set
  in parts (SetEQN with Stages in Equation.wl), of a variable or of one
  component of it. It names the stage of the part and no mode: the place
  of the stage among the stages of the equation decides what the part is
  assigned to and with which mode (PartPlace below).

    Contribution[dtgamt, "gamt"]
    Contribution[dtexAt[{1, -cart}, {2, -cart}], "At"]

  A stage of the kernel is an element of a program too: a rule from its
  name to its nodes, a block. A Contribution in a block names no stage,
  since the stage is the block's, so a block that is renamed or moved
  changes no node in it. An association of stages is its rules, in order:
  a script keeps its stages by name and states their order once, and
  hands over the stages in that order (OrderedStages below). Generate
  expands each Field inside its block (ProgramBlocks below).

    "GtDDU" -> {Store[GtDDU, "Temp"], Contribution[R]}
    OrderedStages[stages, order]

  Which equations have a part at a stage changes with the order of the
  stages, so a block whose place is still tried names no part:
  Contribution[All] stands for the Contribution nodes of every part at the
  stage that the block does not store by name (ExpandParts below).

    "GtDDU" -> {Store[GtDDU, "Temp"], Contribution[All]}

  The stages of a program say what SetEQN is told of them, the heads a
  statement can first read at each, so a script asks for that table and
  writes its order once (StageTable below):

    readable = StageTable[backend, program, Dropped -> {ddgamt}]

  The options of a node are named here once. They are read by name, so a
  script may write them as symbols of any context, or as strings. A Load
  takes none, and neither does a Field. No node names a chart: the
  components of a variable are in the chart it was bound in, which its
  record states.
*)
Options[Load] = {};

Options[Store] = {SuffixName -> "", ExtraReplaceRules -> {}};

Options[Contribution] = {SuffixName -> ""};

Protect[Load, Store, Field, Contribution];

(* The kind of statement a node lowers to, by its head *)
$Kinds = <|Load -> "Load", Store -> "Store"|>;

OptionName[name_Symbol] := SymbolName[name];

OptionName[name_String] := name;

OptionName[_] := None;

(* The options of a node are ones its head takes, and they have the shape lowering reads: a suffix name is a string, and the rules of a Store are a list of rules *)
NodeOptionsQ[head_Symbol, options_List] :=
  SubsetQ[OptionName /@ Keys[Options[head]], OptionName /@ Keys[options]] &&
  (head === Load || StringQ[OptionValue[head, options, SuffixName]]) &&
  (head =!= Store || MatchQ[OptionValue[Store, options, ExtraReplaceRules], {(_Rule | _RuleDelayed)...}]);

(* An expression as text for a message; it may be a whole varlist, so only its start is kept *)
ShortText[expr_] :=
  StringTake[ToString[expr, InputForm], UpTo[200]];

QuotedList[names_List] :=
  StringRiffle["\"" <> ToString[#] <> "\""& /@ names, ", "];

(* The stages a program stores of one component, for a message: "none" where it stores no part *)
StagesText[{}] :=
  "none";

StagesText[stages_List] :=
  QuotedList[stages];

SuffixText[""] := "";

SuffixText[suffix_String] := " with SuffixName \"" <> suffix <> "\"";

(*
  A statement is what crosses to a backend, one per component: Backend.wl
  says what its fields are. These three functions are its one writer, and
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

(*
  The statement of one part of an equation that is set in parts: a Store
  statement like any other, so a formatter gets nothing new and the guard
  of lowering, the value loads and what is kept across a barrier read it
  as they read a Store. The bound node says what the part is assigned to,
  "Target", with which mode, and what is added to it, "Carried": the
  variable of the equation, or the variable the equation is summed in
  (BindPart below). The component of that variable is the one that is of
  the component of the equation: its "BaseSlot" is the slot of that
  component, which binding wrote (ComponentSplits in Component.wl), so no
  name is taken apart.
  The part and what it carries are one expression before values are put in
  and before the right-hand side is simplified (ComputePartValue in
  Equation.wl). A part takes no rules, and RealCoefficients is its last
  step as it is that of a Store.
*)
SumComponent[sum_Association, of_Association] :=
  SelectFirst[sum["Components"], #["BaseSlot"] === of["Slot"]&];

PartStatement[config_Association, node_Association, variable_Association, component_Association] :=
  With[{target = node["Target"], carried = node["Carried"]},
    <|
      "Kind" -> "Store",
      "Mode" -> node["Mode"],
      "Variable" -> target,
      "Component" -> If[target["Head"] === variable["Head"], component, SumComponent[target, component]],
      "Base" -> BaseRecord[target],
      "RHS" ->
        Replace[
          ComputePartValue[
            variable["Chart"], component["Comp"], node["Suffix"], node["Stage"],
            If[carried === None, 0, SumComponent[carried, component]["Comp"]],
            config["SimplifyEquation"]
          ],
          value : Except[_Missing] :> RealCoefficients[config["RealCoefficients"], value]
        ],
      "Config" -> config
    |>
  ];

Protect[LoadStatement, StoreStatement, PartStatement];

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

(* A node as a record, its options read once, or None if it is no node. subject: a varlist, or one component, which like a varlist is an expression with a symbol for its head, or the head of a variable, a symbol *)
ParseNode[(head : Load | Store)[subject : _Symbol[___] | _Symbol, mode_String, options : (_Rule | _RuleDelayed)...]] /; NodeOptionsQ[head, {options}] :=
  <|
    "Kind" -> $Kinds[head],
    "Mode" -> mode,
    "Subject" -> subject,
    "Suffix" -> If[head === Store, OptionValue[Store, {options}, SuffixName], ""],
    "Rules" -> If[head === Store, OptionValue[Store, {options}, ExtraReplaceRules], {}]
  |>;

(* A Contribution is about one variable, named by its head, or one component: it takes no varlist. It lowers to Store statements, and its mode is known once it is bound *)
ParseNode[Contribution[subject : Except[_List, _Symbol[___] | _Symbol], stage_String, options : (_Rule | _RuleDelayed)...]] /; NodeOptionsQ[Contribution, {options}] :=
  <|
    "Kind" -> "Store",
    "Subject" -> subject,
    "Suffix" -> OptionValue[Contribution, {options}, SuffixName],
    "Rules" -> {},
    "Stage" -> stage
  |>;

ParseNode[_] :=
  None;

(*
  What a node is about, one element per variable: {variable record,
  component records}, or Problem[tag, arguments...] where it names none. A
  variable is named by its head and stands for all of its components
  (SubjectOfHead): a head that is not bound has none, whether it is
  declared or a symbol nothing declared. An element of a varlist is the
  head, or a var, which names its variable by its head, and a head that is
  not in a list is the varlist of that one. One component names its
  variable by its head too, and must be one of its independent components:
  the mirror of a symmetric pair is none, and neither is the tensor with
  its abstract indices.

  Whether a var is a var spec is asked of Variable.wl, which answers
  (VarProblem) and stops nothing, like every other question of the check.
  The answer is the message ParseVar would stop with, so the problem says
  it: its text is that of ParseVar, with each argument cut short. A symbol
  is not asked: it is a head.
*)
VarProblemText[tag_String, arguments___] :=
  ToString[StringForm[MessageName[ParseVar, tag], Sequence @@ (ShortText /@ {arguments})]];

SubjectOfHead[head_Symbol] :=
  With[{variable = DeclaredVariable[head]},
    If[BoundQ[variable],
      {variable, variable["Components"]}
      ,
      Problem["EUnbound", head]
    ]
  ];

Subjects[varlist_List] :=
  Function[var,
    If[Head[var] === Symbol,
      SubjectOfHead[var]
      ,
      Replace[
        VarProblem[var]
        ,
        {
          {tag_String, arguments___} :> Problem["EVar", ShortText[var], VarProblemText[tag, arguments]],
          None :> SubjectOfHead[VarHead[var]]
        }
      ]
    ]
  ] /@ varlist;

Subjects[head_Symbol] :=
  {SubjectOfHead[head]};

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

(*
  A Field node becomes the Load nodes it stands for: the first step of
  Generate, before a node is bound, so a problem of one of these loads is
  reported with the position the load has among the expanded nodes.

  Which variables belong to a field is in the records: a derivative and a
  dissipation each declare the field they are of, and the store answers
  which bound variables name a given one (RelatedVariables in Variable.wl).
  Which component of such a variable is of the component the node names is
  in the component records: "BaseSlot" is the slot of that component
  (ComponentSplits in Component.wl). No name is taken apart, and the node
  names nothing but the component.

  With which load each is read is the backend's to say, in its table:

    "Field" -> <|"Stencils" -> {"First", "Second"}, "Derivative" -> "Stencil", "Dissipation" -> "Dissipation"|>

  "Stencils" are the two modes of the stencils of a component, by the
  highest order of the derivatives that are read from them, 1 or 2, and
  the other two are the modes of what is read. So no mode is named here,
  and the loads are checked like those a script writes: a variable the
  mode has no formatter for, or one that does not declare the relation the
  formatter reads, is a problem of its Load node.

  The nodes of Field[gamt[{1, -cart}, {2, -cart}], atPoint], where dgamt,
  ddgamt and dissgamt are bound:

    Load[gamt[{1, -cart}, {2, -cart}], "Second"]              the highest order is 2
    atPoint                                                   where it stood
    Load[dgamt[{k, -cart}, {1, -cart}, {2, -cart}], "Stencil"]              k = 1, 2, 3
    Load[ddgamt[{k, -cart}, {l, -cart}, {1, -cart}, {2, -cart}], "Stencil"] k <= l
    Load[dissgamt[{1, -cart}, {2, -cart}], "Dissipation"]

  The derivatives are by their order, and those of one order in the order
  they were bound. The components of a derivative are in the order of its
  records, one block per direction, so the ones of one component of the
  field come in the order of the directions.

  The load of the stencils is always there. A component that is none of a
  bound variable has nothing that is read from its stencils, and the check
  reports its load: the variable is not bound, or the component is not an
  independent one. atPoint is nodes like any others, so a Field among them
  is expanded too.

  A node that is not expanded is passed on as it is: a Load, a Store, a
  line, and what is no node at all. A Field node is passed on where the
  table has no "Field", or one of another shape, and where the node itself
  is of another shape: BindNode below says which.
*)
FieldModes[table_Association] :=
  Replace[
    Lookup[table, "Field", None],
    Except[KeyValuePattern[{"Stencils" -> {_String, _String}, "Derivative" -> _String, "Dissipation" -> _String}]] -> None
  ];

(* The record of a component, written in xAct's notation, of a bound variable, or a Missing: its head is not bound, or it is no independent component *)
BoundComponent[component_] :=
  With[{variable = DeclaredVariable[Head[component]]},
    If[BoundQ[variable],
      FindComponent[variable, component]
      ,
      Missing["NotBound", Head[component]]
    ]
  ];

(* The loads of the components of a variable that are of one component of the variable its relation names: those at the slot of that component *)
RelatedLoads[related_Association, of_Association, mode_String] :=
  Load[#["Comp"], mode]& /@ Select[related["Components"], #["BaseSlot"] === of["Slot"]&];

ExpandField[table_Association, node : Field[component : Except[_List, _Symbol[___]], atPoint_List : {}]] :=
  With[{modes = FieldModes[table], of = BoundComponent[component]},
    If[modes === None,
      {node}
      ,
      With[
        {
          (* by order, and those of one order as they were bound *)
          derivatives = If[MissingQ[of], {}, Catenate[Values[KeySort[GroupBy[RelatedVariables[Head[component], "DerivativeOf"], #["Order"]&]]]]],
          dissipations = If[MissingQ[of], {}, RelatedVariables[Head[component], "DissipationOf"]]
        },
        Join[
          {Load[component, modes["Stencils"][[Max[1, #["Order"]& /@ derivatives]]]]},
          ExpandNodes[table, atPoint],
          Catenate[RelatedLoads[#, of, modes["Derivative"]]& /@ derivatives],
          Catenate[RelatedLoads[#, of, modes["Dissipation"]]& /@ dissipations]
        ]
      ]
    ]
  ];

ExpandField[table_Association, node_] :=
  {node};

(* A list of nodes, flattened, with each Field node expanded: the nodes a Field node is handed, and those of a stage *)
ExpandNodes[table_Association, nodes_List] :=
  Catenate[ExpandField[table, #]& /@ Flatten[nodes]];

Protect[ExpandField];

(*
  A stage of the kernel is a block of nodes with a name, an element of a
  program, and an association of stages is its rules, in order:

    "GtDDU" -> {Store[GtDDU, "Temp"], Contribution[R]}
    <|"gamt" -> {...}, "GtDDU" -> {...}|>

  Flatten enters lists only, so rules and associations reach this step
  whole. Keep each block together until its parts have been expanded.
  Empty and repeated blocks remain visible even when they add no nodes.

  The nodes of a block are those of any list of nodes, with each Field
  node among them expanded. A Contribution among them that names no stage
  gets the name of the block (PartAtStage), also one a Field node was
  handed, and one that names a stage keeps it, so the nodes of a program
  without blocks mean in a block what they mean there. Contribution[All]
  is left as it is: it names no head, and Generate puts the nodes it
  stands for in its place in a step of its own (ExpandParts below).

  Like ExpandField this step checks nothing. A rule whose left side is no
  string or whose right side is no list is passed on as it is, and so is a
  rule or an association among the nodes of a block, since a block holds
  no block: BindNode reports each as what is no node. A Contribution
  without a stage that stands in no block is passed on too, and is no node.

  A node outside a block has None for its stage. Its position, like that
  of a node inside a block, is counted after expansion.
*)
PartAtStage[name_String][Contribution[subject : Except[All], options : (_Rule | _RuleDelayed)...]] :=
  Contribution[subject, name, options];

PartAtStage[name_String][node_] :=
  node;

(* One element of a flattened program, as {the name of its stage or None, the nodes it stands for} *)
ElementNodes[table_Association, name_String -> nodes_List] :=
  {name, PartAtStage[name] /@ ExpandNodes[table, nodes]};

ElementNodes[table_Association, element_] :=
  {None, ExpandField[table, element]};

ProgramBlocks[table_Association, program_List] :=
  ElementNodes[table, #]& /@ Catenate[Replace[Flatten[program], {stages_Association :> Normal[stages], element_ :> {element}}, {1}]];

BlockStages[blocks_List] :=
  DeleteCases[First /@ blocks, None];

(* One name per node. Generate uses the actual block names for diagnostics.
   StageTable first assigns each unlabelled element to the next block. *)
NodeStages[blocks_List, names_List] :=
  Catenate[MapThread[ConstantArray[#1, Length[Last[#2]]]&, {names, blocks}]];

(*
  Contribution[All] in a block stands for the Contribution nodes of every
  part at the stage of the block that no other Contribution of the block
  stores. Which equations have a part at a stage follows the stage table,
  and the table the order of the stages, so a block that is moved keeps
  this node and stores what is there in its new place.

  It expands inside its block before binding. Its nodes are checked and
  counted like those a script writes: a position counts them, as it counts the loads of a
  Field node. It reads the equations that are set in parts, so it is a
  step of Generate alone. StageTable is asked before they are set and
  leaves the node as it is.

  What a block stores by name is the parts of its Contribution nodes at
  the stage of the block, each as {head, suffix name, component}: a head
  stands for all of its components (Subjects), and a node that names
  another stage stores no part at this one. What is left is asked per
  equation, in the order the equations were set in parts (StagedEquations
  in Equation.wl), for those that have a part at the stage
  (EquationStages), each with the suffix name it was set with:

    none of its components is stored by name    Contribution[head, stage, SuffixName -> suffix]
    some are                                    Contribution[component, stage, SuffixName -> suffix],
                                                for each one left, in the order of the variable
    all are                                     nothing

  So a block that stores one component where it needs it leaves the others
  to this node, and a stage where nothing is left gets no node and no
  message. A variable that is not bound has no component, so its head is
  left whole and the check reports it.

  Like the two steps before it this one checks nothing. Only
  Contribution[All] in a block is replaced: with an option, or outside a
  block, it is passed on and is no node. Two of them in one block each
  become the same nodes, and the check of the parts reports the parts that
  are stored twice.
*)
PartsStoredByName[name_String, node_] :=
  Replace[
    ParseNode[node],
    {
      parsed : KeyValuePattern["Stage" -> name] :>
        Replace[
          First[Subjects[parsed["Subject"]]],
          {
            {variable_Association, components_List} :> ({variable["Head"], parsed["Suffix"], #["Comp"]}& /@ components),
            _ :> {}
          }
        ],
      _ :> {}
    }
  ];

(* The Contribution nodes of what is left of one equation at a stage. stored is the parts the block of the stage stores by name *)
PartsLeft[name_String, stored_List, {head_Symbol, suffix_String}] :=
  With[{variable = DeclaredVariable[head]},
    With[{components = If[BoundQ[variable], #["Comp"]& /@ variable["Components"], {}]},
      With[{left = Select[components, !MemberQ[stored, {head, suffix, #}]&]},
        Which[
          !MemberQ[EquationStages[head, suffix], name], {},
          left === components, {Contribution[head, name, SuffixName -> suffix]},
          True, Contribution[#, name, SuffixName -> suffix]& /@ left
        ]
      ]
    ]
  ];

ExpandParts[{name_String, nodes_List}] /; MemberQ[nodes, Contribution[All]] :=
  With[{stored = Catenate[PartsStoredByName[name, #]& /@ nodes]},
    With[{parts = Catenate[PartsLeft[name, stored, #]& /@ StagedEquations[]]},
      {name, Catenate[If[# === Contribution[All], parts, {#}]& /@ nodes]}
    ]
  ];

ExpandParts[block_] :=
  block;

(*
  A stage where no part is left gets no node, and that is no problem of
  the stage: which stages have a part follows their order. But where no
  equation that is set in parts has a part at any stage that has
  Contribution[All], the nodes of the program store nothing at all. That
  is a script that set its equation without Stages: the equation is set
  whole, no Contribution names it, so nothing else reports it, and the
  file would never store it. It is a problem of the program and of no
  node, so it has no position: {"EAll", "stage" or "stages", the names of
  the stages that have the node}. blocks are those ProgramBlocks returns,
  before the node is replaced.
*)
AllProblems[blocks_List] :=
  With[{stages = DeleteDuplicates[Cases[blocks, {name_String, nodes_List} /; MemberQ[nodes, Contribution[All]] :> name]]},
    If[stages === {} || AnyTrue[StagedEquations[], IntersectingQ[EquationStages @@ #, stages]&],
      {}
      ,
      {{"EAll", If[Length[stages] == 1, "stage", "stages"], QuotedList[stages]}}
    ]
  ];

(*
  A stage is one block of nodes, so a name that two blocks have is a
  problem: the parts at a stage would stand in two places. It is a problem
  of the program and of no node, so it has no position: {"EStageTwice",
  the name}, one per name, in the order the names first stand in.
*)
StageProblems[stages_List] :=
  {"EStageTwice", QuotedList[{#}]}& /@ Keys[Select[Counts[stages], # > 1&]];

BindNode[table_Association, line_String, position_Integer] :=
  line;

(* A Field node that is still there was not expanded: the backend states no loads for a field, or the node is no Field of a component and a list of nodes *)
BindNode[table_Association, node_Field, position_Integer] :=
  Problems[
    {
      If[FieldModes[table] === None,
        {"EField", position, table["Name"], ShortText[node]}
        ,
        {"ENode", position, ShortText[node]}
      ]
    }
  ];

(* The problem of a mode the table has no key for under a kind, in a list, or {} *)
ModeProblems[table_Association, kind_String, mode_String] :=
  With[{modes = AcceptedModes[table, kind]},
    If[MemberQ[modes, mode],
      {}
      ,
      {{"EMode", table["Name"], kind, mode, If[modes === {}, "It has no " <> kind <> " mode.", "It accepts " <> QuotedList[modes] <> "."]}}
    ]
  ];

(*
  Where a part stands among the stages of its equation decides what it is
  assigned to, with which mode, and whether the sum so far is added:
  {target, mode, carried}. variable is the record of the variable of the
  equation, and sum that of the bound variable that declares SumOf of it,
  or None where none does.

    the part is       a variable declares SumOf       none does
    the first         sum, "Begin"                    variable, "Begin"
    between           sum, "AddTo"                    variable, "AddTo"
    the last          variable, "Out", with sum       variable, "AddTo"
    the only one      variable, "Out"                 variable, "Begin"

  So an equation with a sum variable is summed in it and written to its
  own variable with its last part, which is how a time derivative reaches
  the grid once, and an equation without one is built in its own variable,
  which is then a temporary: "Begin" declares what it assigns to, and the
  defaults have it for no other storage, so the check of the node stops at
  a variable of a grid that no bound variable declares SumOf of.
  The three modes are named here, once, as the mode of the load that is
  placed is named below: they are stores every backend has
  ($BackendDefaults in Backend.wl), and a script names none of them for a
  part.
*)
$PartModes = <|"Begin" -> "Begin", "Add" -> "AddTo", "Write" -> "Out"|>;

PartPlace[variable_Association, sum_, stages_List, stage_String] :=
  With[{first = stage === First[stages], last = stage === Last[stages]},
    Which[
      sum =!= None && last,
        {variable, $PartModes["Write"], If[first, None, sum]}
      ,
      first,
        {Replace[sum, None -> variable], $PartModes["Begin"], None}
      ,
      True,
        {Replace[sum, None -> variable], $PartModes["Add"], None}
    ]
  ];

(*
  What a Contribution is about, and where its part stands: {subject,
  target, mode, carried}, or Problem[tag, arguments...]. The subject is
  that of any node, one variable with its components or with the one
  component. Its equation must be set in parts under the suffix name of
  the node, and the stage of the node must be one of its stages
  (EquationStages in Equation.wl). The sum variable is the bound variable
  that declares SumOf of the head (RelatedVariables in Variable.wl), and
  two of them are a problem: an equation is summed in one temporary.
*)
PartPlan[problem_Problem, suffix_String, stage_String] :=
  problem;

PartPlan[subject : {variable_Association, components_List}, suffix_String, stage_String] :=
  With[{head = variable["Head"], stages = EquationStages[variable["Head"], suffix], sums = RelatedVariables[variable["Head"], "SumOf"]},
    Which[
      MissingQ[stages],
        Problem["EStaged", head, SuffixText[suffix]]
      ,
      !MemberQ[stages, stage],
        Problem["EStage", head, SuffixText[suffix], stage, QuotedList[stages]]
      ,
      Length[sums] > 1,
        Problem["ESum", head, HeadsText[#["Head"]& /@ sums]]
      ,
      True,
        Prepend[PartPlace[variable, First[sums, None], stages, stage], subject]
    ]
  ];

(*
  Binding a Contribution: the bound node is that of a Store, with the stage
  of its part and three fields more, so lowering looks nothing up. "Mode"
  is the mode its place gives it, "Target" the record of the variable the
  part is assigned to, and "Carried" that of the variable whose component
  is added to the part, or None. The backend is asked for the formatter of
  the target, as it is for the variable of a Store.
*)
BindPart[table_Association, parsed_Association, position_Integer] :=
  Replace[
    PartPlan[First[Subjects[parsed["Subject"]]], parsed["Suffix"], parsed["Stage"]],
    {
      Problem[tag_String, arguments___] :> Problems[{{tag, position, arguments}}],
      {subject_, target_Association, mode_String, carried_} :>
        Replace[
          Replace[ModeProblems[table, "Store", mode], {} :> DeleteCases[{FormatterProblem[table, "Store", mode, target, BaseRecord[target]]}, None]],
          {
            {} :> Join[parsed, <|"Mode" -> mode, "Position" -> position, "Subjects" -> {subject}, "Target" -> target, "Carried" -> carried|>],
            problems_List :> Problems[Insert[#, position, 2]& /@ problems]
          }
        ]
    }
  ];

BindNode[table_Association, node_, position_Integer] :=
  Module[{parsed = ParseNode[node], modeproblems, subjects, problems},
    If[parsed === None,
      Return[Problems[{{"ENode", position, ShortText[node]}}]]
    ];
    If[KeyExistsQ[parsed, "Stage"],
      Return[BindPart[table, parsed, position]]
    ];
    modeproblems = ModeProblems[table, parsed["Kind"], parsed["Mode"]];
    subjects = Subjects[parsed["Subject"]];
    problems =
      Join[
        modeproblems,
        Join @@ (SubjectProblems[table, parsed, modeproblems === {}, #]& /@ subjects)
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

(*
  The parts of the equations, checked with the nodes and before anything
  is computed: the program stores the parts of every component of every
  equation that is set in parts (StagedEquations in Equation.wl), each
  once and in the order of the stages of the equation (EquationStages). A
  program may put the parts of different equations, and of different
  components, in any order among each other, and that order is the
  script's: it is what was timed. Within one component the order is that
  of the stages, since a part is added where its stage has what it reads.
  So a part that is left out, one that is there twice and two that are
  the other way round are each a problem, and so is an equation that is
  set in parts and has no part in the program.

  bound is the nodes as BindNode returned them, and the parts the program
  stores are those of its bound Contribution nodes, in their order. A
  problem is of a component and of no node, so it has no position:
  {"EParts", the component, the stages of its equation, the stages the
  program stores}. An equation whose variable is not bound has no
  components, and is one problem.
*)
(* The parts a bound Contribution stores, one per component: {head, suffix name, component} -> stage *)
StoredParts[node_Association] :=
  Function[{variable, components},
    ({variable["Head"], node["Suffix"], #["Comp"]} -> node["Stage"])& /@ components
  ] @@ First[node["Subjects"]];

PartProblems[bound_List] :=
  With[{stored = GroupBy[Catenate[StoredParts /@ Select[bound, AssociationQ[#] && KeyExistsQ[#, "Stage"]&]], First -> Last]},
    Catenate[
      Function[{head, suffix},
        With[{variable = DeclaredVariable[head], stages = EquationStages[head, suffix]},
          If[BoundQ[variable],
            Function[component,
              With[{has = Lookup[stored, Key[{head, suffix, component["Comp"]}], {}]},
                If[has === stages,
                  Nothing
                  ,
                  {"EParts", ShortText[component["Comp"]] <> SuffixText[suffix], QuotedList[stages], StagesText[has]}
                ]
              ]
            ] /@ variable["Components"]
            ,
            {{"EParts", ToString[head] <> SuffixText[suffix], QuotedList[stages], StagesText[{}]}}
          ]
        ]
      ] @@@ StagedEquations[]
    ]
  ];

(* A reload assigns to the mutable local of the same component. Only the
   backend knows which loads declare that local and which require it.
   Visit bound loads in program order, before evaluating any equation. *)
ReloadProblems[table_Association, bound_List, stageof_List] :=
  Module[{mutable = <||>},
    Catenate[
      Function[node,
        Catenate[
          Function[{variable, components},
            Switch[ValueLoadRole[table, node["Mode"], variable["Storage"]],
              "Mutable",
                Scan[(mutable[#["Comp"]] = True)&, components];
                {},
              "Reload",
                Function[component,
                  {"EReload", node["Position"], StageText[stageof[[node["Position"]]]], ShortText[component["Comp"]]}
                ] /@ Select[components, !KeyExistsQ[mutable, #["Comp"]]&],
              _, {}
            ]
          ] @@@ node["Subjects"]
        ]
      ] /@ Cases[bound, KeyValuePattern["Kind" -> "Load"]]
    ]
  ];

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

(* Every problem is reported, and then the run stops once: a program without a problem goes on *)
StopAtProblems[{}] :=
  Null;

StopAtProblems[problems_List] := (
  ReportProblems[problems];
  Stop[Generate::EProblems, Length[problems], If[Length[problems] == 1, "problem", "problems"]]
);

(*
  Lowering: a bound node becomes its statements, one per component record,
  in the order binding gave them. A line of text is passed on as it is. The
  same statements are made for every backend; the right-hand sides are
  evaluated here, which is where the time of a large program goes, so it
  starts after every node is bound. A bound Contribution is lowered like a
  bound Store, each component to the statement of its part (PartStatement
  above), through the same guard.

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
    With[{statement = If[KeyExistsQ[node, "Stage"], PartStatement, StoreStatement][config, node, variable, component]},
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
  The reads of the statements: what a node of the program stores or loads
  is read after that node. It is asked once the right-hand sides are
  evaluated, since what an equation reads is known for certain only then,
  and before a load is placed, so the statements are the script's own and
  each is of one node: lowered is the statements of each bound node, in
  the order of the nodes. The order of the nodes is the script's, and the
  text a backend writes of them may be one scope of declarations, so a
  stage that is moved before the stage that stores what it reads would be
  written all the same: as a file that does not compile, or as one that
  reads a sum that is not whole yet and gives other numbers.

  A statement stores or loads its component where its node brings the
  component into scope, which is what StageTable asks of a node
  (BringsIntoScopeQ below): a Store of a component of a temporary, a Load
  of one that the table does not mark with Declares, and a Load of a
  value at the point that the table marks with LoadsValue. So no mode is
  named here. A Store statement reads a
  component where its right-hand side holds the "Expr" of the component,
  the test the value loads are placed with (PlaceValueLoads below), here
  for every component that a statement stores or loads. A component is
  known by that "Expr", which is what a statement assigns to.

    what is read                                   is readable after
    a temporary, a derivative, a dissipation       the first statement that stores or loads it
    a sum, and a variable that is summed in        its last part: the last statement that
    itself                                         stores it
    a value at the point that a node loads         the first statement that loads it, where
                                                   no line of text stands between

  Parts are added to a component that a Contribution stores, so it is
  whole after the last of them (ReadableFrom). A read is too early where
  it stands before the place its component is readable from
  (FirstReadBefore), and a variable has one problem however many of its
  components are read too early: the first such read, with the node that
  stores or loads what it reads. The problems are in the order of those
  reads.

  Two reads are held to nothing. A value that no node loads is loaded by
  Generate before its first read (PlaceValueLoads), so a stage that loads
  no value stands wherever its temporaries allow. And what no node of the
  program stores or loads may come from around the body.

  A read of a value is held to the load of the script only where the two
  are in one scope for certain. A line of text may close the scope of the
  read and open another, which Generate does not read, and the Load is
  then the one the later scope needs: Generate places a load once in a
  file. So a read of a value is too early only where no line of text but
  a blank one stands between it and the Load (ScopeStart). Without the
  stop such a program declares the local twice in one scope, which a
  compiler refuses, so nothing wrong is run. A temporary and a sum are
  held to their nodes across any line: a sum that is read too early
  compiles and gives other numbers.

  A problem is {"ERead", the position of the node that reads, its stage,
  the head of the variable, the position of the node that stores or loads
  it, its stage, "stores" or "loads"}. stageof is the name of the stage
  each node stands in, or None (NodeStages above), and a stage is
  written as the message has it (StageText), between two commas, which is
  nothing for a node that stands in none.
*)
StageText[None] :=
  "";

StageText[name_String] :=
  ", in the stage \"" <> name <> "\",";

(* Whether a statement stores or loads its component: a line of text does neither *)
StoresOrLoadsQ[table_Association, line_String] :=
  False;

StoresOrLoadsQ[table_Association, statement_Association] :=
  BringsIntoScopeQ[table, statement, statement["Variable"]];

(* The place a component is readable from. places are those of the statements that store or load it, in order, and nodeof is the position of the node of each statement *)
ReadableFrom[bound_List, nodeof_List, places_List] :=
  If[AnyTrue[places, KeyExistsQ[bound[[nodeof[[#]]]], "Stage"]&], Last[places], First[places]];

(* Whether a line of text is blank: such a line closes no scope *)
BlankLineQ[line_String] :=
  StringMatchQ[line, WhitespaceCharacter...];

(* The place a read is held to a statement from: for a load of a value, that of the last line of text before it that is not blank, and 0 for any other statement. texts are the places of those lines, in order *)
ScopeStart[table_Association, statement_Association, texts_List, place_Integer] :=
  If[statement["Kind"] === "Load" && LoadEffect[table, statement["Mode"], statement["Variable", "Storage"]] === "Value",
    Last[Select[texts, # < place&], 0]
    ,
    0
  ];

(* The place of the first Store statement between two places whose right-hand side holds an expression, or None. reads are the Store statements as {place, right-hand side}, in order *)
FirstReadBefore[reads_List, expr_, after_Integer, place_Integer] :=
  First[SelectFirst[Select[reads, after < First[#] < place&], !FreeQ[Last[#], Verbatim[expr]]&, {None}]];

ReadProblems[table_Association, bound_List, lowered_List, stageof_List] :=
  Module[{statements = Catenate[lowered], nodeof, reads, places, texts, early},
    nodeof = Catenate[MapIndexed[ConstantArray[First[#2], Length[#1]]&, lowered]];
    reads = Cases[Transpose[{Range[Length[statements]], statements}], {place_, statement_Association} /; statement["Kind"] === "Store" :> {place, statement["RHS"]}];
    (* the places each component is stored or loaded at, by its "Expr" *)
    places = GroupBy[Select[Range[Length[statements]], StoresOrLoadsQ[table, statements[[#]]]&], statements[[#]]["Component", "Expr"]&];
    (* the places of the lines of text that may close a scope *)
    texts = Select[Range[Length[statements]], StringQ[statements[[#]]] && !BlankLineQ[statements[[#]]]&];
    (* {the place of the first read that is too early, the place the component is readable from}, for each component that has such a read *)
    early =
      KeyValueMap[
        Function[{expr, at},
          With[{from = ReadableFrom[bound, nodeof, at]},
            {FirstReadBefore[reads, expr, ScopeStart[table, statements[[from]], texts, from], from], from}
          ]
        ],
        places
      ];
    early = Sort[DeleteCases[early, {None, _}]];
    (* one per variable, its first *)
    Function[{reader, from},
      {
        "ERead",
        nodeof[[reader]], StageText[stageof[[nodeof[[reader]]]]],
        statements[[from]]["Variable", "Head"],
        nodeof[[from]], StageText[stageof[[nodeof[[from]]]]],
        If[statements[[from]]["Kind"] === "Load", "loads", "stores"]
      }
    ] @@@ (First /@ Values[GroupBy[early, statements[[Last[#]]]["Variable", "Head"]&]])
  ];

(*
  Placing the value loads: the last step of lowering. A component of a
  value storage is a local of its bare name, which a Load statement
  declares, and no node of the program has to say where: the load is put
  before the first Store statement whose right-hand side reads the
  component. Where a load stands decides how long the value is held, and
  the C compiler cannot move a load across a store it cannot prove
  independent, so a value is loaded where it is first read and not before.

  The statements are walked in order, with the value components in scope:
  - a Load statement whose formatter the table marks with LoadsValue
    brings its component into scope where it stands (LoadEffect in
    Backend.wl). That is how a script loads a component itself, say before
    a branch of the C code that would close over the load, and a backend
    may have more than one such load: one that declares the local, and
    one that reads the value into it again;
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
  named here, once: it is the one mode core names, and it is named only
  for the load that is put. Which loads of a script bring a value into
  scope is the table's to say, so a table that has a formatter of its own
  for this mode on a value storage marks it, like any other: without the
  mark the load of the script brings nothing into scope, and the load is
  put a second time.
*)
$ValueLoadMode = "In";

ValueComponents[] :=
  Catenate[Function[variable, {variable, #}& /@ Select[variable["Components"], KeyExistsQ[#, "Local"]&]] /@ BoundVariables[]];

PlaceValueLoads[config_Association, table_Association, {}, statements_List] :=
  statements;

PlaceValueLoads[config_Association, table_Association, values : {{_Association, _Association}..}, statements_List] :=
  Module[{inscope = <||>},
    Join @@
      Function[statement,
        Which[
          StringQ[statement],
            {statement}
          ,
          statement["Kind"] === "Load",
            If[LoadEffect[table, statement["Mode"], statement["Variable", "Storage"]] === "Value",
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
  What the statements keep across their barriers: the one question asked
  of the lowered statements, after the value loads are placed and before
  anything is rendered. A barrier is a place where the threads of a kernel
  wait for each other, and a value at the point that is loaded before one
  and read after it is held across it. What is held there is a property of
  the kernel that its numbers do not show: the statements give the same
  numbers whatever they keep. So a script states what its kernel keeps, on
  the Generate call, and a program that keeps anything else is not
  generated.

  The statements are read as events, by what the table says of each load
  (LoadEffect in Backend.wl), so no mode is named here:
  - a Load statement whose formatter is marked with Barrier is a barrier of
    its variable;
  - a Load statement whose formatter is marked with LoadsValue loads its
    component. One that was placed is a statement like one the script
    wrote, so a read is never a load;
  - a Store statement reads the components of its "Reads" (PlaceValueLoads
    above).
  A component is kept across a barrier when it is loaded before the barrier
  and read after it, before it is loaded again. The answer is by variable,
  the form a script states it in: the variable of a barrier, to the
  variables that have a component kept across one of its barriers. They are
  in the order their values are first loaded, and the barriers in the order
  of the statements. A component is named by its "Comp", as the loads in
  scope are, and its variable is that of the statement that loads it.
*)
KeptEvents[table_Association, line_String] :=
  {};

KeptEvents[table_Association, statement_Association] :=
  If[statement["Kind"] === "Load",
    Replace[
      LoadEffect[table, statement["Mode"], statement["Variable", "Storage"]],
      {
        "Barrier" :> {{"Barrier", statement["Variable", "Head"]}},
        "Value" :> {{"Load", statement["Variable", "Head"], statement["Component", "Comp"]}},
        _ :> {}
      }
    ]
    ,
    {{"Read", #["Comp"]& /@ Lookup[statement, "Reads", {}]}}
  ];

KeptAcrossBarriers[table_Association, statements_List] :=
  Module[{events, headof, held, read, kept},
    events = Catenate[KeptEvents[table, #]& /@ statements];
    (* the variable of each component that is loaded, in the order the components are first loaded *)
    headof = Association[Cases[events, {"Load", head_, comp_} :> (comp -> head)]];
    (* held[[k]]: the components loaded before event k *)
    held =
      FoldList[
        Function[{comps, event}, If[First[event] === "Load", Union[comps, {Last[event]}], comps]],
        {},
        events
      ];
    (* read[[k]]: the components read at event k or after it, before they are loaded again *)
    read =
      Reverse[
        FoldList[
          Function[{comps, event},
            Switch[First[event],
              "Read", Union[comps, Last[event]],
              "Load", Complement[comps, {Last[event]}],
              _, comps
            ]
          ],
          {},
          Reverse[events]
        ]
      ];
    kept =
      MapIndexed[
        Function[{event, at},
          If[First[event] === "Barrier",
            Last[event] -> Intersection[held[[First[at]]], read[[First[at] + 1]]]
            ,
            Nothing
          ]
        ],
        events
      ];
    Merge[
      kept,
      Function[comps,
        With[{heads = Lookup[headof, Catenate[comps]]},
          Select[DeleteDuplicates[Values[headof]], MemberQ[heads, #]&]
        ]
      ]
    ]
  ];

Protect[KeptAcrossBarriers];

(*
  What the script states is the option KeptAcrossBarriers of Generate, in
  the form the walk answers in. The two are compared by the variable of the
  barrier, as sets, and a variable that one of them does not name keeps
  nothing there. The option is empty unless the script gives it, so a
  program without a barrier has nothing to compare, and a program that
  keeps a value and states none stops: a script that loses the option does
  not generate as before. A table that names a barrier the program does not
  have stops too.

  A kernel that is not timed yet has no table to state: every order of
  its stages keeps other values. So the option takes Automatic in place of
  a table, and then nothing is compared: the file is written whatever the
  program keeps, and what it keeps is printed as the option, on one line
  (KeptLine), for the script to state once an order is timed. The line is
  printed in quiet mode too: it is an answer of the run.

  A difference is the text of one barrier for Generate::EKept: its
  variable, what the program keeps and what the script states, each in the
  order it was given. Every difference is in the one message, so the
  message has the table to write.
*)
HeadsText[{}] :=
  "nothing";

HeadsText[heads_List] :=
  StringRiffle[ToString /@ heads, ", "];

KeptDifferences[stated_Association, kept_Association] :=
  Function[head,
    With[{keeps = Lookup[kept, head, {}], states = Lookup[stated, head, {}]},
      If[Union[keeps] === Union[states],
        Nothing
        ,
        ToString[head] <> " the program keeps " <> HeadsText[keeps] <> ", and the script states " <> HeadsText[states]
      ]
    ]
  ] /@ DeleteDuplicates[Join[Keys[kept], Keys[stated]]];

(* What a program keeps, as the option a script states it with: the text a script evaluates to that option *)
KeptLine[kept_Association] :=
  ToString[KeptAcrossBarriers -> kept, InputForm];

(*
  The option of Generate is named here once, with what a call without it
  states. Like the options of a node it is read by name, and it has the
  shape the comparison reads: an association from the head of a variable to
  a list of heads. Automatic is the one other value, and states nothing.
*)
Options[Generate] = {KeptAcrossBarriers -> <||>};

GenerateOptionsQ[options_List] :=
  SubsetQ[OptionName /@ Keys[Options[Generate]], OptionName /@ Keys[options]] &&
  With[{stated = OptionValue[Generate, options, KeptAcrossBarriers]},
    stated === Automatic || (AssociationQ[stated] && MatchQ[Normal[stated], {(_Symbol -> {___Symbol})...}])
  ];

(*
  Generate - the one entry point: resolve the backend, put the nodes of
  each stage, the loads of each Field node and the parts Contribution[All]
  stands for in their place, bind every node, check the parts of the
  equations that are set in parts, then lower, render and write. Nothing
  is computed before every node is bound, and nothing is written before
  the last line is rendered, so a run that stops anywhere leaves no file.
  The configuration is read once and copied into each statement and handed
  to the write, and the values of the
  bound variables are read once, for the guard on each right-hand side.
  The statements are kept by node until their reads are checked: a
  statement that reads what a later node stores or loads is a problem of
  the program, reported like those of the nodes, and a program that has
  one is lowered no further (ReadProblems above).
  The components of the value storages are read once too, for their loads.
  What the statements keep across their barriers is asked once they are
  whole, with their loads, and nothing is rendered for a program that keeps
  what the script does not state. A script that states Automatic is told
  what they keep, and nothing is compared.
*)
Generate[backend_String, file_String, program_List, options : (_Rule | _RuleDelayed)...] /; GenerateOptionsQ[{options}] :=
  Module[{table = ResolveBackend[backend], stated = OptionValue[Generate, {options}, KeptAcrossBarriers], blocks, allproblems, stageof, bound, config, values, lowered, statements, kept, differences},
    blocks = ProgramBlocks[table, program];
    allproblems = AllProblems[blocks];
    blocks = ExpandParts /@ blocks;
    stageof = NodeStages[blocks, First /@ blocks];
    bound = MapIndexed[BindNode[table, #1, First[#2]]&, Catenate[Last /@ blocks]];
    StopAtProblems[Join[
      StageProblems[BlockStages[blocks]], allproblems, Join @@ Cases[bound, Problems[list_List] :> list],
      PartProblems[bound], ReloadProblems[table, bound, stageof]
    ]];
    config = GetConfiguration[];
    values = BoundValues[];
    lowered = NodeStatements[config, values, #]& /@ bound;
    StopAtProblems[ReadProblems[table, bound, lowered, stageof]];
    statements = PlaceValueLoads[config, table, ValueComponents[], Join @@ lowered];
    kept = KeptAcrossBarriers[table, statements];
    If[stated === Automatic,
      System`Print[KeptLine[kept]]
      ,
      differences = KeptDifferences[stated, kept];
      If[differences =!= {},
        Stop[Generate::EKept, StringRiffle[differences, "; across the barriers of "]]
      ]
    ];
    Emit[file, Render[table, statements], config]
  ];

(* Left undefined, a call of another shape would be inert: the script would run to its end, write nothing and report success *)
Generate[arguments___] :=
  Stop[Generate::EArguments, ShortText[{arguments}]];

Generate::EArguments = "Generate takes the name of a backend, the name of the output file and the program, a list: Generate[backend, file, program]. After the program it takes one option, KeptAcrossBarriers, an association from the head of a variable to a list of heads: KeptAcrossBarriers -> <|W -> {gamt, alpha}|>, or Automatic, which compares nothing and prints what the program keeps. It was given the arguments `1`.";

Generate::ENode = "Node `1`: `2` is not a part of a program. A program is made of lines of text, Load[varlist, mode] and Store[varlist, mode] nodes, and lists of these. A node takes the head of a variable, or one component, in place of a varlist. Load takes no option; Store takes SuffixName, a string, and ExtraReplaceRules, a list of rules. Contribution[head, stage] and Contribution[component, stage] are nodes too: of one variable or one component, and a stage, a string; they take SuffixName. Where the backend states the loads of a field, Field[component] and Field[component, nodes] are nodes too: of one component, and a list of nodes. A stage is name -> nodes, and an association of stages is its rules. In a stage, Contribution[head] stores the part at that stage, and Contribution[All] the parts no other node of the stage stores.";

Generate::EStageTwice = "Two stages of the program have the name `1`. A stage is one block of nodes.";

Generate::EAll = "Contribution[All] stands in the `1` `2`, and no equation that is set in parts has a part there, so it stores nothing. An equation is set in parts with SetEQN[{Stages -> table}, var, rhs].";

Generate::EField = "Node `1`: backend \"`2`\" states no loads for a field, so `3` stands for no node. A backend that reads what a field has at the point from its stencils states \"Field\" in its table: \"Stencils\", the two Load modes of the stencils of a component, without and with its second derivatives, and \"Derivative\" and \"Dissipation\", the Load modes of what is read from them.";

Generate::EVar = "Node `1`: `2` is neither a var spec nor the head of a variable: `3` A node takes a varlist, whose elements are var specs, as GridTensors, TileTensors or TempTensors returned them, and heads of bound variables, or one head or one component that is not in a list.";

Generate::EComponent = "Node `1`: `2` is not an independent component of the bound variable `3`. A component is written in xAct's notation, with a number and a chart on each slot, and the mirror of a symmetric pair is not independent.";

Generate::EUnbound = "Node `1`: variable `2` is not bound. Bind it with GridTensors, TileTensors or TempTensors before the program is generated.";

Generate::EBase = "Node `1`: `2` declares `3` -> `4`, which the `5` mode \"`6`\" of backend \"`7`\" reads, and `4` is not bound. Bind `4` with GridTensors, TileTensors or TempTensors.";

Generate::EMode = "Node `1`: backend \"`2`\" has no `3` mode \"`4`\". `5`";

Generate::EStorage = "Node `1`: backend \"`2`\" has no `3` mode \"`4`\" for `5`, which is bound as \"`6`\" storage. `7`";

Generate::ERelation = "Node `1`: `2` declares no `3`, which the `4` mode \"`5`\" of backend \"`6`\" reads. Add `3` -> v to its declaration, where v is the variable it names.";

Generate::EEquation = "Node `1`: no equation is set for `2``3`.";

Generate::EStaged = "Node `1`: no equation of `2``3` is set in parts. A Contribution stores one part of an equation that SetEQN was given a stage table for: SetEQN[{Stages -> table}, lhs, rhs].";

Generate::EStage = "Node `1`: the equation of `2``3` has no part at the stage \"`4`\". Its parts are at the stages `5`.";

Generate::ESum = "Node `1`: `3` each declare SumOf -> `2`. An equation is summed in one temporary: leave SumOf -> `2` on one of them.";

Generate::EParts = "The parts of `1` are at the stages `2`, and the program stores `3`.";

Generate::EReload = "Node `1``2` reloads `3` without a preceding load that declares a mutable local for it.";

Generate::ERead = "Node `1``2` reads `3`, and node `4``5` `6` it after that. What a node of the program stores or loads is read after the node, and a sum after its last part.";

Generate::EProblems = "`1` `2` in the program, nothing was generated.";

Generate::ENoRule = "Node `1`: the equation set for `3``4` gives the component `2` no right-hand side: no rule of it matches the component.";

Generate::EUnboundRead = "Node `1`: the equation set for `2``3` reads `4`, which is declared and not bound, so its components have no value. Bind `4` with GridTensors, TileTensors or TempTensors before the program is generated.";

Generate::ENoValue = "Node `1`: the right-hand side of `2` holds `3`, which is no C code. A tensor that is still there has no value: a variable has values once it is bound, with GridTensors, TileTensors or TempTensors, a tensor defined outside Generato once ComponentValue gives it them, and a tensor on an index the left-hand side does not name has none. A derivative has none either: declare a variable with DerivativeOf and read that. A symbol is a name of the C code once DefConstantSymbol declares it. Anything else is an expression that was left unevaluated, or a function no C text is written for.";

Generate::EKept = "Across the barriers of `1`.";

Protect[Generate];

(*
  The stage table of a program: what SetEQN is told of the stages of a
  kernel, the heads a statement can first read at each (Stages in
  Equation.wl), read from the blocks of the program. A script that writes
  the table by hand states the order of its stages twice, and nothing
  compares the two, so a script asks for the table of the program it hands
  to Generate:

    readable = StageTable["CarpetXGPUBlocks", program, Dropped -> {ddW}];
    SetEQN[{Stages -> readable}, dtTheta[], ...];
    Generate["CarpetXGPUBlocks", "testBlocks.hxx", program, ...];

  The program is read in blocks as Generate reads it (ProgramBlocks
  above), so the nodes are those Generate binds, each with its block, and
  a node is read as the check reads it (ParseNode, Subjects). Nothing is
  bound and no equation is read: the table is asked for before the
  equations that are set in parts, which take it. So nothing is reported
  here that Generate reports for the same program: an element that is no
  node, and a node of a variable that is not bound, bring nothing into
  scope.

  A component comes into scope at the first node that brings it there:

    a Load of a value at the point    the table marks its formatter with
                                      LoadsValue (LoadEffect in Backend.wl)
    a Load of a temporary             a derivative and a dissipation, which
                                      a Field node has a Load for, unless
                                      the table marks its formatter with
                                      Declares: that load assigns nothing
    a Store of a temporary            the temporary

  Which load brings a value into scope is the table's to say, and so is
  which load of a temporary only declares it, so no mode is named here,
  and a temporary is known by the storage of its variable, which is named
  here once. A second load of a value changes nothing.

  A head is where the last of its components comes into scope: a statement
  can read all of it from there on. A head missing any independent
  component has no such place. The place of a component is {the
  position of its node, the place of its variable among those the node
  names}, so the heads of one node are in the order the node names them.
  Two cases have no such node:
  - a value that no node loads is loaded by Generate before the first
    statement that reads it (PlaceValueLoads above), so it is in scope
    from the start: its place is before the first node, in the order the
    values were bound, and that is the first stage;
  - a head that a Contribution names and that no bound variable declares
    SumOf of is summed in itself (PartPlace above), so it is whole after
    its last part: its place is the last Contribution that names it,
    whatever else stores it.
  A variable of a grid that is written, and the temporary an equation is
  summed in, are brought into scope by no node and are in no stage.

  The stage of a place is the block of its node. A node outside a block
  counts for the next block, even an empty one: what is loaded before a
  block is there for it. What stands after the last block is in no stage,
  since no part of an equation can read it.

  The answer has every stage of the program, in its order, each with its
  heads in the order of their places. The heads Dropped names are left
  out: each is in scope and is not kept, so an equation that still reads
  one stops where it is set (SetEQN::EStage). A dropped head that is at
  no stage is what a misspelt name is, and stops the run.
*)
$TemporaryStorage = "Temp";

(*
  The option of StageTable is named here once, with what a call without it
  states. Like the option of Generate it is read by name, and it has the
  shape the table reads: a list of heads.
*)
Options[StageTable] = {Dropped -> {}};

StageTableOptionsQ[options_List] :=
  SubsetQ[OptionName /@ Keys[Options[StageTable]], OptionName /@ Keys[options]] &&
  MatchQ[OptionValue[StageTable, options, Dropped], {___Symbol}];

(* Whether a Load or a Store brings the components of a variable it names into scope. It is asked of a node as ParseNode read it, and of a statement, which has the "Kind" and the "Mode" of its node (ReadProblems above) *)
BringsIntoScopeQ[table_Association, parsed_Association, variable_Association] :=
  If[parsed["Kind"] === "Load",
    Replace[
      LoadEffect[table, parsed["Mode"], variable["Storage"]],
      {"Value" -> True, "Declaration" -> False, _ :> variable["Storage"] === $TemporaryStorage}
    ]
    ,
    variable["Storage"] === $TemporaryStorage
  ];

(* A contribution to a temporary makes the component whole at its last
   part. An equation accumulated in a separate SumOf local does not. *)
BringsIntoScopeQ[table_Association, parsed_Association, variable_Association] /; KeyExistsQ[parsed, "Stage"] :=
  RelatedVariables[variable["Head"], "SumOf"] === {};

(* A place is keyed by the head and the independent component. *)
ComponentsInScope[table_Association, parsed_Association, position_Integer] :=
  Catenate[
    MapIndexed[
      Function[{subject, at},
        Replace[subject, {
          {variable_Association, components_List} /; BringsIntoScopeQ[table, parsed, variable] :>
            (({variable["Head"], #["Comp"]} -> {position, First[at]})& /@ components),
          _ :> {}
        }]
      ],
      Subjects[parsed["Subject"]]
    ]
  ];

(* ParseNode gives ordinary loads and stores a mode and contributions a
   stage. Keep positions in the original program for both kinds. *)
ComponentPlaces[table_Association, parsed_List, key_String] :=
  Catenate[MapIndexed[If[MatchQ[#1, KeyValuePattern[key -> _]], ComponentsInScope[table, #1, First[#2]], {}]&, parsed]];

(* A partial tensor cannot be used to schedule terms of a tensor equation. *)
HeadPlaces[places_Association] :=
  With[{byhead = GroupBy[Normal[places], (First[First[#]]&) -> Last]},
    (Last @* Sort) /@ KeySelect[byhead, Length[byhead[#]] === Length[DeclaredVariable[#]["Components"]]&]
  ];

StageTable[backend_String, program_List, options : (_Rule | _RuleDelayed)...] /; StageTableOptionsQ[{options}] :=
  Module[{table = ResolveBackend[backend], dropped = OptionValue[StageTable, {options}, Dropped], blocks, stages, parsed, placeof, stageat, stageof, missing, heads},
    blocks = ProgramBlocks[table, program];
    stages = BlockStages[blocks];
    If[stages === {},
      Stop[StageTable::ENoStage]
    ];
    Replace[StageProblems[stages], {{_String, name_String}, ___} :> Stop[StageTable::EStageTwice, name]];
    parsed = ParseNode /@ Catenate[Last /@ blocks];
    (* The first ordinary producer of each component overrides implicit value loads.
       A contribution instead makes its component available at its last part. *)
    placeof = HeadPlaces[Join[
      Association[MapIndexed[({#1[[1]]["Head"], #1[[2]]["Comp"]} -> {0, First[#2]})&, ValueComponents[]]],
      GroupBy[ComponentPlaces[table, parsed, "Mode"], First -> Last, First],
      Association[ComponentPlaces[table, parsed, "Stage"]]
    ]];
    (* Resolve the next stage before projecting names onto nodes, so empty stages count. *)
    stageat = Reverse[Rest[FoldList[If[#2 === None, #1, #2]&, None, Reverse[First /@ blocks]]]];
    stageat = NodeStages[blocks, stageat];
    stageof = If[First[#] === 0, First[stages], stageat[[First[#]]]]& /@ placeof;
    missing = Select[DeleteDuplicates[dropped], Lookup[stageof, #, None] === None&];
    If[missing =!= {},
      Stop[StageTable::EDropped, HeadsText[missing]]
    ];
    heads = Select[SortBy[Keys[placeof], placeof], !MemberQ[dropped, #]&];
    AssociationMap[Function[stage, Select[heads, stageof[#] === stage&]], stages]
  ];

(* Left undefined, a call of another shape would be inert: the script would hand SetEQN what is no stage table *)
StageTable[arguments___] :=
  Stop[StageTable::EArguments, ShortText[{arguments}]];

StageTable::EArguments = "StageTable takes the name of a backend and the program, a list: StageTable[backend, program]. After the program it takes one option, Dropped, a list of the heads of variables: Dropped -> {ddgamt, ddbeta}. It was given the arguments `1`.";

StageTable::ENoStage = "The program has no stage. A stage is name -> nodes, an element of the program.";

StageTable::EStageTwice = "Two stages of the program have the name `1`. A stage is one block of nodes.";

StageTable::EDropped = "Dropped names `1`, which the program brings into scope at no stage.";

Protect[StageTable];

(*
  The stages of a kernel in the order a script states. A script keeps its
  stages by name, as a list of rules, and their order as a list of names:
  the one line a trial changes. What it hands to Generate and to
  StageTable is the stages in that order:

    program = {..., OrderedStages[stages, order]};

  KeyTake gives the stages for an order that names every stage
  once. For any other it gives some too: without a name that no stage has,
  without a stage the order leaves out, and with a name that is there
  twice once. A program without one of its stages generates where nothing
  reads what the stage stores, as a kernel that never stores it, and once
  the program is built nothing says that a stage is missing: the order
  and the stages are the script's. So the order is held to the stages
  here, where both are at hand, and a script that edits its order gets
  every name that is wrong in one message, before an equation is set.

  The stages are a list of rules, name -> nodes, and the answer is the
  rules in the order stated. An association is taken too, and answered by
  one, but it is not what a script writes: it keeps one block per name,
  so of two stages of one name it has the later and nothing says that the
  other is gone, where the program would generate without its nodes. A
  list keeps both, and two stages of one name stop the run here.

  Only the names are read. What a stage holds is checked where every node
  is checked, by Generate. A script that takes some of its stages on
  purpose hands over their rules, or an association of them.
*)
OrderProblems[names_List, order_List] :=
  With[
    {
      unknown = DeleteDuplicates[Select[order, !MemberQ[names, #]&]],
      left = Select[names, !MemberQ[order, #]&],
      repeated = Keys[Select[Counts[order], # > 1&]]
    },
    Join[
      If[unknown === {}, {}, {"names " <> QuotedList[unknown] <> ", which no stage has"}],
      If[left === {}, {}, {"leaves out " <> QuotedList[left]}],
      If[repeated === {}, {}, {"names " <> QuotedList[repeated] <> " more than once"}]
    ]
  ];

OrderedStages[stages_Association, order : {___String}] /; AllTrue[Keys[stages], StringQ] :=
  With[{problems = OrderProblems[Keys[stages], order]},
    If[problems =!= {},
      Stop[OrderedStages::EOrder, StringRiffle[problems, "; "]]
    ];
    KeyTake[stages, order]
  ];

OrderedStages[stages : {(_String -> _)...}, order : {___String}] :=
  With[{names = First /@ stages},
    With[{twice = Keys[Select[Counts[names], # > 1&]], problems = OrderProblems[DeleteDuplicates[names], order]},
      If[twice =!= {},
        Stop[OrderedStages::EStageTwice, QuotedList[twice]]
      ];
      If[problems =!= {},
        Stop[OrderedStages::EOrder, StringRiffle[problems, "; "]]
      ];
      Normal[KeyTake[Association[stages], order]]
    ]
  ];

(* Left undefined, a call of another shape would be inert: what is no stage would stand in the program *)
OrderedStages[arguments___] :=
  Stop[OrderedStages::EArguments, ShortText[{arguments}]];

OrderedStages::EArguments = "OrderedStages takes the stages of a kernel, a list of rules from the name of each stage, a string, to its nodes, or an association of them, and their order, a list of names: OrderedStages[stages, order]. It was given the arguments `1`.";

OrderedStages::EStageTwice = "The stages have the name `1` more than once. A stage is one block of nodes.";

OrderedStages::EOrder = "An order names every stage once, and this one `1`.";

Protect[OrderedStages];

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
