(* ::Package:: *)

(* Generato`Equation`, the store of the equations: one is set with SetEQN, whole or in parts by stage, asked for with EquationSetQ, and its right-hand side is evaluated for one component *)

(* (c) Liwei Ji, 01/2024 *)

BeginPackage["Generato`Equation`", {"xAct`xPerm`", "xAct`xTensor`", "xAct`xCoba`", "Generato`Failure`", "Generato`Context`"}];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Equation`, {2026, 11, 28}"];
  System`Print["------------------------------------------------------------"];
];

UndefinedParts::usage = "UndefinedParts[rhs] returns the parts of a right-hand side as a script writes it that are not defined, each the outermost expression that is none. Defined is a tensor, a covariant derivative, a real number, a constant symbol, and a function the kernel marks NumericFunction of these. It returns {} if all of the right-hand side is defined.";

IndexType::usage = "IndexType[compindexlist, indextype] returns True if the second component index satisfies indextype.";

RHSOf::usage = "RHSOf[head] returns the symbol that holds the rules of the equation set for the tensor head, so RHSOf[head][indices] is its right-hand side on those indices.\nRHSOf[head, suffix] returns the one of the equation set under the suffix name suffix.\nIt returns Missing[\"NoEquation\", {head, suffix}] if none is set.";

EquationSetQ::usage = "EquationSetQ[head, suffix] returns True if SetEQN or SetEQNDelayed set an equation for the tensor head under the suffix name suffix, \"\" for an equation set without one.";

SetEQN::usage = "SetEQN[var, varrhs] sets the equation of var: the right-hand side varrhs, on the index patterns of var, as IndexSet reads them.\nSetEQN[{CheckRHS->bool, SuffixName->suffix}, var, varrhs] sets it with options.\nSetEQN[{Stages->table}, var, varrhs] sets it in parts, one per stage of table that has a term of varrhs, for the Contribution nodes of a program to store. The equation that is set whole for the same head and suffix name is left as it is.";

CheckRHS::usage = "CheckRHS is an option for SetEQN that specifies whether to verify all terms in the right-hand side are defined.";

SuffixName::usage = "SuffixName -> suffix, an option of SetEQN and SetEQNDelayed, names the equation that is set, so a variable may have several. suffix is a string. As an option of Store it selects which of them is written: the one set under the same SuffixName. An equation that is set in parts is named the same way, and as an option of Contribution it selects the one whose part is stored. The default is \"\", the equation set without one.";

Stages::usage = "Stages -> table, an option of SetEQN, sets the equation in parts. table is an association from the name of a stage, a string, to the heads of the tensors a statement can first read at that stage, in the order of the stages: <|\"gamt\" -> {gamt, dgamt}, \"beta\" -> {beta, dbeta}|>. The right-hand side is expanded, and each of its terms is put at the last of the stages of the tensors it reads, or at the first stage if it reads none. The part of a stage is the sum of its terms, and the stages of the equation are those that have a term, in the order of table. A head that is in two stages stops the run, and so does a tensor of the right-hand side that is in no stage. An equation is set in parts in one call, and a second call for the same head and suffix name replaces the first.";

EquationStages::usage = "EquationStages[head, suffix] returns the stages of the equation that SetEQN set in parts for the tensor head under the suffix name suffix, \"\" for one set without: the names of the stages that have a part, in the order of the stage table. It returns Missing[\"NotStaged\", {head, suffix}] if none is set in parts.";

StagedEquations::usage = "StagedEquations[] returns the equations that are set in parts, each as {head, suffix name}, in the order they were first set.";

ComputePartValue::usage = "ComputePartValue[coordinate, component, suffix, stage, carried, simplify] computes the value of one part of the equation set in parts for a component under the suffix name suffix: the part at the stage stage, plus carried, as one expression before its components are replaced by their values and before it is simplified. carried is what the part is added to where it is the last one, the component of the temporary the equation is summed in, or 0. simplify, True or False, says whether the value is simplified. It returns Missing[\"NoRule\"] if the rule of the part does not match the component, and Missing[\"NoPart\", {head, suffix, stage}] if the equation has no part at the stage.";

ContractionRule::usage = "ContractionRule[tensor] returns the equation that is set for a tensor, read from right to left: a rule from its right-hand side, with every index of it a pattern, to the tensor. tensor is the left-hand side with its indices, lapgamt[i, j], and the rule of SetEQN[lapgamt[i_, j_], invgamt[l, m] ddgamt[-l, -m, i, j]] is invgamt[l_, m_] ddgamt[-l_, -m_, i_, j_] :> lapgamt[i, j]. So a contraction is stated once: the equation is stored as a temporary, and the rule puts the temporary where another right-hand side has the contraction. It stops the run if no equation is set for the head of tensor.";

SetEQNDelayed::usage = "SetEQNDelayed[var, varrhs] sets the equation of var with its right-hand side held, as IndexSetDelayed reads it: varrhs is evaluated for each component.\nSetEQNDelayed[{SuffixName->suffix}, var, varrhs] sets it under a suffix name.";

NonCParts::usage = "NonCParts[rhs, values] returns the parts of an evaluated right-hand side that are no C code, each the outermost expression that is none. C code is a value, one of the keys of values, which are the C expressions binding gave the components of the bound variables (BoundValues[]), a real number, a constant symbol, one DefConstantSymbol declared or one the kernel marks Constant, such as Pi, and a function the kernel marks NumericFunction of these. Anything else is returned: a tensor that was given no value, wU[{1, cart}], uU[j] or wS[], a derivative, CD[{1, -cart}][phi], an expression that was left unevaluated, If[c > 0, a, b], a symbol nothing declared, Null, $Failed or a name that was mistyped, and a function that is not numeric. A part a list would not keep, Nothing, is returned held, as HoldForm[Nothing]. It returns {} if all of the right-hand side is C code.";

ComputeRHSValue::usage = "ComputeRHSValue[coordinate, component, suffix, simplify] computes the RHS value of the equation set for a component under the suffix name suffix, \"\" for an equation set without one. simplify, True or False, says whether the value is simplified. It returns Missing[\"NoRule\"] if no rule of the equation matches the component, and Missing[\"NoEquation\", {head, suffix}] if no equation is set.";

TestEQN::usage = "TestEQN[bool, label] prints 'SUCCEED' if bool is True, otherwise stops the run with the message TestEQN::EFailed.";

Begin["`Private`"];

IndexType[compindexlist_?ListQ, indextype_] :=
  indextype[compindexlist[[2]]];

Protect[IndexType];

(*
  The store: {head, suffix name} -> the symbol that holds the rules of the
  equation, one per equation that is set. It is private to this file, and
  SetRules is its one writer.

  An equation is rules of xAct: IndexSet turns the indices of a left-hand
  side into patterns and writes one rule per call, so an equation may be
  set in several calls, each on a pattern of its own. xAct writes them on
  the head of the left-hand side. That head is not the tensor: a tensor
  with rules of its own would evaluate wherever it is written. So each
  equation gets a symbol nothing else names, made here once, and the
  left-hand side is handed to xAct on it.
    SetEQN[{SuffixName -> "alt"}, rU[i_], 3 uU[i]]
    $Equations[{rU, "alt"}]  ->  rU$RHS12, with rU$RHS12[i_] :> 3 uU[i]
  The symbol is found by its key and never by its name, which says the head
  only for whoever reads it in a message: two equations cannot share one,
  and it does not matter in which context an equation was set.

  What is asked of the store is asked here: whether an equation is set
  (EquationSetQ), its symbol (RHSOf), the right-hand side of one
  component (ComputeRHSValue), and the equation read from right to left
  (ContractionRule). No other file reads a rule.
*)
$Equations = <||>;

RHSOf[head_Symbol, suffix_String : ""] :=
  Lookup[$Equations, Key[{head, suffix}], Missing["NoEquation", {head, suffix}]];

(* Left undefined, a call of another shape would be inert, and what is read of it would be RHSOf itself *)
RHSOf[arguments___] :=
  Stop[RHSOf::EArguments, {arguments}];

RHSOf::EArguments = "RHSOf takes the head of a tensor and, after it, a suffix name that is a string. It was given the arguments `1`.";

Protect[RHSOf];

EquationSetQ[head_Symbol, suffix_String] :=
  KeyExistsQ[$Equations, {head, suffix}];

Protect[EquationSetQ];

(* A symbol nothing else names, in a context of its own. kind says what it holds, for whoever reads it in a message: "RHS" the rules of an equation, "Part" those of one part *)
NewRulesSymbol[head_Symbol, kind_String] :=
  Block[{$Context = "Generato`Equation`Rules`"},
    Unique[SymbolName[head] <> "$" <> kind]
  ];

(*
  The head a left-hand side sets an equation for. The left-hand side is
  handed over held, and is a symbol with its indices. Evaluated, it must
  be itself: a tensor that was given rules of its own, by IndexSet, is
  its value wherever it is written, and its head is then the operator of
  that value.
*)
EquationHead[setter_Symbol, Hold[var : head_Symbol[___]]] /; !NumericHeadQ[Head[var]] :=
  head;

EquationHead[setter_Symbol, Hold[var_]] :=
  Stop[MessageName[setter, "EVar"], HoldForm[var]];

(*
  SetRules - the one writer of the store. setter is SetEQN or SetEQNDelayed,
  for the message, and set the function of xAct that writes the rule,
  IndexSet or IndexSetDelayed. Both sides are handed over held: the head of
  the left-hand side is swapped for the symbol of the equation without
  either being evaluated, and what xAct holds of them is its own matter.
  The key is written after xAct took the rule, so an equation xAct refused
  is not set.
*)
SetRules[setter_Symbol, set_Symbol, suffix_, Hold[var_], Hold[varrhs_]] :=
  With[{head = EquationHead[setter, Hold[var]]},
    If[!StringQ[suffix],
      Stop[MessageName[setter, "ESuffix"], suffix]
    ];
    With[{symbol = Lookup[$Equations, Key[{head, suffix}], NewRulesSymbol[head, "RHS"]]},
      With[{result = Replace[Hold[var], Hold[_[indices___]] :> set[symbol[indices], varrhs]]},
        $Equations[{head, suffix}] = symbol;
        result
      ]
    ]
  ];

(*
  The parts: {head, suffix name} -> <|stage -> the symbol that holds the
  rule of the part at that stage|>, one entry per equation that is set in
  parts. It is a store of its own beside $Equations, private to this file,
  and SetParts, which SetEQN calls where it is given Stages, is its one
  writer. The key is that of an equation, and the two stores share none:
  the equation that is set whole for a head is left alone by its parts, so
  a Store of the head and a Contribution of it read different keys.

    SetEQN[{Stages -> <|"gamt" -> {gamt, dgamt}, "beta" -> {beta}|>}, dtgamt[i_, j_], ...]
    $Parts[{dtgamt, ""}]  ->  <|"gamt" -> dtgamt$Part7, "beta" -> dtgamt$Part8|>

  A kernel that takes the derivatives of a field where it first reads them
  cannot keep them, so it adds each term of an equation to a sum at the
  first stage that has everything the term reads. The stage table says what
  a statement can first read where: the name of each stage, in the order of
  the stages, to the heads of the tensors that are first there. A term is
  put at the last of the stages of the tensors it reads, and a term that
  reads none at the first stage of the table. The part of a stage is the
  sum of its terms, and the stages of the equation are those that have a
  term, in the order of the table.

  The split is made where the equation is set, so a tensor that is in no
  stage stops the run at the line that wrote it: the kernel would have no
  value for it at any stage. That is also what a rewrite that matched
  nothing leaves behind, and a term that was to be set to zero.

  The terms are those of the expanded right-hand side, in its order, and a
  part is their Total, so a part has its terms in the order of the
  right-hand side. Each part is a rule of xAct on a symbol of its own, as
  an equation is (SetRules above), on the index patterns of the left-hand
  side. The store is written once every part is set: an equation is set in
  parts in one call, and a call for a key that has parts replaces them.

  What is asked of the store is asked here: the stages of an equation
  (EquationStages), the equations that have parts (StagedEquations), and
  the value of one part for one component (ComputePartValue). No other file
  reads a rule.
*)
$Parts = <||>;

EquationStages[head_Symbol, suffix_String] :=
  Replace[Lookup[$Parts, Key[{head, suffix}], Missing["NotStaged", {head, suffix}]], parts_Association :> Keys[parts]];

StagedEquations[] :=
  Keys[$Parts];

Protect[EquationStages, StagedEquations];

(* The heads of the tensors an expression reads, in the order it has them *)
TensorsOf[expr_] :=
  DeleteDuplicates[Cases[expr, head_Symbol[___] /; xTensorQ[head] :> head, {0, Infinity}]];

(* A stage table: the name of each stage to the heads that are first readable there *)
StageTableQ[table_] :=
  AssociationQ[table] && Length[table] > 0 && MatchQ[Normal[table], {(_String -> {___Symbol})..}];

SetParts[suffix_, table_, Hold[var_], rhs_] :=
  Module[{head = EquationHead[SetEQN, Hold[var]], stages, stageof, expanded, terms, parts, symbols},
    If[!StringQ[suffix],
      Stop[SetEQN::ESuffix, suffix]
    ];
    If[!StageTableQ[table],
      Stop[SetEQN::EStageTable, StringTake[ToString[table, InputForm], UpTo[200]]]
    ];
    stages = Keys[table];
    Replace[
      Select[DeleteDuplicates[Catenate[Values[table]]], Function[tensor, Count[Values[table], {___, tensor, ___}] > 1]],
      {tensor_, ___} :> Stop[SetEQN::EStages, tensor, StringRiffle["\"" <> # <> "\""& /@ Keys[Select[table, MemberQ[#, tensor]&]], ", "]]
    ];
    (* the number of the stage of each head *)
    stageof = Association[MapIndexed[Function[{heads, at}, Thread[heads -> First[at]]], Values[table]]];
    expanded = Expand[rhs];
    Replace[
      Select[TensorsOf[expanded], !KeyExistsQ[stageof, #]&],
      {tensor_, ___} :> Stop[SetEQN::EStage, head, tensor]
    ];
    terms = If[Head[expanded] === Plus, List @@ expanded, {expanded}];
    (* stage -> the sum of the terms that are put there, in the order of the table *)
    parts = KeyMap[stages[[#]]&, KeySort[GroupBy[terms, Max[1, Lookup[stageof, TensorsOf[#]]]&, Total]]];
    symbols =
      Function[part,
        With[{symbol = NewRulesSymbol[head, "Part"]},
          Replace[Hold[var], Hold[_[indices___]] :> IndexSet[symbol[indices], part]];
          symbol
        ]
      ] /@ parts;
    $Parts[{head, suffix}] = symbols;
  ];

(*
  SetEQN - sets an equation. The right-hand side is evaluated as the script
  wrote it, and is checked before it is set: it holds only what is defined
  (UndefinedParts), unless CheckRHS -> False says not to ask. With Stages
  the equation is set in parts (SetParts above), and the store of the whole
  equations is not written.
*)
Options[SetEQN] = {CheckRHS -> True, SuffixName -> "", Stages -> None};

SetEQN[OptionsPattern[], var_, varrhs_] := (
  If[OptionValue[CheckRHS],
    Replace[UndefinedParts[varrhs], {term_, ___} :> Stop[SetEQN::ETerm, term, varrhs]]
  ];
  If[OptionValue[Stages] === None,
    SetRules[SetEQN, IndexSet, OptionValue[SuffixName], Hold[var], Hold[varrhs]]
    ,
    SetParts[OptionValue[SuffixName], OptionValue[Stages], Hold[var], varrhs]
  ]
);

SetEQN::ETerm = "The term '`1`' of the right-hand side '`2`' is not defined!";

SetEQN::EVar = "The left-hand side '`1`' is no tensor with its indices. A tensor that was used with IndexSet before is its value wherever it is written, please use a different name!";

SetEQN::ESuffix = "SuffixName -> `1` is no string. A suffix name is a string, the one a Store selects the equation by.";

SetEQN::EStageTable = "Stages -> `1` is no stage table. A stage table is an association from the name of each stage, a string, to the list of the heads of the tensors that a statement can first read there.";

SetEQN::EStages = "The stage table has `1` in the stages `2`. A tensor is in one stage: the first at which a statement can read it.";

SetEQN::EStage = "The equation of `1` reads `2`, which is in no stage of its stage table.";

Protect[SetEQN];

(*
  SetEQNDelayed - sets an equation whose right-hand side is held.
  - Does not inspect 'varrhs', as it may contain unconventional or unevaluated expressions.
  - HoldAll:      prevents evaluation of arguments for symbolic manipulation.
  - SequenceHold: preserves argument structure by preventing sequence flattening.
*)
SetAttributes[SetEQNDelayed, {HoldAll, SequenceHold}];

Options[SetEQNDelayed] = {SuffixName -> ""};

SetEQNDelayed[OptionsPattern[], var_, varrhs_] :=
  SetRules[SetEQNDelayed, IndexSetDelayed, OptionValue[SuffixName], Hold[var], Hold[varrhs]];

SetEQNDelayed::EVar = SetEQN::EVar;

SetEQNDelayed::ESuffix = SetEQN::ESuffix;

Protect[SetEQNDelayed];

(*
  ComputeRHSValue - the right-hand side of one component, as values.
  The component is handed to the rules of its equation, and what they give
  is put in the chart, its dummies summed and its components replaced by
  their values. The suffix name selects the equation and simplify says
  whether the value is simplified; both are arguments, so nothing here
  reads a mode or the configuration. The value is that of the equation
  alone: what a Store rewrites in it is the matter of the Store
  (StoreStatement in Program.wl).
  A component no rule matches is found here, where it is known: the symbol
  of the equation is still the head. The answer is then Missing["NoRule"],
  which is no C code, so the guard on a right-hand side (NonCParts below)
  stops at it like at anything else that is none.
*)
ComputeRHSValue[coordinate_, component_, suffix_String, simplify : True | False] :=
  RuleValue[RHSOf[Head[component], suffix], coordinate, component, 0, simplify];

(*
  ComputePartValue - the value of one part of an equation that is set in
  parts, for one component. It is ComputeRHSValue of the rule of the part,
  with one thing more: carried, which is added to what the rule gives
  before anything else is done to it. The last part of an equation that is
  summed in a temporary is stored with the sum so far, and the two are one
  expression: its components become values together and it is simplified
  as a whole, so the text is that of the equation part + sum. Which
  component carried is, is the matter of whoever lowers the part
  (PartStatement in Program.wl): here it is an expression, and 0 for a part
  that carries nothing.
*)
ComputePartValue[coordinate_, component_, suffix_String, stage_String, carried_, simplify : True | False] :=
  RuleValue[
    Lookup[Lookup[$Parts, Key[{Head[component], suffix}], <||>], stage, Missing["NoPart", {Head[component], suffix, stage}]],
    coordinate, component, carried, simplify
  ];

(* What the rules on a symbol give a component, plus carried, as values: the one evaluation of a right-hand side. A symbol that is a Missing is the answer *)
RuleValue[symbol_Missing, coordinate_, component_, carried_, simplify_] :=
  symbol;

RuleValue[symbol_Symbol, coordinate_, component_, carried_, simplify_] :=
  Module[{value = symbol @@ component},
    If[Head[value] === symbol,
      Return[Missing["NoRule"]]
    ];
    value = (value + carried) // DummyToBasis[coordinate] // TraceBasisDummy // ToValues;
    If[simplify,
      Simplify[value]
      ,
      value
    ]
  ];

Protect[ComputeRHSValue, ComputePartValue];

(*
  ContractionRule - an equation read from right to left. A script names a
  contraction as a tensor of its own and sets its equation, which a Store
  writes as a temporary. Another right-hand side has the same contraction
  written out, and this rule puts the temporary there, so the contraction
  is stated once. Every index of the statement, free or contracted, is a
  pattern of the rule:
    SetEQN[lapgamt[i_, j_], invgamt[l, m] ddgamt[-l, -m, i, j]]
    ContractionRule[lapgamt[i, j]]
      invgamt[l_, m_] ddgamt[-l_, -m_, i_, j_] :> lapgamt[i, j]
  The right-hand side is read from the store, on the indices of the tensor
  that is handed over, so the rule names those. A head no equation is set
  for has no right-hand side, and the run stops: a rule built of the answer
  that there is none would match nothing, and say nothing.
*)
ContractionRule[tensor : head_Symbol[___]] :=
  Module[{symbol = RHSOf[head], statement, indices},
    If[MissingQ[symbol],
      Stop[ContractionRule::EEquation, head, HoldForm[tensor]]
    ];
    statement = symbol @@ tensor;
    indices = DeleteDuplicates[UpIndex /@ (List @@ IndicesOf[][statement])];
    With[{pattern = statement /. Thread[indices -> (Pattern[#, Blank[]]& /@ indices)]},
      pattern :> tensor
    ]
  ];

(* Left undefined, a call of another shape would be inert, and a rule set of it would hold the call *)
ContractionRule[arguments___] :=
  Stop[ContractionRule::EArguments, {arguments}];

ContractionRule::EEquation = "No equation is set for `1`, so `2` has no right-hand side to make a rule of. Set the equation of `1` with SetEQN before the rule is asked for.";

ContractionRule::EArguments = "ContractionRule takes the left-hand side of an equation that is set, a tensor with its indices: ContractionRule[lapgamt[i, j]]. It was given the arguments `1`.";

Protect[ContractionRule];

(*
  OpenParts - the parts of an expression that are outside the one grammar a
  right-hand side is held to, each the outermost expression that is. Inside
  it is:
  - a leaf, what leafQ takes. This is the one place the two questions
    below differ;
  - a real number: an integer, a rational or a real. A complex one is none;
  - a constant symbol (ConstantSymbolQ of xAct): one DefConstantSymbol
    declared, which is how a script names what the C code defines, a
    parameter or the name ComponentValue gives a coordinate, or one the
    kernel marks with the attribute Constant, Pi or E;
  - head[arguments] whose head is a numeric one (NumericHeadQ) and whose
    arguments are inside.
  Nothing else is, and none of it is named here. So a shape nobody thought
  of is returned.
  What is returned is in a list, and a list does not keep everything it is
  given: it drops Nothing and takes a Splice apart. Left as it is, such a
  part would be gone from the answer and the right-hand side would pass.
  So it is returned held (Outside), and the arguments of a function are
  read by their position, not as a list.
  The grammar is stated here once and asked twice. UndefinedParts asks it
  of a right-hand side as the script wrote it, where a leaf is a tensor or
  a covariant derivative; NonCParts asks it of the evaluated one, where a
  leaf is a value. So what the check of SetEQN accepts is what the guard
  lets through once every tensor has become a value.

  NumericHeadQ - the functions a right-hand side may hold. No list of them
  is kept: the kernel marks a function that stays as it is on symbols with
  the attribute NumericFunction, which is the operators and the functions
  CForm prints under their own names, Sin, Abs, Max, Mod. What is still
  there without the mark was left unevaluated: If, a comparison, Det, a
  List. The kernel rewrites one marked function into another, 1/Tanh[x]
  into Coth[x], and the mark holds for both.
*)
NumericHeadQ[head_Symbol] :=
  MemberQ[Attributes[head], NumericFunction];

NumericHeadQ[_] :=
  False;

(* The list a part that is outside is returned in: the part, or the part held if a list would not keep it *)
Outside[expr_] :=
  If[Hold @@ {expr} === Hold[expr], {expr}, {HoldForm[expr]}];

(* The clauses are read in this order: a leaf is asked for before a symbol or a function is, since a leaf is either *)
OpenParts[expr_, leafQ_] :=
  Which[
    leafQ[expr],
      {}
    ,
    MatchQ[expr, _Integer | _Rational | _Real],
      {}
    ,
    MatchQ[expr, _Symbol],
      If[ConstantSymbolQ[expr], {}, Outside[expr]]
    ,
    NumericHeadQ[Head[expr]],
      Join @@ Table[OpenParts[expr[[position]], leafQ], {position, Length[expr]}]
    ,
    True,
      Outside[expr]
  ];

(*
  UndefinedParts - the parts of a right-hand side as a script writes it
  that are not defined. It is the question NonCParts asks of an evaluated
  right-hand side, asked before the evaluation: the grammar is the same
  one, and only what stands for a tensor differs. Here it is the tensor
  itself, a head xAct knows on any indices, or a covariant derivative;
  there it is the value binding gave a component.
  It is an answer and no failure: SetEQN reads it and stops with its own
  message, which names the first part.
*)
TensorTermQ[term_] :=
  xTensorQ[Head[term]] || CovDQ[Head[Head[term]]];

UndefinedParts[expr_] :=
  OpenParts[expr, TensorTermQ];

Protect[UndefinedParts];

(*
  NonCParts - the parts of an evaluated right-hand side that are no C code.
  Evaluating a right-hand side turns its tensors into values and leaves the
  rest as it was. Wolfram and xAct leave what they cannot evaluate where it
  is, and CForm writes text for any expression, so whether the evaluation
  came to an end is read off its result: it is asked the grammar of
  OpenParts, with a value for a leaf.
  A value is the C expression binding gave a component of a bound variable,
  the "Expr" of its record, gam11[[ijk]], or vU1 for one that is stored
  without a point index (NewComponentRecord in Component.wl). values holds
  them as its keys (BoundValues in Variable.wl). A value is asked for
  whole and first, so its point index is no question of its own.
  What is returned is what an evaluation left where it gave no value. A
  symbol: Null, which is what a right-hand side that ends in ";" evaluates
  to, $Failed or True, a name that was mistyped, or the head of a tensor
  without its indices. A tensor that is still there on component indices,
  or a scalar, was given no value, as a variable that is declared and not
  bound or a tensor defined outside Generato that ComponentValue was not
  called for; one on an abstract index is on an index the left-hand side
  does not name; a derivative, CD[{1, -cart}][phi] or LieD[uU[k]][phi], is
  a variable of its own, declared with DerivativeOf; a function of Wolfram
  that is still there was left unevaluated, say an If whose condition is
  neither True nor False; and a function that is not of Wolfram has no
  declaration that would say the C code defines it.
    uU1[[ijk]] + wU[{1, cart}] + wS[] + uU[j]  ->  {wU[{1, cart}], wS[], uU[j]}
*)
NonCParts[expr_, values_Association] :=
  OpenParts[expr, KeyExistsQ[values, #]&];

Protect[NonCParts];

(* TestEQN - a check a script makes of its own equations: a failed one ends the run *)
TestEQN[equal_?BooleanQ, terms_:""] :=
  Module[{},
    If[equal,
      System`Print["  Testing " <> terms <> " SUCCEED!"]
      ,
      Stop[TestEQN::EFailed, terms]
    ]
  ];

TestEQN::EFailed = "Testing `1` FAILED!";

Protect[TestEQN];

End[];

EndPackage[];
