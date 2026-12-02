(* ::Package:: *)

(* Generato`Equation`, the store of the equations: one is set with SetEQN, asked for with EquationSetQ, and its right-hand side is evaluated for one component *)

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

SetEQN::usage = "SetEQN[var, varrhs] sets the equation of var: the right-hand side varrhs, on the index patterns of var, as IndexSet reads them.\nSetEQN[{CheckRHS->bool, SuffixName->suffix}, var, varrhs] sets it with options.";

CheckRHS::usage = "CheckRHS is an option for SetEQN that specifies whether to verify all terms in the right-hand side are defined.";

SuffixName::usage = "SuffixName -> suffix, an option of SetEQN and SetEQNDelayed, names the equation that is set, so a variable may have several. suffix is a string. As an option of Store it selects which of them is written: the one set under the same SuffixName. The default is \"\", the equation set without one.";

SetEQNDelayed::usage = "SetEQNDelayed[var, varrhs] sets the equation of var with its right-hand side held, as IndexSetDelayed reads it: varrhs is evaluated for each component.\nSetEQNDelayed[{SuffixName->suffix}, var, varrhs] sets it under a suffix name.";

NonCParts::usage = "NonCParts[rhs, values] returns the parts of an evaluated right-hand side that are no C code, each the outermost expression that is none. C code is a value, one of the keys of values, which are the C expressions binding gave the components of the bound variables (BoundValues[]), a real number, a constant symbol, one DefConstantSymbol declared or one the kernel marks Constant, such as Pi, and a function the kernel marks NumericFunction of these. Anything else is returned: a tensor that was given no value, wU[{1, cart}], uU[j] or wS[], a derivative, CD[{1, -cart}][phi], an expression that was left unevaluated, If[c > 0, a, b], a symbol nothing declared, Null, $Failed or a name that was mistyped, and a function that is not numeric. A part a list would not keep, Nothing, is returned held, as HoldForm[Nothing]. It returns {} if all of the right-hand side is C code.";

ComputeRHSValue::usage = "ComputeRHSValue[coordinate, component, suffix, simplify, extrareplacerules] computes the RHS value of the equation set for a component under the suffix name suffix, \"\" for an equation set without one. simplify, True or False, says whether the value is simplified. It returns Missing[\"NoRule\"] if no rule of the equation matches the component, and Missing[\"NoEquation\", {head, suffix}] if no equation is set.";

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
  (EquationSetQ), its symbol (RHSOf), and the right-hand side of one
  component (ComputeRHSValue). No other file reads a rule.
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

(* A symbol nothing else names, in a context of its own *)
NewRHSSymbol[head_Symbol] :=
  Block[{$Context = "Generato`Equation`Rules`"},
    Unique[SymbolName[head] <> "$RHS"]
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
    With[{symbol = Lookup[$Equations, Key[{head, suffix}], NewRHSSymbol[head]]},
      With[{result = Replace[Hold[var], Hold[_[indices___]] :> set[symbol[indices], varrhs]]},
        $Equations[{head, suffix}] = symbol;
        result
      ]
    ]
  ];

(*
  SetEQN - sets an equation. The right-hand side is evaluated as the script
  wrote it, and is checked before it is set: it holds only what is defined
  (UndefinedParts), unless CheckRHS -> False says not to ask.
*)
Options[SetEQN] = {CheckRHS -> True, SuffixName -> ""};

SetEQN[OptionsPattern[], var_, varrhs_] := (
  If[OptionValue[CheckRHS],
    Replace[UndefinedParts[varrhs], {term_, ___} :> Stop[SetEQN::ETerm, term, varrhs]]
  ];
  SetRules[SetEQN, IndexSet, OptionValue[SuffixName], Hold[var], Hold[varrhs]]
);

SetEQN::ETerm = "The term '`1`' of the right-hand side '`2`' is not defined!";

SetEQN::EVar = "The left-hand side '`1`' is no tensor with its indices. A tensor that was used with IndexSet before is its value wherever it is written, please use a different name!";

SetEQN::ESuffix = "SuffixName -> `1` is no string. A suffix name is a string, the one a Store selects the equation by.";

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
  reads a mode or the configuration.
  A component no rule matches is found here, where it is known: the symbol
  of the equation is still the head. The answer is then Missing["NoRule"],
  which is no C code, so the guard on a right-hand side (NonCParts below)
  stops at it like at anything else that is none.
*)
ComputeRHSValue[coordinate_, component_, suffix_String, simplify : True | False, extrareplacerules_] :=
  Module[{symbol = RHSOf[Head[component], suffix], value},
    If[MissingQ[symbol],
      Return[symbol]
    ];
    value = symbol @@ component;
    If[Head[value] === symbol,
      Return[Missing["NoRule"]]
    ];
    value = value // DummyToBasis[coordinate] // TraceBasisDummy // ToValues;
    If[simplify,
      value = value // Simplify
    ];
    If[Length[extrareplacerules] > 0,
      value = (value // ToValues) /. extrareplacerules
    ];
    value
  ];

Protect[ComputeRHSValue];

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
