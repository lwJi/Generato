(* ::Package:: *)

(* Generato`Basic`, set up basics for Generato *)

(* (c) Liwei Ji, 01/2024 *)

(* Suppress xAct loading banners in quiet mode *)

If[Environment["QUIET"] === "1",
  Block[{Print},
    BeginPackage["Generato`Basic`", {"xAct`xTensor`", "xAct`xCoba`", "Generato`Failure`", "Generato`Context`"}]
  ]
  ,
  BeginPackage["Generato`Basic`", {"xAct`xTensor`", "xAct`xCoba`", "Generato`Failure`", "Generato`Context`"}]
];

If[Environment["QUIET"] =!= "1",
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Basic`, {2024, 1, 11}"];
  System`Print["------------------------------------------------------------"];
];

GetDefaultManifold::usage = "GetDefaultManifold[] returns the first defined manifold. Stops the run if no manifolds have been defined.";

GetDefaultChart::usage = "GetDefaultChart[] returns the default coordinate chart of the first defined manifold.";

GetDim::usage = "GetDim[] returns the dimension of the first defined manifold.";

IsDefined::usage = "IsDefined[term] returns True if a right-hand side as a script writes it holds only what is defined: a tensor, a covariant derivative, a real number, a constant symbol, and a function the kernel marks NumericFunction of these. It is False otherwise, with a message that names the first term that is not.";

IndexType::usage = "IndexType[compindexlist, indextype] returns True if the second component index satisfies indextype.";

IndexType3D::usage = "IndexType3D[compindexlist, indextype] returns True if the second component index satisfies indextype and is a 3D index.";

RHSOf::usage = "RHSOf[var] returns the symbol var$RHS.\nRHSOf[var, suffix] returns the symbol varsuffix$RHS.";

SetEQN::usage = "SetEQN[var, varrhs] assigns varrhs to var$RHS using IndexSet.\nSetEQN[{CheckRHS->bool, SuffixName->suffix}, var, varrhs] assigns with options.";

CheckRHS::usage = "CheckRHS is an option for SetEQN that specifies whether to verify all terms in the right-hand side are defined.";

SetEQNDelayed::usage = "SetEQNDelayed[var, varrhs] assigns varrhs to var$RHS using IndexSetDelayed.\nSetEQNDelayed[{SuffixName->suffix}, var, varrhs] assigns with a suffix.";

NonCParts::usage = "NonCParts[rhs, values] returns the parts of an evaluated right-hand side that are no C code, each the outermost expression that is none. C code is a value, one of the keys of values, which are the C expressions binding gave the components of the bound variables (BoundValues[]), a real number, a constant symbol, one DefConstantSymbol declared or one the kernel marks Constant, such as Pi, and a function the kernel marks NumericFunction of these. Anything else is returned: a tensor that was given no value, wU[{1, cart}], uU[j] or wS[], a derivative, CD[{1, -cart}][phi], an expression that was left unevaluated, If[c > 0, a, b], a symbol nothing declared, Null, $Failed or a name that was mistyped, and a function that is not numeric. A part a list would not keep, Nothing, is returned held, as HoldForm[Nothing]. It returns {} if all of the right-hand side is C code.";

ComputeRHSValue::usage = "ComputeRHSValue[coordinate, compname, suffix, extrareplacerules] computes the RHS value of the equation set for a component under the suffix name suffix, \"\" for an equation set without one.";

GetGFIndexName::usage = "GetGFIndexName[index] converts integer index to GF index name (p1, m1, c0, etc.).";

GetGFIndexNameMix2nd::usage = "GetGFIndexNameMix2nd[index1, index2] creates mixed 2nd derivative GF index name.";

GetInterfaceName::usage = "GetInterfaceName[compname] returns the interface name for a component.";

PrintVerbose::usage = "PrintVerbose[expr] prints expr if verbose mode is enabled.";

Begin["`Private`"];

GetDefaultManifold[] :=
  Module[{},
    If[Length[$Manifolds] === 0,
      Stop[GetDefaultManifold::NoManifolds]
      ,
      Return[$Manifolds[[1]]]
    ]
  ];

GetDefaultManifold::NoManifolds = "No manifolds have been defined. Use DefManifold to define a manifold.";

Protect[GetDefaultManifold];

GetDefaultChart[] :=
  ChartsOfManifold[GetDefaultManifold[]][[1]];

Protect[GetDefaultChart];

GetDim[] :=
  DimOfManifold[GetDefaultManifold[]];

Protect[GetDim];

(*
  IsDefined - whether a right-hand side as a script writes it holds only
  what is defined. It is the question NonCParts asks of an evaluated
  right-hand side, asked before the evaluation: the grammar is the same one
  (OpenParts below), and only what stands for a tensor differs. Here it is
  the tensor itself, a head xAct knows on any indices, or a covariant
  derivative; there it is the value binding gave a component.
  False is the answer, not a failure of generation: SetEQN reads it and
  stops with its own message. The message here names the first term that is
  not defined.
*)
TensorTermQ[term_] :=
  xTensorQ[Head[term]] || CovDQ[Head[Head[term]]];

IsDefined[term_] :=
  With[{open = OpenParts[term, TensorTermQ]},
    If[open =!= {},
      Message[IsDefined::ETerm, First[open]]
    ];
    open === {}
  ];

IsDefined::ETerm = "The term '`1`' is not defined!";

Protect[IsDefined];

IndexType[compindexlist_?ListQ, indextype_] :=
  indextype[compindexlist[[2]]];

Protect[IndexType];

IndexType3D[compindexlist_?ListQ, indextype_] :=
  indextype[compindexlist[[2]]] && (compindexlist[[1]] > 0);

Protect[IndexType3D];

RHSOf[var__] :=
  Module[{arglist = List[var]},
    Switch[Length[arglist],
      1,
        ToExpression[ToString[var] <> "$RHS"]
      ,
      2,
        ToExpression[ToString[arglist[[1]]] <> ToString[arglist[[2]]] <> "$RHS"]
      ,
      _,
        Stop[RHSOf::Eargs, Length[arglist]]
    ]
  ];

RHSOf::Eargs = "`1` arguments unsupported yet!";

Protect[RHSOf];

(* Replace -x with x for free indexes in eqs, to support patterns like {1, -cart} *)

AdjustEQNIndexes[var_, varrhs_] :=
  Module[{var0, varrhs0, idxname},
    varrhs0 = varrhs;
    (* replace -x_ with x_ for free indexes in varrhs *)
    Do[
      If[Head[var[[idx]]] === Times && var[[idx]][[1]] === -1, (* arguments start with '-' *)
        (* get x from x_ from -x_ *)
        idxname = var[[idx]][[2]][[1]];
        (* replace -x with x in varrhs *)
        varrhs0 = varrhs0 /. {-idxname -> idxname}
      ]
      ,
      {idx, 1, Length[var]}
    ];
    (* replace -x_ with x_ in var *)
    var0 = var /. var[[0]][indices__] :> var[[0]] @@ Map[Replace[#, -x_ :> x]&, {indices}];
    Return[{var0, varrhs0}]
  ];

Protect[AdjustEQNIndexes];

(* Detailed implementation of SetEQN and SetEQNDelayed *)

SetEQNDetail[checkrhs_, suffix_, var_, varrhs_] :=
  Module[{suffix0, replacetimes = 0},
    suffix0 =
      If[suffix === Null,
        ""
        ,
        ToString[suffix]
      ];
    If[NumericHeadQ[Head[var]],
      Stop[SetEQNDetail::Evar, var]
    ];
    If[checkrhs && !IsDefined[varrhs],
      Stop[SetEQNDetail::Evarrhs, varrhs]
    ];
    ReleaseHold[Hold[IndexSet[var, varrhs]] /. {var[[0]] :> RHSOf[ToString[var[[0]]] <> suffix0] /; replacetimes++ == 0}]
  ];

SetEQNDetail::Evarrhs = "There are undefined terms in the RHS '`1`'!";

SetEQNDetail::Evar = "Var '`1`' is used with IndexSet before, please use a different name!";

Protect[SetEQNDetail];

SetAttributes[SetEQNDelayedDetail, {HoldAll, SequenceHold}];

SetEQNDelayedDetail[suffix_, var_, varrhs_] :=
  Module[{suffix0, replacetimes = 0},
    suffix0 =
      If[suffix === Null,
        ""
        ,
        ToString[suffix]
      ];
    If[NumericHeadQ[Head[var]],
      Stop[SetEQNDelayedDetail::Evar, var]
    ];
    ReleaseHold[Hold[IndexSetDelayed[var, varrhs]] /. {var[[0]] :> RHSOf[ToString[var[[0]]] <> suffix0] /; replacetimes++ == 0}]
  ];

SetEQNDelayedDetail::Evar = "Var '`1`' is used with IndexSet before, please use a different name!";

Protect[SetEQNDelayedDetail];

(*
  Assign var$RHS to varrhs, allowing index patterns such as {1, -cart}.
  - Internally uses 'IndexSetDelayed'.
  - Ensures all variables used in varrhs are defined beforehand.
  - Verifies that the symbol used in var has not been used previously.
*)

Options[SetEQN] = {CheckRHS -> True, SuffixName -> Null};

SetEQN[OptionsPattern[], var_, varrhs_] :=
  Module[{checkrhs, suffix},
    {checkrhs, suffix} = OptionValue[{CheckRHS, SuffixName}];
    (* If[allowlowerfreeindex, {var0, varrhs0} = AdjustEQNIndexes[var, varrhs]]; *)
    SetEQNDetail[checkrhs, suffix, var, varrhs]
  ];

Protect[SetEQN];

(*
  Delayed version of SetEQN.
  - Does not inspect 'varrhs', as it may contain unconventional or unevaluated expressions.
  - HoldAll:      prevents evaluation of arguments for symbolic manipulation.
  - SequenceHold: preserves argument structure by preventing sequence flattening.
*)

SetAttributes[SetEQNDelayed, {HoldAll, SequenceHold}];

Options[SetEQNDelayed] = {SuffixName -> Null};

SetEQNDelayed[OptionsPattern[], var_, varrhs_] :=
  Module[{suffix},
    {suffix} = OptionValue[{SuffixName}];
    SetEQNDelayedDetail[suffix, var, varrhs]
  ];

Protect[SetEQNDelayed];

(*
  ComputeRHSValue - Computes the RHS value for an equation
  The suffix name selects which of the equations set for the variable is
  evaluated; it is an argument, so nothing here reads a mode.
*)
ComputeRHSValue[coordinate_, compname_, suffix_String, extrareplacerules_] :=
  Module[{rhssToValue},
    rhssToValue =
      (compname /. {compname[[0]] -> RHSOf[compname[[0]], suffix]}) //
      DummyToBasis[coordinate] // TraceBasisDummy // ToValues;
    If[GetSimplifyEquation[],
      rhssToValue = rhssToValue // Simplify
    ];
    If[Length[extrareplacerules] > 0,
      rhssToValue = (rhssToValue // ToValues) /. extrareplacerules
    ];
    rhssToValue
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
  The grammar is stated here once and asked twice. IsDefined asks it of a
  right-hand side as the script wrote it, where a leaf is a tensor or a
  covariant derivative; NonCParts asks it of the evaluated one, where a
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

(*
  The three functions below name a grid function at a stencil point and a
  component at an interface. They were shared by backends that are gone:
  nothing in src/ or codes/ calls them, and no test exercises them.
*)

(* GetGFIndexName - Converts integer index to GF index name *)
GetGFIndexName[index_?IntegerQ] :=
  Module[{gfindex},
    gfindex =
      Which[
        index > 0, "p" <> ToString[index],
        index < 0, "m" <> ToString[Abs[index]],
        True, "c0"
      ];
    ToExpression[gfindex]
  ];

Protect[GetGFIndexName];

(* GetGFIndexNameMix2nd - Creates mixed 2nd derivative GF index name *)
GetGFIndexNameMix2nd[index1_?IntegerQ, index2_?IntegerQ] :=
  Module[{gfindex},
    gfindex = ToString[GetGFIndexName[index1]]
           <> ToString[GetGFIndexName[index2]];
    ToExpression[gfindex]
  ];

Protect[GetGFIndexNameMix2nd];

(* GetInterfaceName - Returns the interface name for a component *)
GetInterfaceName[compname_] :=
  Module[{intfname = ToString[compname[[0]]], colist = {"t", "x", "y", "z"}, coindex},
    Do[
      coindex = compname[[icomp]][[1]];
      intfname = intfname <> colist[[coindex + 1]]
      ,
      {icomp, 1, Length[compname]}
    ];
    intfname = ToString[CForm[ToExpression[intfname <> GetGridPointIndex[]]]];
    Return[intfname];
  ];

Protect[GetInterfaceName];

PrintVerbose[var__:""] :=
  Module[{},
    If[GetPVerbose[],
      System`Print[var]
    ]
  ];

Protect[PrintVerbose];

End[];

EndPackage[];
