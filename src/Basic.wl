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

IsDefined::usage = "IsDefined[term] returns True if term is a defined tensor or constant, False otherwise.";

IndexType::usage = "IndexType[compindexlist, indextype] returns True if the second component index satisfies indextype.";

IndexType3D::usage = "IndexType3D[compindexlist, indextype] returns True if the second component index satisfies indextype and is a 3D index.";

RHSOf::usage = "RHSOf[var] returns the symbol var$RHS.\nRHSOf[var, suffix] returns the symbol varsuffix$RHS.";

SetEQN::usage = "SetEQN[var, varrhs] assigns varrhs to var$RHS using IndexSet.\nSetEQN[{CheckRHS->bool, SuffixName->suffix}, var, varrhs] assigns with options.";

CheckRHS::usage = "CheckRHS is an option for SetEQN that specifies whether to verify all terms in the right-hand side are defined.";

SetEQNDelayed::usage = "SetEQNDelayed[var, varrhs] assigns varrhs to var$RHS using IndexSetDelayed.\nSetEQNDelayed[{SuffixName->suffix}, var, varrhs] assigns with a suffix.";

NonCParts::usage = "NonCParts[rhs] returns the parts of an evaluated right-hand side that are no C code, each the outermost expression that is none: the head of a tensor applied to anything, say wU[{1, cart}], uU[j] or uU[1], or to nothing, wS[], an expression whose head is no symbol, such as a derivative, CD[{1, -cart}][phi], a function of Wolfram or of xAct that C text is not written for, If[c > 0, a, b], and a symbol of Wolfram or of xAct that is no numeric quantity, Null, $Failed or True. It returns {} if all of the right-hand side is C code.";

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

IsDefined[term_] :=
  Module[{head = Head[term]},
    Which[
      NumberQ[term],
        Return[True]
      ,
      IsExprComb[head],
        Module[{subterms, undefinedsubterm = 0},
          subterms = Apply[List, term];
          Do[
            If[!IsDefined[subterms[[isub]]],
              undefinedsubterm = isub;
              Break[]
            ]
            ,
            {isub, 1, Length[subterms]}
          ];
          If[undefinedsubterm > 0,
            (* False is the answer, not a failure of generation: SetEQN reads it and stops with its own message *)
            Message[IsDefined::ETerm, undefinedsubterm, term];
            Return[False]
            ,
            Return[True]
          ]
        ]
      ,
      head === Symbol,
        Return[ConstantSymbolQ[term]]
      ,
      Head[head] === Symbol,
        Return[xTensorQ[head]]
      ,
      CovDQ[Head[head]],
        Return[True]
      ,
      True,
        Stop[IsDefined::EType, term]
    ]
  ];

IsDefined::ETerm = "The `1`-th subterm in '`2`' is not defined!";

IsDefined::EType = "The Expression type of '`1`' is not detectable!";

Protect[IsDefined];

(* The functions a right-hand side may hold are stated once, in NumericHeadQ below: what SetEQN accepts is what NonCParts lets through *)
IsExprComb[head_] :=
  NumericHeadQ[head];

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
    If[IsExprComb[Head[var]],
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
    If[IsExprComb[Head[var]],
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
  NonCParts - the parts of an evaluated right-hand side that are no C code.
  The question is asked of C and not of xAct: every clause says what C text
  is written for, and what none of them names is returned. So a shape nobody
  thought of stops the run where it would otherwise be written to the file.
  C code is:
  - a number or a string;
  - a symbol that belongs to neither Wolfram nor xAct, which is a name of
    the C code, or one the kernel takes for a numeric quantity (NumericQ),
    Pi. Any other symbol of the two is what an evaluation left where it
    gave no value: Null, which is what a right-hand side that ends in ";"
    evaluates to, $Failed, Indeterminate, True;
  - head[arguments] whose head is a symbol and whose arguments are C code,
    where the head is a numeric one (NumericHeadQ) or belongs to neither
    Wolfram nor xAct: a function of the C code.
    A function of Wolfram that is still there was left unevaluated, say an If
    whose condition is neither True nor False.
    A symbol is asked the same question as a leaf and as a head (OwnedQ):
    one of Wolfram or of xAct is C code only where the kernel marks it
    numeric;
  - and never the head of a tensor applied to anything, or to nothing.
    ToValues puts the C expression of a component in its place, and the
    values are written where a variable is bound (BindVariable in
    Component.wl). A tensor that is still there on component indices, or a
    scalar, was given no value: it is a variable that is declared and not
    bound, or a tensor defined outside Generato that ComponentValue was not
    called for. One on an abstract index is on an index the left-hand side
    does not name, which is no dummy, so no component was put in its place.
    One on anything else, uU[1], is no component at all. The C expression of
    a component is never of this shape: it is a name of its own, gam11, or
    for a scalar the head alone, s, and a point index is written after it as
    a part, gam11[[ijk]] or s[[ijk]] (NewComponentRecord in Component.wl).
    A point index set as "[ijk]" would make a bound scalar read s[ijk],
    which stops here; every script sets it as a part, or as "".
  An expression whose head is no symbol is no C code, as C has no call of a
  call: that is every derivative, CD[{1, -cart}][phi] or LieD[uU[k]][phi],
  and none of them is named here. A derivative an equation reads is a
  variable of its own, declared with DerivativeOf.
    uU1 + wU[{1, cart}] + wS[] + uU[j]  ->  {wU[{1, cart}], wS[], uU[j]}

  NumericHeadQ - the heads of Wolfram a right-hand side may hold. No list of
  them is kept: the kernel marks a function that stays as it is on symbols
  with the attribute NumericFunction, which is the operators and the
  functions CForm prints under their own names, Sin, Abs, Max, Mod. What is
  still there without the mark was left unevaluated: If, a comparison, Det,
  a List. Part has no mark and is taken too: it is how a component names
  its point. The kernel rewrites one marked function into another, 1/Tanh[x]
  into Coth[x], and the mark holds for both.
*)
NumericHeadQ[head_Symbol] :=
  head === Part || MemberQ[Attributes[head], NumericFunction];

NumericHeadQ[_] :=
  False;

(* A symbol of Wolfram or of xAct: one of them was to evaluate it away *)
OwnedQ[symbol_Symbol] :=
  StringStartsQ[Context[symbol], "System`" | "xAct`"];

NonCParts[_?NumberQ | _String] :=
  {};

NonCParts[symbol_Symbol] :=
  If[OwnedQ[symbol] && !NumericQ[symbol], {symbol}, {}];

NonCParts[expr : head_Symbol[arguments___]] :=
  If[(NumericHeadQ[head] || !OwnedQ[head]) && !xTensorQ[head],
    Join @@ (NonCParts /@ {arguments})
    ,
    {expr}
  ];

NonCParts[expr_] :=
  {expr};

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
