(* ::Package:: *)

(* Generato`Variable`, declare: a var spec becomes a variable record and an xAct tensor, and the store of the records *)

(* (c) Liwei Ji, 11/2026 *)

(*
  xAct is loaded here, by the first file that reads it, and its banners are
  not printed in quiet mode. The contexts are named in BeginPackage, so the
  script that loads Generato finds the symbols of xAct too.
*)

If[GetQuietMode[],
  Block[{Print},
    BeginPackage["Generato`Variable`", {"xAct`xPerm`", "xAct`xTensor`", "xAct`xCoba`", "Generato`Failure`", "Generato`Context`"}]
  ]
  ,
  BeginPackage["Generato`Variable`", {"xAct`xPerm`", "xAct`xTensor`", "xAct`xCoba`", "Generato`Failure`", "Generato`Context`"}]
];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Variable`, {2026, 11, 28}"];
  System`Print["------------------------------------------------------------"];
];

GetDefaultManifold::usage = "GetDefaultManifold[] returns the first defined manifold, the one variables are declared on. It stops the run if no manifold has been defined.";

GetDefaultChart::usage = "GetDefaultChart[] returns the first chart of the default manifold, the one variables are bound in.";

GetDim::usage = "GetDim[] returns the dimension of the default manifold.";

ParseVar::usage = "ParseVar[var] returns the variable record of a var spec, with the fields \"Head\", \"Name\", \"Slots\", \"Spatial\", \"Pairs\", \"PrintAs\", \"Relation\" and \"Base\". The record of a var that states a relation has the symmetry the relation gives it and \"Order\", its number of derivative indices. It declares nothing. It stops the run if var is no var spec, or if the relation names a variable that is not declared or whose rank, indices or symmetry do not fit.";

VarHead::usage = "VarHead[var] returns the head of the variable a var spec names. It reads the spec alone: no declaration is read and nothing is declared. It stops the run if var is no var spec.";

VarProblem::usage = "VarProblem[var] returns what keeps var from being a var spec, as {tag, arguments...} for the message ParseVar::tag, or None if it is one. It reads the spec alone and stops nothing: VarHead and ParseVar stop at a problem, and a check before anything is computed collects it.";

DerivativeOf::usage = "DerivativeOf -> head, a rule of a var spec, declares the variable as a spatial derivative, of order 1 or 2, of the declared variable head. The derivative indices are the leading ones, and the indices after them are those of head. The symmetry follows from the relation and is left out of the spec.";

TimeDerivativeOf::usage = "TimeDerivativeOf -> head, a rule of a var spec, declares the variable as the time derivative of the declared variable head. Its indices are those of head, and its symmetry follows from the relation and is left out of the spec.";

DissipationOf::usage = "DissipationOf -> head, a rule of a var spec, declares the variable as the dissipation of the declared variable head, a field: the term that is added to the time derivative of the field. Its indices are those of head, and its symmetry follows from the relation and may be left out of the spec.";

SumOf::usage = "SumOf -> head, a rule of a var spec, declares the variable as the temporary the declared variable head is summed in: where the equation of head is stored in parts, each part but the last is added to this variable, and the last is written to head with the sum. Its indices are those of head, and its symmetry follows from the relation and may be left out of the spec.";

DefineTensor::usage = "DefineTensor[var] declares the variable of a var spec: it defines the xAct tensor of the record ParseVar builds of var, stores the record and returns it. It stops the run where ParseVar does, or if the head is a tensor already.";

DefTensors::usage = "DefTensors[var1, var2, ...] declares tensors without binding them to storage, and returns the var specs. It stops the run at a head that is a tensor already.";

DeclaredVariable::usage = "DeclaredVariable[head] returns the record of a declared variable, with \"Storage\", \"Chart\" and \"Components\" once it is bound, or Missing[\"NotDeclared\", head].";

BoundQ::usage = "BoundQ[variable] returns True if variable is the record of a bound variable: what DeclaredVariable returns for a head once a binding has given it \"Storage\". It is False for the record of a variable that is declared and not bound, and for what DeclaredVariable returns for a head that is not declared.";

BaseRecord::usage = "BaseRecord[variable] returns the record of the bound variable that a variable record declares a relation to, by DerivativeOf, by TimeDerivativeOf, by DissipationOf or by SumOf, or None if it declares none or the variable it names is not bound.";

RelatedVariables::usage = "RelatedVariables[head, relation] returns the records of the bound variables that declare a relation to the variable head, in the order they were bound. relation is the name of the relation, \"DerivativeOf\", \"TimeDerivativeOf\", \"DissipationOf\" or \"SumOf\": RelatedVariables[gamt, \"DerivativeOf\"] are the records of the bound derivatives of gamt, of any order, and RelatedVariables[dtgamt, \"SumOf\"] the record of the temporary dtgamt is summed in. It is {} where no bound variable declares the relation to head.";

Is3DAbstractIndex::usage = "Is3DAbstractIndex[index] returns True if the abstract index represents a 3D spatial index (first letter >= 'i').";

BoundVariables::usage = "BoundVariables[] returns the records of the bound variables, in the order they were bound.";

BoundValues::usage = "BoundValues[] returns the C expressions binding gave the components of every bound variable, the \"Expr\" of each of their component records, as the keys of an association.";

RecordBinding::usage = "RecordBinding[head, storage, chart, components] adds \"Storage\", \"Chart\" and \"Components\" to the record of a declared variable: the storage it is kept in, the chart its components are in, and the component records. It stops the run if the head is not declared or is bound already.";

Begin["`Private`"];

(*
  The manifold a script defined first is the one its variables are declared
  on, and the first chart of that manifold is the one they are bound in.
*)
GetDefaultManifold[] :=
  If[Length[$Manifolds] === 0,
    Stop[GetDefaultManifold::NoManifolds]
    ,
    $Manifolds[[1]]
  ];

GetDefaultManifold::NoManifolds = "No manifolds have been defined. Use DefManifold to define a manifold.";

GetDefaultChart[] :=
  ChartsOfManifold[GetDefaultManifold[]][[1]];

GetDim[] :=
  DimOfManifold[GetDefaultManifold[]];

Protect[GetDefaultManifold, GetDefaultChart, GetDim];

(*
  Declaring a variable is DefineTensor on its var: ParseVar builds the
  record, whole, and then xAct is given the tensor and the store the record.

  A var spec is a list of features, in any order:
    the tensor with its slots     dgamt[-k, -i, -j]
    at most one symmetry          Symmetric[{-i, -j}]
    at most one print name        PrintAs -> "dgamt"
    at most one relation          DerivativeOf -> gamt, TimeDerivativeOf -> gamt,
                                  DissipationOf -> gamt or SumOf -> dtgamt

  ParseVar turns it into the variable record. It is the one function that
  builds a record, so a record has one shape wherever it is read:
    {dgamt[-k, -i, -j], DerivativeOf -> gamt, PrintAs -> "dgamt"}
    <|"Head" -> dgamt, "Name" -> "dgamt", "Slots" -> {-k, -i, -j},
      "Spatial" -> {True, True, True},
      "Pairs" -> {{2, 3, 1}}, "PrintAs" -> "dgamt",
      "Relation" -> "DerivativeOf", "Base" -> gamt, "Order" -> 1|>

  "Name" is the head as C code names it: without the suffix that keeps a head
  apart from a system symbol (Pi$Upt is "Pi").
  "Spatial" says of each slot whether its index is spatial, which is what the
  letter of the index says (Is3DAbstractIndex). The letter is read here and
  nowhere after: a later stage reads the field.
  "Pairs" is the symmetry, in the one form it is kept in:
  {first slot, second slot, 1 symmetric | -1 antisymmetric}. The enumeration
  of components reads it, and xAct is given the generating set it spells.
  "Relation" is the relation the spec states, "DerivativeOf",
  "TimeDerivativeOf", "DissipationOf" or "SumOf", and "Base" is the head of
  the variable it names: the one this variable is a derivative of, the
  dissipation of, or the sum of. A record has one of each, so a variable
  names at most one other. Nothing else says what a variable
  differentiates, which field it is the dissipation of, or which variable
  is summed in it: its name carries no meaning. A field the spec does not
  state is None.

  A relation fixes the shape of the variable that declares it. A spatial
  derivative has one or two derivative slots, which commute, and after them
  the slots of its variable with their symmetry; a time derivative, a
  dissipation and a sum have the slots and the symmetry of their variable.
  So the
  components of a derivative are its derivative indices times the
  components of its variable, in that order, and the binding reads that
  product off their list (ComponentSplits in Component.wl): a component
  record keeps its direction and the component it differentiates, which an
  index layout and a stencil call read. The component of a dissipation
  keeps the component of the field it is the dissipation of in the same
  way, with no direction, and the component of a sum the component that is
  summed in it.
  The spec of such a variable leaves the symmetry out, and ParseVar writes
  the record with the "Pairs" and the "Order" the relation gives
  (RelationShape below):
      "Pairs" -> {{2, 3, 1}}          gamt is symmetric
      "Order" -> 1                    one derivative slot; a time derivative,
                                      a dissipation and a sum have 0
  A symmetry that is stated must be that one. A record that declares no
  relation has the "Pairs" its spec states and no "Order".
  The shape is read off the record of the variable the relation names, so
  that variable is declared first, and a var is read against the
  declarations there are: its record is the same whenever it is read after.

  A var names its variable by its head, and what names a declared variable
  reads the head and no record: VarHead reads the spec alone, so a node or
  a lookup asks the store for the record the declaration wrote. Whether a
  var is a var spec at all is asked the same way, of the spec alone, and is
  an answer (VarProblem): VarHead and ParseVar stop at what is none, and
  the check of a program reports it with the place of its node.

  The store: head -> record, one per declared variable. It is private to
  this file and has two writers, one per stage. DefineTensor is handed a
  var and writes the record ParseVar builds of it, so a stored record is
  one ParseVar built. RecordBinding, which the binding in
  Component.wl calls, adds to that same record:
      "Storage" -> "Grid", "Chart" -> cart,
      "Components" -> {<|"Comp" -> gam[{1, -cart}, {1, -cart}], "Indices" -> {1, 1}, "Slot" -> 0,
                         "Name" -> "gam11", "Expr" -> gam11[[ijk]]|>, ...}
  "Chart" is the chart the components are in, which is where the binding
  states it: a later stage reads it and names no chart of its own.
  So a variable that is declared and not bound has a record without
  "Storage". DeclaredVariable reads one record by its head.
  A binding puts the record at the end of the store, so the bound records
  stand in the order their variables were bound, which need not be the
  order they were declared in: a module declares, and the script binds the
  lists it uses in an order of its own. BoundVariables reads them in that
  order.

  BoundQ is the one statement of what a bound variable is: its record has
  "Storage". It is asked of what DeclaredVariable returns, and stops
  nothing, so it tells a bound variable from one that is declared and from
  a head that is not. RecordBinding and BoundVariables ask it too.
  BaseRecord follows a declared relation to the record of the variable it
  names. It does not stop at one that is not bound: only a formatter marked
  with Requires is handed the record, and Render stops there (Backend.wl),
  so a variable is printed without the one its relation names wherever that
  one is not read.

  A relation points from the variable that declares it to the one it names,
  and is stated once, there. RelatedVariables is the question from the
  other end: the bound variables that declare a relation to a given one,
  say the derivatives of a field and its dissipation, or the temporary a
  variable is summed in. It reads across the
  bound records, in the order they were bound, and nothing is written on
  the record a relation names.

  BoundValues reads across the bound records: the "Expr" of every component
  of every bound variable. These are the values an evaluated right-hand side
  may hold, each put there by ToValues in the place of a component, so the
  guard on a right-hand side asks whether a part of it is one of them
  (NonCParts in Equation.wl). They are the keys of an association, so that the
  question is one lookup.
*)

$Variables = <||>;

DeclaredVariable[head_Symbol] :=
  Lookup[$Variables, head, Missing["NotDeclared", head]];

Protect[DeclaredVariable];

BoundQ[variable_] :=
  AssociationQ[variable] && KeyExistsQ[variable, "Storage"];

Protect[BoundQ];

BaseRecord[variable_Association] :=
  With[{base = If[variable["Base"] === None, None, DeclaredVariable[variable["Base"]]]},
    If[BoundQ[base],
      base
      ,
      None
    ]
  ];

Protect[BaseRecord];

BoundVariables[] :=
  Select[Values[$Variables], BoundQ];

RelatedVariables[head_Symbol, relation_String] :=
  Select[BoundVariables[], #["Relation"] === relation && #["Base"] === head&];

Protect[BoundVariables, RelatedVariables];

BoundValues[] :=
  AssociationMap[True&, Catenate[Lookup[#["Components"], "Expr"]& /@ BoundVariables[]]];

Protect[BoundValues];

RecordBinding[head_Symbol, storage_String, chart_, components_List] :=
  With[{variable = DeclaredVariable[head]},
    If[MissingQ[variable] || BoundQ[variable],
      Stop[RecordBinding::EState, head]
    ];
    KeyDropFrom[$Variables, head];
    $Variables[head] = Join[variable, <|"Storage" -> storage, "Chart" -> chart, "Components" -> components|>]
  ];

RecordBinding::EState = "Variable `1` cannot be given storage: it is not declared, or it is bound already.";

Protect[RecordBinding];

FeatureKind[feature_] :=
  Which[
    MatchQ[feature, _Rule | _RuleDelayed],
      "Rule"
    ,
    MatchQ[feature, (Symmetric | Antisymmetric | GenSet)[___]],
      "Symmetry"
    ,
    MatchQ[feature, _Symbol[___]],
      "Tensor"
    ,
    True,
      None
  ];

(*
  SymmetryPairs - a symmetry as pairs of slots, or $Failed if it is not a set
  of disjoint pairs of the tensor's slots.
    Symmetric[{-i, -j}] on dgamt[-k, -i, -j]    ->  {{2, 3, 1}}
    GenSet[Cycles[{1, 2}], Cycles[{3, 4}]]      ->  {{1, 2, 1}, {3, 4, 1}}
    GenSet[-Cycles[{1, 2}], -Cycles[{3, 4}]]    ->  {{1, 2, -1}, {3, 4, -1}}
*)
SymmetryPairs[None, slots_List] := {};

SymmetryPairs[(kind : Symmetric | Antisymmetric)[{first_, second_}], slots_List] :=
  Module[{positions},
    positions = Flatten[Position[slots, Verbatim[#], {1}, Heads -> False]]& /@ {first, second};
    If[MatchQ[positions, {{_}, {_}}] && positions[[1]] =!= positions[[2]],
      {Append[Sort[Flatten[positions]], If[kind === Symmetric, 1, -1]]}
      ,
      $Failed
    ]
  ];

SymmetryPairs[GenSet[cycles__], slots_List] :=
  Module[{pairs},
    pairs =
      Replace[
        {cycles}
        ,
        {
          Cycles[{first_Integer, second_Integer}] :> {Min[first, second], Max[first, second], 1},
          -Cycles[{first_Integer, second_Integer}] :> {Min[first, second], Max[first, second], -1},
          _ -> $Failed
        }
        ,
        {1}
      ];
    If[FreeQ[pairs, $Failed] && DuplicateFreeQ[Flatten[pairs[[All, 1 ;; 2]]]] && SubsetQ[Range[Length[slots]], Flatten[pairs[[All, 1 ;; 2]]]],
      Sort[pairs]
      ,
      $Failed
    ]
  ];

SymmetryPairs[_, _List] := $Failed;

(* The index-letter rule: i onward is spatial *)
Is3DAbstractIndex[idx_] :=
  Module[{},
    LetterNumber[StringPart[ToString[idx /. {Times[-1, x_] :> x}], 1]] >= LetterNumber["i"]
  ];

Protect[Is3DAbstractIndex];

(* What a slot is, whatever its letter: up or down, spatial or not *)
SlotKind[slot_] :=
  {UpIndexQ[slot], Is3DAbstractIndex[slot]};

(*
  DerivativePairs - the symmetry a relation gives, as pairs of slots.
  The derivative slots lead and commute, and the slots after them are those
  of the variable, with its symmetry. A time derivative is the order 0,
  and so are a dissipation and a sum.
    order 0 of gamt, {{1, 2, 1}}   ->  {{1, 2, 1}}
    order 1 of gamt                ->  {{2, 3, 1}}
    order 2 of gamt                ->  {{1, 2, 1}, {3, 4, 1}}
    order 2 of a scalar            ->  {{1, 2, 1}}
*)
DerivativePairs[order_Integer, basepairs_List] :=
  Join[If[order == 2, {{1, 2, 1}}, {}], (# + {order, order, 0})& /@ basepairs];

(*
  RelationShape - the symmetry and the order of a variable, as {pairs, order}:
  what its relation gives it, checked where its var is read. stated is the
  symmetry the spec states.
  A var that states no relation has the symmetry it states and no order.
  The variable a relation names must be declared already, and the order, the
  number of slots the var has more, must be one the relation takes: a spatial
  derivative has one or two slots more than the variable it differentiates,
  a time derivative, a dissipation and a sum as many. The slots after the
  derivative slots must be those of that variable, up or down and spatial
  or not as there, under any letters. The symmetry is then DerivativePairs:
  a spec that leaves it out gets it, and one that states another stops the
  run. The order goes into the record as "Order", so a later stage reads it
  and does not count slots again.
*)
$RelationOrders = <|"DerivativeOf" -> {1, 2}, "TimeDerivativeOf" -> {0}, "SumOf" -> {0}, "DissipationOf" -> {0}|>;

RelationShape[head_Symbol, slots_List, stated_List, None, None] :=
  {stated, None};

RelationShape[head_Symbol, slots_List, stated_List, relation_String, basehead_Symbol] :=
  Module[{base = DeclaredVariable[basehead], order, pairs},
    If[MissingQ[base],
      Stop[ParseVar::EBase, head, relation, basehead]
    ];
    order = Length[slots] - Length[base["Slots"]];
    If[!MemberQ[$RelationOrders[relation], order],
      With[{tag = "E" <> relation},
        Stop[MessageName[ParseVar, tag], head, basehead, Length[slots], Length[base["Slots"]]]
      ]
    ];
    If[SlotKind /@ Drop[slots, order] =!= SlotKind /@ base["Slots"],
      Stop[ParseVar::ESlots, head, relation, basehead, Drop[slots, order], base["Slots"]]
    ];
    pairs = DerivativePairs[order, base["Pairs"]];
    If[!MatchQ[stated, {} | pairs],
      Stop[ParseVar::ESymmetry, head, relation, basehead]
    ];
    {pairs, order}
  ];

(*
  ReadVar - what a var spec states, read off the spec alone:
  {tensor, stated symmetry as pairs, print name, relation, head it names}.
  The features are told apart and counted. It is a list and no record: a
  record is what ParseVar builds of it. What a spec does not state is None,
  and a symmetry that is not stated is {}.
  It is an answer and no failure. Of what is no var spec it returns
  Missing["NotAVarSpec", {tag, arguments...}], the first thing that keeps
  it from being one, for the message ParseVar::tag. This is the one reading
  of a spec, and its two readers differ in what they do with that answer:
  VarFeatures stops at it, and VarProblem hands it on.
*)
(* A rule is told apart by its key: the print name, or a relation. $RelationKey is the keys of the relations, each the name of its row of $RelationOrders *)
$RelationKey = DerivativeOf | TimeDerivativeOf | SumOf | DissipationOf;

$VarRule = (PrintAs -> _String) | ($RelationKey -> _Symbol);

NotAVarSpec[problem__] :=
  Missing["NotAVarSpec", {problem}];

ReadVar[var_List] :=
  With[{kinds = FeatureKind /@ var},
    With[{rules = Pick[var, kinds, "Rule"]},
      Which[
        MemberQ[kinds, None],
          NotAVarSpec["EVar", First[Pick[var, kinds, None]], var]
        ,
        !MatchQ[rules, {$VarRule...}],
          NotAVarSpec["EKey", First[DeleteCases[rules, $VarRule]], var]
        ,
        Count[kinds, "Tensor"] =!= 1 || Count[kinds, "Symmetry"] > 1 || Count[rules, PrintAs -> _] > 1 || Count[rules, $RelationKey -> _] > 1,
          NotAVarSpec["EShape", var]
        ,
        True,
          ReadFeatures[First[Pick[var, kinds, "Tensor"]], First[Pick[var, kinds, "Symmetry"], None], rules]
      ]
    ]
  ];

ReadVar[var_] :=
  NotAVarSpec["EShape", var];

(* The features of a spec whose features are told apart and counted: its one tensor, its symmetry or None, and its rules *)
ReadFeatures[tensor_, symmetry_, rules_List] :=
  With[{stated = SymmetryPairs[symmetry, List @@ tensor]},
    Which[
      Length[tensor] > 4,
        NotAVarSpec["ERank", tensor, Length[tensor]]
      ,
      stated === $Failed,
        NotAVarSpec["ESymmetryType", symmetry, tensor]
      ,
      True,
        Join[
          {tensor, stated, FirstCase[rules, (PrintAs -> printas_) :> printas, None]},
          (* the one relation the spec states, as its name and the variable it names *)
          FirstCase[rules, ((kind : $RelationKey) -> base_) :> {SymbolName[kind], base}, {None, None}]
        ]
    ]
  ];

(* VarFeatures - the features of a var spec, for whoever needs them: what is no var spec stops the run *)
VarFeatures[var_] :=
  Replace[ReadVar[var], Missing["NotAVarSpec", {tag_String, arguments___}] :> Stop[MessageName[ParseVar, tag], arguments]];

(*
  VarProblem - what keeps a var from being a var spec, as {tag,
  arguments...} for the message ParseVar::tag, or None. It stops nothing:
  whoever checks a program before anything is computed collects it, and
  VarHead and ParseVar stop at what it returns.
*)
VarProblem[var_] :=
  Replace[ReadVar[var], {Missing["NotAVarSpec", problem_List] :> problem, _ -> None}];

(* VarHead - the head of the variable a var names, read off the spec alone *)
VarHead[var_] :=
  Head[First[VarFeatures[var]]];

Protect[VarProblem, VarHead];

(*
  ParseVar - the one function that builds a variable record: what the spec
  states (VarFeatures) and the shape its relation gives (RelationShape),
  written once. Nothing is declared here.
*)
ParseVar[var_] :=
  Module[{tensor, stated, printas, relation, basehead, pairs, order},
    {tensor, stated, printas, relation, basehead} = VarFeatures[var];
    {pairs, order} = RelationShape[Head[tensor], List @@ tensor, stated, relation, basehead];
    Join[
      <|
        "Head" -> Head[tensor],
        "Name" -> StringTrim[ToString[Head[tensor]], GetUnprotectedSuffix[]],
        "Slots" -> List @@ tensor,
        "Spatial" -> Is3DAbstractIndex /@ List @@ tensor,
        "Pairs" -> pairs,
        "PrintAs" -> printas,
        "Relation" -> relation,
        "Base" -> basehead
      |>,
      If[order === None, <||>, <|"Order" -> order|>]
    ]
  ];

ParseVar::EVar = "Var feature `1` in `2` unsupported yet!";

ParseVar::EKey = "Rule `1` in var `2` is not understood. The rules a var takes are PrintAs -> \"name\", DerivativeOf -> variable, TimeDerivativeOf -> variable, DissipationOf -> variable and SumOf -> variable.";

ParseVar::EShape = "Var `1` must be a list of one tensor, at most one symmetry, at most one PrintAs and at most one of DerivativeOf, TimeDerivativeOf, DissipationOf and SumOf.";

ParseVar::ERank = "Tensor `1` has `2` indices. A tensor with more than 4 is unsupported yet!";

ParseVar::ESymmetryType = "Symmetry `1` of `2` is unsupported yet! A symmetry must be a set of disjoint pairs of the tensor's indices.";

ParseVar::EBase = "`1` declares `2` -> `3`, but `3` is not a declared variable. Declare `3` before `1`.";

ParseVar::EDerivativeOf = "`1` declares DerivativeOf -> `2`, but `1` has `3` indices and `2` has `4`. A derivative has one or two indices more than the variable it differentiates: the derivative indices come first.";

ParseVar::ETimeDerivativeOf = "`1` declares TimeDerivativeOf -> `2`, but `1` has `3` indices and `2` has `4`. A time derivative has as many indices as the variable it is the time derivative of.";

ParseVar::EDissipationOf = "`1` declares DissipationOf -> `2`, but `1` has `3` indices and `2` has `4`. A dissipation has as many indices as the field it is the dissipation of.";

ParseVar::ESumOf = "`1` declares SumOf -> `2`, but `1` has `3` indices and `2` has `4`. A sum has as many indices as the variable that is summed in it.";

ParseVar::ESlots = "`1` declares `2` -> `3`, but its indices `4` are not the indices `5` of `3`. Each must be up or down, and spatial or not, as it is in `3`.";

ParseVar::ESymmetry = "`1` declares `2` -> `3` and states a symmetry the relation does not give it. Leave the symmetry out: derivative indices commute, and the indices after them have the symmetry of `3`.";

Protect[ParseVar, DerivativeOf, TimeDerivativeOf, DissipationOf, SumOf];

(*
  DefineTensor - declares the variable of a var: builds its record, gives
  xAct the tensor and stores the record.
  The record is whole before xAct is given anything, so a var that fails
  leaves no tensor behind. A head that is a tensor already is a variable
  that is declared, or a tensor defined outside Generato, which has no record.
  xAct is given the symmetry as the generating set the pairs spell.
  An empty PrintAs is not handed on: xAct then prints the tensor by its head.
*)
DefineTensor[var_] :=
  Module[{variable = ParseVar[var], head, printas},
    head = variable["Head"];
    printas = variable["PrintAs"];
    If[xTensorQ[head],
      Stop[DefineTensor::EExists, head]
    ];
    DefTensor @@
      Join[
        {head @@ variable["Slots"], GetDefaultManifold[]},
        If[variable["Pairs"] === {}, {}, {GenSet @@ (#3 Cycles[{#1, #2}]& @@@ variable["Pairs"])}],
        If[StringQ[printas] && StringLength[printas] > 0, {PrintAs -> printas}, {}]
      ];
    $Variables[head] = variable
  ];

DefineTensor::EExists = "`1` is a tensor already. A variable is declared once, please try a different name!";

Protect[DefineTensor];

(* A module declares each of its variables once, so DefTensors stops at a head that is declared already *)
DefTensors[vars__] :=
  Module[{arglist = List[vars]},
    Scan[DefineTensor, arglist];
    arglist
  ];

Protect[DefTensors];

End[];

EndPackage[];
