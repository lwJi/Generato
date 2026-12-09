(* ::Package:: *)

(* Generato`Component`, bind: a declared variable gets storage and one record per independent component *)

(* (c) Liwei Ji, 01/2024 *)

BeginPackage["Generato`Component`", {"xAct`xPerm`", "xAct`xTensor`", "xAct`xCoba`", "Generato`Failure`", "Generato`Context`", "Generato`Variable`"}];

If[!GetQuietMode[],
  System`Print["------------------------------------------------------------"];
  System`Print["Package Generato`Component`, {2024, 1, 11}"];
  System`Print["------------------------------------------------------------"];
];

GridTensors::usage = "GridTensors[var1, var2, ...] declares tensors, binds them to grid storage (C names carry the grid point index), and returns the varlist.\nGridTensors[varlist] takes the var specs as one list, say the one DefTensors returned in a module. A variable that is declared already is bound without being declared again.";

TileTensors::usage = "TileTensors[var1, var2, ...] declares tensors, binds them to tile storage (C names carry the tile point index), and returns the varlist.\nTileTensors[varlist] takes the var specs as one list, say the one DefTensors returned in a module. A variable that is declared already is bound without being declared again.";

TempTensors::usage = "TempTensors[var1, var2, ...] declares tensors, binds them as temporaries (C names carry no point index), and returns the varlist.\nTempTensors[varlist] takes the var specs as one list, say the one DefTensors returned in a module. A variable that is declared already is bound without being declared again.";

GridValues::usage = "GridValues[var1, var2, ...] declares tensors, binds them to grid storage whose value at the point is a local, and returns the varlist. An equation refers to a component as it does to one of GridTensors, by its C name with the grid point index, and a right-hand side is written with the bare name: the local a load of the component declares. The backend says what the loads are; Generate puts the load of a component before the first statement that reads it, where the script has not loaded it.\nGridValues[varlist] takes the var specs as one list, say the one DefTensors returned in a module. A variable that is declared already is bound without being declared again.";

TileValues::usage = "TileValues[var1, var2, ...] declares tensors, binds them to tile storage whose value at the point is a local, and returns the varlist. An equation refers to a component as it does to one of TileTensors, by its C name with the tile point index, and a right-hand side is written with the bare name: the local a load of the component declares. The backend says what the loads are; Generate puts the load of a component before the first statement that reads it, where the script has not loaded it.\nTileValues[varlist] takes the var specs as one list, say the one DefTensors returned in a module. A variable that is declared already is bound without being declared again.";

FindComponent::usage = "FindComponent[variable, comp] returns the component record the record of a bound variable has for a component written in xAct's notation, say gam[{1, -cart}, {2, -cart}], or Missing[\"NotIndependent\", comp] if comp is not one of its independent components.";

Begin["`Private`"];

(*
  IndependentIndices - the independent components of a tensor, as index tuples.
  Tuples gives every tuple with the first slot slowest, and a pair keeps the
  tuples whose two entries are in order: equal entries pass a symmetric pair
  and fail an antisymmetric one.
    IndependentIndices[2, {{1, 2, 1}}, {1, 3}]  ->  {1,1} {1,2} {1,3} {2,2} {2,3} {3,3}
    IndependentIndices[3, {{2, 3, 1}}, {1, 3}]  ->  18 tuples, {1,1,1} {1,1,2} ... {3,3,3}
*)
IndependentIndices[rank_Integer?NonNegative, pairs_List, {iMin_Integer, iMax_Integer}] :=
  Select[Tuples[Range[iMin, iMax], rank], Function[indices, AllTrue[pairs, OrderedPairQ[indices, #]&]]];

OrderedPairQ[indices_List, {first_Integer, second_Integer, 1}] :=
  indices[[first]] <= indices[[second]];

OrderedPairQ[indices_List, {first_Integer, second_Integer, -1}] :=
  indices[[first]] < indices[[second]];

(*
  The record of a bound variable. The store of the records is in
  Variable.wl: a declaration writes the record there, and BindVariable adds
  "Storage", "Chart" and "Components" to it through RecordBinding. No second
  store is kept here.

    <|"Head" -> gam, "Name" -> "gam", "Slots" -> {-i, -j},                    declared
      "Spatial" -> {True, True},
      "Pairs" -> {{1, 2, 1}}, "PrintAs" -> "gam",
      "Relation" -> None, "Base" -> None,
      "Storage" -> "Grid", "Chart" -> cart,                                    bound
      "Components" -> {<|"Comp" -> gam[{1, -cart}, {1, -cart}], "Indices" -> {1, 1}, "Slot" -> 0,
                         "Name" -> "gam11", "Expr" -> gam11[[ijk]]|>, ...}|>

  "Chart" is the chart the components are in, the default chart when the
  variable was bound. A right-hand side is evaluated in it.
  "Comp" is the component in xAct's notation. "Slot" is its position in the
  list, counted from 0 as C does. "Name" is the bare C identifier and "Expr"
  is what an equation refers to, which carries the point index of the storage.

  A component of a value storage, "GridValue" or "TileValue", also keeps
  "Local", the symbol of its bare name:
      "Name" -> "gam11", "Expr" -> gam11[[ijk]], "Local" -> gam11
  Its value at the point is a local of the bare name, which a load declares.
  "Expr" is that of the storage without the local, "Grid" or "Tile", so a
  right-hand side is evaluated and simplified as one that reads the grid
  function is, and its terms and factors stand in the same order: only the
  text differs, where "Local" stands for "Expr" (RHSText in Backend.wl). A
  record has "Local" if and only if its storage is a value storage, and
  that is how a later stage knows a component whose value is loaded.

  A component of a variable that declares a relation also keeps how it
  splits, into a direction and a component of the variable the relation
  names (ComponentSplits). dgamt123, the derivative 1 of gamt23:
      "Directions" -> {1}, "DirectionSlot" -> 0, "BaseSlot" -> 4
  "Directions" are its derivative indices, "DirectionSlot" is their position
  among the directions and "BaseSlot" is the "Slot" of that component. An
  index layout and a stencil call read the three, and no stage splits
  "Indices" or "Slot" again. A time derivative has the one direction {}.

  FindComponent is the one statement of how a component in xAct's notation
  is found among the records of a variable: it is the "Comp" of one of them.
  The mirror of a symmetric pair is the "Comp" of none, and looking for it
  stops nothing: whoever checks a program before anything is computed asks
  here. Whether a variable is bound, and the record of the variable its
  relation names, are asked of the store (BoundQ and BaseRecord in
  Variable.wl).
*)
FindComponent[variable_Association, comp_] :=
  SelectFirst[variable["Components"], #["Comp"] === comp&, Missing["NotIndependent", comp]];

Protect[FindComponent];

(* The range a component index runs over: 1 to 3 in three dimensions, 0 to dim - 1 otherwise *)
ComponentIndexRange[] :=
  With[{dim = GetDim[]},
    If[dim == 3, {1, 3}, {0, dim - 1}]
  ];

(*
    compname: component expr in Mathematica kernel, say Pi[{1,-cart},{2,-cart}]
*)
ComponentName[variable_Association, indices_List, coordinate_] :=
  variable["Head"] @@ MapThread[{#2, If[DownIndexQ[#1], -coordinate, coordinate]}&, {variable["Slots"], indices}];

(* A value storage: the value of a component at the point is a local, and its record keeps the symbol of the local *)
ValueStorageQ[storage_String] :=
  storage === "GridValue" || storage === "TileValue";

(* The point index an equation writes after the C name, which is what storage decides *)
PointIndex[storage_String] :=
  Which[
    storage === "Temp" || GetNoPointIndex[],
      ""
    ,
    storage === "Tile" || storage === "TileValue",
      GetTilePointIndex[]
    ,
    storage === "Grid" || storage === "GridValue",
      GetGridPointIndex[]
  ];

(*
  NewComponentRecord - the one function that builds a component record.
    name: the C identifier, say Pi12, ignoring the information about covariant/contravariant
    expr: what is printed to C code, or lhs, say Pi12[[ijk]]
    local: the symbol of the bare name, say Pi12, kept only in the record
           of a value storage
  split is what the relation of the variable gives the component
  (ComponentSplits below), and is empty where it declares none.

  The name becomes an expression here, and an equation is written with what
  it becomes. So the name has to be read as its own symbol: one that has a
  value in Wolfram, as I has, or as a symbol the script assigned has, would
  be written as the value, Complex(0,1)[ijk] for I[ijk]. The run stops at
  such a name, with the message on the binding the script called, before a
  record of the variable is made.
*)
NewComponentRecord[binding_Symbol, variable_Association, storage_String, coordinate_, indices_List, slot_Integer, split_Association] :=
  Module[{name, local, colist = {"t", "x", "y", "z"}},
    name =
      variable["Name"] <>
        StringJoin[
          If[GetLetterIndices[],
            colist[[# + 1]]
            ,
            ToString[#]
          ]& /@ indices
        ];
    local = ToExpression[name];
    If[!(Head[local] === Symbol && SymbolName[local] === name),
      Stop[MessageName[binding, "EName"], variable["Head"], name, ToString[FullForm[local]]]
    ];
    Join[
      <|
        "Comp" -> ComponentName[variable, indices, coordinate],
        "Indices" -> indices,
        "Slot" -> slot,
        "Name" -> name,
        "Expr" -> ToExpression[name <> PointIndex[storage]]
      |>,
      If[ValueStorageQ[storage], <|"Local" -> local|>, <||>],
      split
    ]
  ];

(*
  The spatial slots that hold the component 0. A tensor of a 4D manifold
  has no such component on a spatial index, so the index tuple is dropped.
  Which slots are spatial is the "Spatial" of the record, which the
  declaration wrote: no index letter is read here.
*)
ZeroSpatialSlots[variable_Association, indices_List] :=
  Pick[variable["Slots"], MapThread[#1 && #2 == 0&, {variable["Spatial"], indices}]];

(*
  TupleKind - what an index tuple of a variable is, said once:
    "Component"  it holds no 0 on a spatial slot, and gets a record
    "Zero"       it is dropped, and is the number 0: its 0 is on up slots only
    "Dropped"    it is dropped and has no value: a 0 is on a down slot
*)
TupleKind[variable_Association, indices_List] :=
  With[{zeroslots = ZeroSpatialSlots[variable, indices]},
    Which[
      zeroslots === {},
        "Component"
      ,
      AllTrue[zeroslots, UpIndexQ],
        "Zero"
      ,
      True,
        "Dropped"
    ]
  ];

(*
  DeclaredForBinding - the declared record of the variable a var names.
  A var whose head is not declared is declared here, so a script declares
  and binds in one call. A head that is declared already is the variable of
  a module, which declares with DefTensors and names no storage: it is bound
  without being declared again, and the record the declaration wrote stands.
  The var is the spec the declaration was given, as DefTensors returned it;
  one that states the variable differently stops the run, since the two
  could not both be true. ParseVar gives a var the one record it has, so the
  two are compared as they are: a derivative states the same variable with
  its symmetry spelled out or left out. A variable is bound once.
  The var names its variable by its head (VarHead in Variable.wl), and the
  declaration is asked for before a record is built of the var: a bound
  variable bound again stops at EBound, whatever else the var states.
  A head that is a tensor and has no record was defined outside Generato:
  DefineTensor stops at it.
*)
DeclaredForBinding[binding_Symbol, var_] :=
  With[{declared = DeclaredVariable[VarHead[var]]},
    Which[
      MissingQ[declared],
        DefineTensor[var]
      ,
      BoundQ[declared],
        Stop[MessageName[binding, "EBound"], declared["Head"], declared["Storage"]]
      ,
      declared =!= ParseVar[var],
        Stop[MessageName[binding, "EDeclared"], declared["Head"], var]
      ,
      True,
        declared
    ]
  ];

(*
  ComponentSplits - how each component of a declared variable splits, one
  association per index tuple and in their order. indices are the index
  tuples of its components, as the one enumeration gives them.
  A variable that declares no relation has no split: the association is
  empty.
  One that declares a relation has the shape of a product (ParseVar in
  Variable.wl): its "Order" leading slots are the direction, and the slots
  after them are those of the variable it names, with its symmetry. The
  enumeration runs the first slot slowest, so the tuples come as one block
  per direction, and each block lists the components of that variable in
  their own order. The split is read off the blocks: d counts the block and
  c the place in it. The record keeps both, so no later stage takes a slot
  apart.
  It reads the record of the variable alone, so the variable a relation
  names need not be bound.
    gamt                       ->  {<||>, ...}
    dgamt, order 1 of gamt     ->  {<|"Directions" -> {1}, "DirectionSlot" -> 0, "BaseSlot" -> 0|>, ...}
    dtgamt, order 0 of gamt    ->  {<|"Directions" -> {}, "DirectionSlot" -> 0, "BaseSlot" -> 0|>, ...}
*)
ComponentSplits[variable_Association, indices_List] :=
  If[!KeyExistsQ[variable, "Order"],
    ConstantArray[<||>, Length[indices]]
    ,
    With[{order = variable["Order"]},
      Catenate[
        MapIndexed[
          <|
            "Directions" -> Take[#1, order],
            "DirectionSlot" -> #2[[1]] - 1,
            "BaseSlot" -> #2[[2]] - 1
          |>&
          ,
          GatherBy[indices, Take[#, order]&]
          ,
          {2}
        ]
      ]
    ]
  ];

(*
  BindVariable - gives the variable of one var its storage and its component
  records, declaring it first if it is not declared.
  The record that is bound is the declared one, as DefineTensor stored it,
  which has the symmetry a declared relation gives it.
  The independent index tuples are enumerated once and each is told apart
  once (TupleKind). The components are the tuples of the kind "Component",
  numbered in that order, each with the split of its variable's relation.
  The records are whole before anything is written. Then xAct is given its
  copy of what they say: ToValues needs the rule from a component to its C
  expression when a right-hand side is evaluated. The rules are written
  here, from the records, and nothing reads a fact back out of them. A
  tuple of the kind "Zero" has no record and is given the number 0. The
  store is written last.
*)
BindVariable[binding_Symbol, storage_String, var_] :=
  Module[{variable = DeclaredForBinding[binding, var], head, slots, coordinate, tuples, indices, components},
    head = variable["Head"];
    slots = variable["Slots"];
    coordinate = GetDefaultChart[];
    tuples = GroupBy[IndependentIndices[Length[slots], variable["Pairs"], ComponentIndexRange[]], TupleKind[variable, #]&];
    indices = Lookup[tuples, "Component", {}];
    components =
      MapThread[
        NewComponentRecord[binding, variable, storage, coordinate, #1, #2, #3]&
        ,
        {indices, Range[0, Length[indices] - 1], ComponentSplits[variable, indices]}
      ];
    PrintVerbose["  Bind ", head, " as ", storage, " in ", coordinate, ": ", Length[components], " components"];
    Scan[ComponentValue[ComponentName[variable, #, coordinate], 0]&, Lookup[tuples, "Zero", {}]];
    Scan[ComponentValue[#["Comp"], #["Expr"]]&, components];
    If[variable["Pairs"] =!= {},
      head @@ slots //
      ToBasis[coordinate] //
      ComponentArray //
      ComponentValue
    ];
    RecordBinding[head, storage, coordinate, components];
  ];

(*
  The bindings, one per storage. Each returns its var specs, so a varlist
  stays a plain list that a script may slice. When input equations are only
  being checked, the tensors are declared and nothing is bound.
*)
BindVarlist[binding_Symbol, storage_String, varlist_List] :=
  Module[{},
    If[GetDeclareOnly[],
      Scan[DeclaredForBinding[binding, #]&, varlist]
      ,
      Scan[BindVariable[binding, storage, #]&, varlist]
    ];
    varlist
  ];

(*
  VarSpecs - the var specs a binding was given: one by one, or as one list,
  which is how a script hands on the list DefTensors returned in a module.
  The two are told apart by the elements: a var spec holds its tensor, which
  is no list, so a list of lists is a list of var specs.
*)
VarSpecs[varlist : {__List}] := varlist;

VarSpecs[vars__] := {vars};

(* Original API: GridTensors[var1, var2, ...] *)
GridTensors[vars__] :=
  BindVarlist[GridTensors, "Grid", VarSpecs[vars]];

(* Original API: TileTensors[var1, var2, ...] *)
TileTensors[vars__] :=
  BindVarlist[TileTensors, "Tile", VarSpecs[vars]];

(* Original API: TempTensors[var1, var2, ...] *)
TempTensors[vars__] :=
  BindVarlist[TempTensors, "Temp", VarSpecs[vars]];

(* The value storages: a grid function, or a tile, whose value at the point is a local *)
GridValues[vars__] :=
  BindVarlist[GridValues, "GridValue", VarSpecs[vars]];

TileValues[vars__] :=
  BindVarlist[TileValues, "TileValue", VarSpecs[vars]];

(* The messages are on the binding the script called *)
Scan[
  Function[binding,
    MessageName[binding, "EBound"] = "Variable `1` is bound already, as `2` storage. A variable is bound once.";
    MessageName[binding, "EDeclared"] = "Variable `1` is declared already, and the var `2` states it differently. A variable is declared once: bind it with the var it was declared with, as DefTensors returned it.";
    MessageName[binding, "EName"] = "Variable `1` has a component of the C name `2`, which Wolfram reads as `3`. An equation refers to a component by the symbol of its name, so it would be written with that value and not with the name: declare the variable under a name whose components have no value."
  ]
  ,
  {GridTensors, TileTensors, TempTensors, GridValues, TileValues}
];

Protect[GridTensors, TileTensors, TempTensors, GridValues, TileValues];

End[];

EndPackage[];
