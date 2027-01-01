# Generato's internals

`wolframscript -script tool/Internals.wl --write` writes this file, from the tables of `tool/Internals.wl` and from `src/`, `codes/` and `module/`, which it reads without loading them. `wolframscript -script tool/Internals.wl` is the check: it prints what in the sources differs from the tables, and says so if this file is not what it would write. `test/unit/InternalsTests.wl` runs both.

## The stack

```mermaid
flowchart TB
  codes["codes/"]
  module["module/"]
  subgraph src["src/"]
    driver["Driver.wl"]
    stencil["Stencil.wl"]
    program["Program.wl"]
    emit["Emit.wl"]
    backend["Backend.wl"]
    equation["Equation.wl"]
    component["Component.wl"]
    variable["Variable.wl"]
    context["Context.wl"]
    failure["Failure.wl"]
  end
  xact["xAct"]
  codes -- "CText, RHSText, DefineBackend, Requires, LoadsValue, Barrier, DeclareAssign, IndexSuffix, BaseComponent" --> backend
  module -- "DefTensors" --> variable
  driver -- "GeneratoFailure" --> failure
  stencil -- "GetQuietMode" --> context
  program -- "Stop" --> failure
  program -- "GetConfiguration, PrintVerbose, GetQuietMode" --> context
  program -- "ParseVar, VarHead, VarProblem, DeclaredVariable, BoundQ, BaseRecord, RelatedVariables, BoundVariables, BoundValues" --> variable
  program -- "FindComponent" --> component
  program -- "EquationSetQ, SuffixName, EquationStages, StagedEquations, ComputePartValue, NonCParts, ComputeRHSValue" --> equation
  program -- "ResolveBackend, AcceptedModes, Render, LoadEffect, FormatterProblem" --> backend
  program -- "Emit" --> emit
  emit -- "Stop" --> failure
  emit -- "GetQuietMode" --> context
  backend -- "Stop" --> failure
  backend -- "GetQuietMode" --> context
  equation -- "Stop" --> failure
  equation -- "GetQuietMode" --> context
  equation --> xact
  component -- "Stop" --> failure
  component -- "PrintVerbose, GetDeclareOnly, GetQuietMode, GetGridPointIndex, GetTilePointIndex, GetLetterIndices, GetNoPointIndex" --> context
  component -- "GetDefaultChart, GetDim, ParseVar, VarHead, DefineTensor, DeclaredVariable, BoundQ, RecordBinding" --> variable
  component --> xact
  variable -- "Stop" --> failure
  variable -- "GetQuietMode, GetUnprotectedSuffix" --> context
  variable --> xact
  context -- "Stop" --> failure
```

- an arrow is what a file reads, and its label is every symbol of the file it reads that it names. The check refuses a symbol named without an arrow, and an arrow nothing is named along
- `Generato.wl` reads `Failure.wl`, `Context.wl`, `Variable.wl`, `Component.wl`, `Equation.wl`, `Backend.wl`, `Emit.wl`, `Program.wl` and `Stencil.wl`, in that order, each after the files it reads, and names `GetQuietMode` of `Context.wl`
- no arrow enters `Program.wl` and `Stencil.wl`: a script names what they export

## One Generate call

```mermaid
flowchart LR
  program["Program.wl"]
  backend["Backend.wl"]
  codes["codes/"]
  variable["Variable.wl"]
  component["Component.wl"]
  equation["Equation.wl"]
  context["Context.wl"]
  emit["Emit.wl"]
  file["the output file"]
  program -- "1 ResolveBackend" --> backend
  backend -- "2 Get" --> codes
  codes -- "2 DefineBackend" --> backend
  program -- "3 AcceptedModes, FormatterProblem" --> backend
  program -- "3 RelatedVariables, VarProblem, VarHead, DeclaredVariable, BoundQ, BaseRecord" --> variable
  program -- "3 FindComponent" --> component
  program -- "3 EquationSetQ, EquationStages, StagedEquations" --> equation
  program -- "4 GetConfiguration" --> context
  program -- "4 BoundValues, BoundVariables" --> variable
  program -- "5 ComputeRHSValue, ComputePartValue, NonCParts" --> equation
  program -- "5 LoadEffect" --> backend
  program -- "6 Render" --> backend
  backend -- "6 a formatter, on one statement" --> codes
  program -- "7 Emit" --> emit
  emit -- "7 the whole text, once" --> file
```

- 1 and 2: a backend is selected by its name, and its file is read the first time the name is resolved
- 3 is the check. A stage of the program, `name -> nodes`, is first replaced by its nodes, each with the name of its stage, and a `Field` node by the loads it stands for, which the records and the `"Field"` of the table give. `Contribution[All]` in a stage is then replaced by the `Contribution` nodes of the parts the equations have at that stage and no other node of the stage stores. Then every node is bound against the backend and the records, each problem is reported with the position of its node, and nothing is computed before the last node is bound. A `Contribution` node is bound to the Store its place among the stages of its equation gives it, and the parts the program stores of each component are held to those stages: a part that is left out, stored twice or out of their order is a problem of the component
- 4: the configuration, the values of the bound variables and the components of the value storages are read once
- 5 is lowering: one statement per component, the same for every backend. A right-hand side is evaluated here, that of a part with the sum it carries, and the run stops at one that holds what is no C code. It stops too where a statement reads what a later node stores or loads, or a sum before its last part, and names the two nodes with their stages. A component of a value storage then gets its load, before the first statement that reads it, unless a load that the table marks with `LoadsValue` stands before. A load that the table marks with `Barrier` is a barrier, and the run stops if what the statements keep across the barriers is not what the option `KeptAcrossBarriers` of the call states
- 6: `Render` hands a statement to the formatter at its kind, its mode and the storage of its variable, and a formatter reads nothing else
- 7 is the only write, so a run that stops anywhere leaves no file

## What each file owns

New code goes in the file that owns what it works on. Under a file are the state it keeps, with every function that writes or reads it, the records it builds, with the fields each function writes, and what it gives xAct to hold.

- `Failure.wl`: `Stop`, the one way a run fails: a message with text, then a throw tagged `GeneratoFailure`, which `Driver.wl` catches.
- `Context.wl`: the user configuration and nothing else: a key is one `defineConfig` call, which makes its getter and its setter.
  - keeps `$CurrentContext`, written by `defineConfig` and read by `defineConfig` and `GetConfiguration`
  - keeps `$Resets`, written by `defineConfig` and read by `ResetContext`
- `Variable.wl`: declare. A var spec becomes a variable record, whole (`ParseVar`, with the shape a relation gives it), and a declaration (`DefineTensor`) gives xAct its tensor and stores it. What names a declared variable reads the head of its var (`VarHead`) and no record, and whether a var is a var spec is an answer (`VarProblem`) that `VarHead` and `ParseVar` stop at; the one store of the records, what is asked of it (`BoundQ`, `BaseRecord`, `RelatedVariables`, `BoundVariables`, `BoundValues`) and the index-letter rule (`Is3DAbstractIndex`) are here.
  - keeps `$Variables`, written by `RecordBinding` and `DefineTensor` and read by `DeclaredVariable`, `BoundVariables` and `RecordBinding`
  - builds the variable record, one per declared variable: `ParseVar` writes `"Head"`, `"Name"`, `"Slots"`, `"Spatial"`, `"Pairs"`, `"PrintAs"`, `"Relation"`, `"Base"` and `"Order"`; `RecordBinding` writes `"Storage"`, `"Chart"` and `"Components"`
  - gives xAct the tensor of a variable: `DefTensor`, called by `DefineTensor`
- `Component.wl`: bind. A variable, declared here if it is not yet, gets its storage, its chart and one record per independent component, and xAct gets the value of each component. A value storage (`GridValues`, `TileValues`) is a grid or a tile whose value at the point is a local: its components keep the symbol of the local. It keeps no store: a binding is written through `RecordBinding`, and the one thing asked here is a component of a bound variable (`FindComponent`).
  - builds the component record, one per independent component of a bound variable: `NewComponentRecord` writes `"Comp"`, `"Indices"`, `"Slot"`, `"Name"`, `"Expr"` and `"Local"`; `ComponentSplits` writes `"Directions"`, `"DirectionSlot"` and `"BaseSlot"`
  - gives xAct the value of each component of a bound variable, its C expression or 0, which is what xAct puts in the place of a component when a right-hand side is evaluated: `ComponentValue`, called by `BindVariable`
- `Equation.wl`: the equations and their right-hand sides. The one store of the equations is here, with its one writer (`SetRules`, which `SetEQN` and `SetEQNDelayed` call) and what is asked of it: whether one is set (`EquationSetQ`), its symbol (`RHSOf`), the right-hand side of one component (`ComputeRHSValue`) and the equation read from right to left (`ContractionRule`). An equation that `SetEQN` is given a stage table for is set in parts, each term at the last of the stages of what it reads: the parts are a second store, which shares no key with the first, with its one writer (`SetParts`) and what is asked of it: the stages of an equation (`EquationStages`), the equations that have parts (`StagedEquations`) and the value of one part of one component (`ComputePartValue`). `OpenParts` is the one grammar of what a right-hand side may hold. It reads no record and no key of the configuration: the chart, the suffix name, whether to simplify and the values are arguments.
  - keeps `$Equations`, written by `SetRules` and read by `RHSOf`, `EquationSetQ` and `SetRules`
  - keeps `$Parts`, written by `SetParts` and read by `EquationStages`, `StagedEquations` and `ComputePartValue`
  - gives xAct the rules of an equation, on the symbol the store keeps for it: `IndexSet`, called by `SetParts` and `SetEQN`
  - gives xAct the rules of an equation whose right-hand side is held, on the symbol the store keeps for it: `IndexSetDelayed`, called by `SetEQNDelayed`
- `Backend.wl`: what a backend is: the registry (`DefineBackend`, `ResolveBackend`), the lookup of a formatter, the marks a table puts on one (`Requires`, `LoadsValue`, `Barrier`) with what is asked of them (`FormatterProblem`, `LoadEffect`), the formatters, the text of a right-hand side (`RHSText`) and the layout rule (`IndexSuffix`) that backends share, and `Render`, which turns statements into lines. It is the one place that says where `codes/` is, and it names no backend.
  - keeps `$Backends`, written by `DefineBackend` and read by `RegisteredTable` and `ResolveBackend`
  - keeps `$ReadingBackendFile`, written by `RegisteredTable` and read by `DefineBackend`
- `Emit.wl`: the one write: the text of a file is whole (`FileText`: its header, the lines `Emit` is given and its footer, from the configuration `Emit` is handed) before the file is opened, and a file that cannot be opened stops the run. The second line of the header is how `Driver.wl` knows a generated file. Under `"CheckOnly"` nothing is written where the file goes: the file that is there is held to the bytes a write of the text gives (`CompareFile`), and one that differs, or is not there, stops the run.
- `Program.wl`: the program as a value, whose nodes `Load`, `Store`, `Contribution` and `Field` are inert, and the three things a script asks of it: `Generate`, which writes the file and is drawn above, `StageTable`, which returns the stage table of a program, and `OrderedStages`, which returns the stages a script keeps by name in the order it states and stops unless that order names every stage once. A stage of the kernel is an element of a program, a block: a rule from its name to its nodes, or an association of such rules. `ExpandProgram` takes the blocks apart before a node is bound and keeps the name of the stage each node stands in, so a `Contribution` in a block that names no stage gets the name of its block, and `ExpandParts` puts, in the place of `Contribution[All]` in a block, the `Contribution` nodes of the parts at its stage that no other node of the block stores. `StageTable` reads the same blocks, the table of the backend and the records, and no equation: it returns the heads that first come into scope at each stage, without those `Dropped` names, which is the stage table `SetEQN` is given. A `Contribution` node stores one part of an equation that is set in parts, and binds to a Store node: the place of its stage among the stages of the equation says which variable it assigns to, with which mode, and whether the sum so far is added (`PartPlace`), and the variable an equation is summed in is the one that declares `SumOf` of its head. The parts the program stores of each component are held to the stages of its equation with the nodes (`PartProblems`). A `Field` node stands for the loads of one component of a field and of what is read from its stencils, and `ExpandField` puts them in its place before a node is bound: the variables are those that declare a relation to the field, and the modes are those the table of the backend names under `"Field"`. Once the right-hand sides are evaluated the statements of each node are held to the order of the nodes (`ReadProblems`): what a node stores or loads is read after that node, and a sum after its last part. Lowering ends with the loads of the value storages, each put before the first statement that reads its component (`PlaceValueLoads`). What the statements then keep across the barriers of the backend (`KeptAcrossBarriers`) is held to what the script states on the call, and a program that keeps anything else stops before it is rendered. It writes no text of the target code, and the names of the removed surface stay defined here, each only to stop the run (`RemovedName`).
  - builds the expanded program, the nodes that are bound with the stage of each: `ExpandProgram` writes `"Nodes"`, `"StageOf"` and `"Stages"`; `ExpandParts` writes `"Nodes"` and `"StageOf"`
  - builds the bound node, a node as the check read it: `ParseNode` writes `"Kind"`, `"Mode"`, `"Subject"`, `"Suffix"`, `"Rules"` and `"Stage"`; `BindNode` writes `"Position"` and `"Subjects"`; `BindPart` writes `"Mode"`, `"Position"`, `"Subjects"`, `"Target"` and `"Carried"`
  - builds the statement, what a formatter is handed: `LoadStatement` writes `"Kind"`, `"Mode"`, `"Variable"`, `"Component"`, `"Base"` and `"Config"`; `StoreStatement` writes `"Kind"`, `"Mode"`, `"Variable"`, `"Component"`, `"Base"`, `"RHS"` and `"Config"`; `PartStatement` writes `"Kind"`, `"Mode"`, `"Variable"`, `"Component"`, `"Base"`, `"RHS"` and `"Config"`; `PlaceValueLoads` writes `"Reads"`
- `Stencil.wl`: finite-difference stencils: their sample points, their coefficients, and the names of grid functions at stencil points.
- `Driver.wl`: what the Generato wrapper runs, one kernel per script. `RunScript` removes the file an earlier run of the script generated (`ClearStaleOutput`), unless the wrapper was given `--check` and set `GENERATO_CHECK`, runs the script and catches every ending, and the exit status is 1 at any ending but the end of the script. Nothing else in `src/` ends the kernel, and it loads no other file of `src/`: the script does.
- `Generato.wl`: the loader: it reads the files of `src/` in the order given under the stack, and sets the options of xAct.
- `codes/`: one file per backend, and a file is one `DefineBackend` call and assigns no symbol. A formatter takes one statement, returns its lines and calls no getter. A table may also name the loads of a field, under `"Field"`. The tables are at the end of this file.
- `module/`: reusable physics: tensors and equations. A file declares with `DefTensors` and names no storage, no backend and no output: the script that reads it binds the lists it returns.

## The configuration

| Key | Default | Read by |
|---|---|---|
| `"DeclareOnly"` | `False` | `BindVarlist` in `Component.wl` |
| `"Verbose"` | `False` | `PrintVerbose` in `Context.wl` |
| `"QuietMode"` | `Environment["QUIET"] === "1"` | as they load: `Backend.wl`, `Component.wl`, `Emit.wl`, `Equation.wl`, `Generato.wl`, `Program.wl`, `Stencil.wl`, `Variable.wl`; from the configuration it is handed: `Emit` in `Emit.wl` |
| `"CheckOnly"` | `Environment["GENERATO_CHECK"] === "1"` | from the configuration it is handed: `Emit` in `Emit.wl` |
| `"PrintDate"` | `True` | from the configuration it is handed: `FileText` in `Emit.wl` |
| `"HeaderGuard"` | `True` | from the configuration it is handed: `FileText` in `Emit.wl` |
| `"GridPointIndex"` | `""` | `PointIndex` in `Component.wl` |
| `"TilePointIndex"` | `""` | `PointIndex` in `Component.wl` |
| `"UnprotectedSuffix"` | `"$Upt"` | `ParseVar` in `Variable.wl` |
| `"Project"` | `"TEST"` | from a statement: `codes/Nmesh.wl` |
| `"SimplifyEquation"` | `True` | from the configuration it is handed: `StoreStatement` and `PartStatement` in `Program.wl` |
| `"RealCoefficients"` | `False` | from the configuration it is handed: `StoreStatement` and `PartStatement` in `Program.wl` |
| `"LetterIndices"` | `False` | `NewComponentRecord` in `Component.wl` |
| `"TempVariableType"` | `"double"` | from a statement: `DeclareAssignPlain` and `DeclareAssign` in `Backend.wl` |
| `"NoPointIndex"` | `False` | `PointIndex` in `Component.wl` |

- a key is one `defineConfig` call in `Context.wl`, and its setter is its one writer
- a key is read where the table says, by its getter. One that is read while a variable is declared or bound is fixed in the record, so setting it afterwards changes nothing for that variable
- `Generate` copies the whole configuration into each statement, once, after the check, and hands the copy to `Emit`. A formatter reads a key from the statement and calls no getter, and what makes a statement or writes the file reads a key from the copy it is handed

## What each backend accepts

| Backend | Kind | Mode | Storage | Formatter | Relation it requires | What the load does |
|---|---|---|---|---|---|---|
| `$BackendDefaults` | Store | "Out" | any | `Assign` |  |  |
| `$BackendDefaults` | Store | "AddTo" | any | `AddAssign` |  |  |
| `$BackendDefaults` | Store | "Begin" | Temp | `DeclareAssignPlain` |  |  |
| `$BackendDefaults` | Store | "Temp" | any | `DeclareAssignPlain` |  |  |
| "AMReX" | Load | "In" | Grid | `gridLoad` |  |  |
| "AMReX" | Load | "Out" | Grid | `gridLoad` |  |  |
| "AMReX" | Store | "Temp" | any | `DeclareAssign` |  |  |
| "CarpetXGPUBlocks" | Load | "First" | GridValue | `stencilsFirst` |  |  |
| "CarpetXGPUBlocks" | Load | "Second" | GridValue | `stencilsSecond` |  | ends with a barrier |
| "CarpetXGPUBlocks" | Load | "Stencil" | Temp | `fromStencils` | DerivativeOf |  |
| "CarpetXGPUBlocks" | Load | "Dissipation" | Temp | `dissipation` | DissipationOf |  |
| "CarpetXGPUBlocks" | Load | "InAgain" | GridValue | `valueLoadAgain` |  | loads the value |
| "CarpetXGPUBlocks" | Load | "Again" | GridValue | `valueAgain` |  | loads the value |
| "CarpetXGPUBlocks" | Store | "Out" | Grid | `storeIf` |  |  |
| "CarpetXGPU" | Load | "In" | Grid | `gridLoad` |  |  |
| "CarpetXGPU" | Load | "In" | Tile | `tileLoad` |  |  |
| "CarpetXGPU" | Load | "In" | GridValue | `valueLoad` |  | loads the value |
| "CarpetXGPU" | Load | "In" | TileValue | `valueLoad` |  | loads the value |
| "CarpetXGPU" | Load | "Out" | Grid | `gridLoad` |  |  |
| "CarpetXGPU" | Load | "Out" | Tile | `tileLoad` |  |  |
| "CarpetXGPU" | Load | "Pointer" | GridValue | `gridPointer` |  |  |
| "CarpetXGPU" | Load | "Pointer" | TileValue | `tilePointer` |  |  |
| "CarpetXGPU" | Load | "Derivs" | Temp | `derivLoad` | DerivativeOf |  |
| "CarpetXGPU" | Load | "Temp" | Temp | `declare` |  |  |
| "CarpetXGPU" | Store | "Temp" | any | `DeclareAssign` |  |  |
| "Nmesh" | Load | "In" | Grid | `inLoad` |  |  |
| "Nmesh" | Load | "Out" | Grid | `outLoad` | TimeDerivativeOf |  |
| "Nmesh" | Load | "MoreInOut" | Grid | `moreInOutLoad` |  |  |
| "Nmesh" | Load | "Temp" | Temp | `declare` |  |  |

- a row is a formatter as the file of the backend states it, at kind, mode and storage. The keys of a table are what the backend accepts, and a node whose mode or storage has no key is a problem of the check
- a table is merged over the one it builds on, key by key down to the storage: the backend its `"Extends"` names, or `$BackendDefaults`. "CarpetXGPUBlocks" extends "CarpetXGPU"
- a formatter marked with `Requires` reads a relation the variable declares, and only such a formatter is handed the record of the variable the relation names
- a load marked with `LoadsValue` reads the value of a component of a value storage into its local, so `Generate` puts no load of the component after it. One marked with `Barrier` ends with a barrier, and the variables whose value a program keeps across the barriers of a variable are those the script states with `KeptAcrossBarriers`. `LoadEffect` is how `src/` asks, and it names no mode for either
- a table may state `"Field"`, which names modes of `"Load"` and no formatter: the two modes of the stencils of a component of a field, without and with its second derivatives, and the modes of a derivative and of the dissipation that are read from them. `ExpandField` puts the loads of a `Field` node in its place with these modes, so `src/` names none of them. "CarpetXGPUBlocks" states `"Stencils" -> {"First", "Second"}`, `"Derivative" -> "Stencil"` and `"Dissipation" -> "Dissipation"`
