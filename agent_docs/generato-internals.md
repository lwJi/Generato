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
  codes -- "DefineBackend, Requires, DeclareAssign, IndexSuffix, BaseComponent" --> backend
  module -- "DefTensors" --> variable
  driver -- "GeneratoFailure" --> failure
  stencil -- "GetQuietMode" --> context
  program -- "Stop, GeneratoFailure" --> failure
  program -- "GetConfiguration, PrintVerbose, GetQuietMode" --> context
  program -- "ParseVar, DeclaredVariable, BoundValues" --> variable
  program -- "BoundQ, FindComponent, BaseRecord" --> component
  program -- "RHSOf, SuffixName, NonCParts, ComputeRHSValue" --> equation
  program -- "ResolveBackend, AcceptedModes, Render, FormatterProblem" --> backend
  program -- "Emit" --> emit
  emit -- "GetQuietMode, GetPrintDate, GetPrintHeaderMacro" --> context
  backend -- "Stop" --> failure
  backend -- "GetQuietMode" --> context
  equation -- "Stop" --> failure
  equation -- "GetQuietMode, GetSimplifyEquation" --> context
  equation --> xact
  component -- "Stop" --> failure
  component -- "PrintVerbose, GetCheckInputEquations, GetQuietMode, GetGridPointIndex, GetTilePointIndex, GetUseLetterForTensorComponent, GetInterfaceWithNonCoordBasis" --> context
  component -- "GetDefaultChart, GetDim, ParseVar, DefineTensor, RelationShape, DeclaredVariable, RecordBinding" --> variable
  component --> xact
  variable -- "Stop" --> failure
  variable -- "GetQuietMode, GetSuffixUnprotected" --> context
  variable --> xact
  context -- "Stop" --> failure
```

- an arrow is what a file reads, and its label is every symbol of the file it reads that it names. The check refuses a symbol named without an arrow, and an arrow nothing is named along
- a file of `src/` states its arrows where it has to, to name a symbol of another file at all. A file with a `BeginPackage` states them there, and gives no context. A file with none, `Driver.wl` and `Generato.wl`, reads the files it loads, which it names with no context from there on, and any other file it reads it names by its context, which is the arrow: `Driver.wl` names `GeneratoFailure` by its context
- a file of `codes/` or `module/` is read while a script runs, with every package on the context path, so nothing in it states an arrow and it gives no context. Its arrows are its row of `$Reads` in `tool/Internals.wl`
- `Generato.wl` reads `Failure.wl`, `Context.wl`, `Variable.wl`, `Component.wl`, `Equation.wl`, `Backend.wl`, `Emit.wl`, `Program.wl` and `Stencil.wl`, in that order, each after the files it reads, and names `GetQuietMode` of `Context.wl`
- no arrow enters `Program.wl` and `Stencil.wl`: a script names what they export

## One script

```mermaid
flowchart LR
  wrapper["the Generato wrapper"]
  driver["Driver.wl"]
  script["a script"]
  generato["Generato.wl"]
  context["Context.wl"]
  variable["Variable.wl"]
  xact["xAct"]
  component["Component.wl"]
  equation["Equation.wl"]
  program["Program.wl"]
  wrapper -- "1 wolframscript -script Driver.wl script.wl" --> driver
  driver -- "2 Get" --> script
  script -- "3 Needs" --> generato
  script -- "4 a setter" --> context
  script -- "5 DefTensors" --> variable
  variable -- "5 DefTensor" --> xact
  script -- "6 GridTensors, TileTensors, TempTensors" --> component
  component -- "6 ParseVar, DefineTensor, RelationShape, DeclaredVariable, RecordBinding" --> variable
  component -- "6 ComponentValue" --> xact
  script -- "7 SetEQN, SetEQNDelayed" --> equation
  equation -- "7 IndexSet, IndexSetDelayed" --> xact
  script -- "8 Generate" --> program
  driver -- "9 the exit status" --> wrapper
```

- 1 and 2: the wrapper runs each script in a kernel of its own, and `RunScript` removes the file an earlier run generated before it reads the script
- 3: the script loads `Generato.wl` itself, which reads the files of `src/`
- 5 declares and 6 binds. A binding declares a variable that is not declared yet, so a script that reads no module calls 6 alone
- 8 is the next picture
- 9: the exit status is 1 at any ending but the end of the script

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
  program -- "3 ParseVar, DeclaredVariable" --> variable
  program -- "3 BoundQ, FindComponent, BaseRecord" --> component
  program -- "3 RHSOf" --> equation
  program -- "4 GetConfiguration" --> context
  program -- "4 BoundValues" --> variable
  program -- "5 ComputeRHSValue, NonCParts" --> equation
  program -- "6 Render" --> backend
  backend -- "6 a formatter, on one statement" --> codes
  program -- "7 Emit" --> emit
  emit -- "7 the whole text, once" --> file
```

- 1 and 2: a backend is selected by its name, and its file is read the first time the name is resolved
- 3 is the check: every node is bound against the backend and the records, each problem is reported with the position of its node, and nothing is computed before the last node is bound
- 4: the configuration and the values of the bound variables are read once
- 5 is lowering: one statement per component, the same for every backend. A right-hand side is evaluated here, and the run stops at one that holds what is no C code
- 6: `Render` hands a statement to the formatter at its kind, its mode and the storage of its variable, and a formatter reads nothing else
- 7 is the only write, so a run that stops anywhere leaves no file

## What each file owns

New code goes in the file that owns what it works on. Under a file are the state it keeps, with every function that writes or reads it, the records it builds, with the fields each function writes, what it gives xAct to hold, and what it exports that no other file of `src/`, `codes/` or `module/` names.

- `Failure.wl`: `Stop`, the one way a run fails: a message with text, then a throw tagged `GeneratoFailure`. It is loaded first, reads no setting and prints no banner. Nothing here ends the kernel: `Driver.wl` catches the throw.
- `Context.wl`: the user configuration and nothing else. A key is one `defineConfig` call, which makes its getter and its setter, the key's one writer. What a step of a program does is on its node and what is known of a variable is in its record, so neither is a key.
  - keeps `$CurrentContext`, written by `defineConfig` and read by `defineConfig` and `GetConfiguration`
  - keeps `$Resets`, written by `defineConfig` and read by `ResetContext`
  - exports for a script or a test, named by no other file here: `$CurrentContext` and `ResetContext`
- `Variable.wl`: declare. A var spec becomes a variable record (`ParseVar`) and an xAct tensor (`DefineTensor`), and the one store of the records is here. A relation is checked where it is declared and gives the record its symmetry and its order (`RelationShape`). The index-letter rule, `Is3DAbstractIndex`, is here, and the declaration is its one reader: it writes what the letter says of each slot to the record. It is the first file that reads xAct, so it is the one that loads it.
  - keeps `$Variables`, written by `RecordBinding` and `DefineTensor` and read by `DeclaredVariable`, `BoundValues` and `RecordBinding`
  - keeps `$RelationOrders`, a constant, read by `RelationShape`
  - builds the variable record, one per declared variable: `ParseVar` writes `"Head"`, `"Name"`, `"Slots"`, `"Spatial"`, `"Pairs"`, `"PrintAs"`, `"Relation"` and `"Base"`; `RelationShape` writes `"Pairs"` and `"Order"`; `RecordBinding` writes `"Storage"`, `"Chart"` and `"Components"`
  - gives xAct the tensor of a variable: `DefTensor`, called by `DefineTensor`
  - exports for a script or a test, named by no other file here: `GetDefaultManifold`, `DerivativeOf`, `TimeDerivativeOf` and `Is3DAbstractIndex`
- `Component.wl`: bind. A declared variable gets its storage, its chart and one record per independent component, and xAct gets the value of each component. It keeps no store of its own: a binding is written through `RecordBinding`. What is asked of a bound variable is asked here: `BoundQ`, `VariableRecord`, `FindComponent`, `ComponentRecord` and `BaseRecord`.
  - builds the component record, one per independent component of a bound variable: `NewComponentRecord` writes `"Comp"`, `"Indices"`, `"Slot"`, `"Name"` and `"Expr"`; `ComponentSplits` writes `"Indices"`, `"Directions"`, `"DirectionSlot"` and `"BaseSlot"`
  - gives xAct the value of each component of a bound variable, its C expression or 0, which is what xAct puts in the place of a component when a right-hand side is evaluated: `ComponentValue`, called by `BindVariable`
  - exports for a script or a test, named by no other file here: `IndependentIndices`, `GridTensors`, `TileTensors`, `TempTensors`, `VariableRecord`, `ComponentRecord` and `RequireChart`
- `Equation.wl`: an equation and its right-hand side. `SetEQN` and `SetEQNDelayed` leave the rules of an equation on the symbol `RHSOf` names, `ComputeRHSValue` evaluates the right-hand side of one component, and `OpenParts` is the one grammar of what a right-hand side may hold, asked before the evaluation by `IsDefined` and after it by `NonCParts`. It reads no record: the chart, the suffix name and the values are arguments.
  - gives xAct the rules of an equation, on the symbol `RHSOf` names: `IndexSet`, called by `SetEQNDetail`
  - gives xAct the rules of an equation whose right-hand side is held, on the symbol `RHSOf` names: `IndexSetDelayed`, called by `SetEQNDelayedDetail`
  - exports for a script or a test, named by no other file here: `IsDefined`, `IndexType`, `IndexType3D`, `SetEQN`, `CheckRHS`, `SetEQNDelayed` and `TestEQN`
- `Backend.wl`: what a backend is. The registry, which `DefineBackend` writes and `ResolveBackend` reads, merging a table over the one it builds on; the lookup of a formatter, `AcceptedModes`, `FindFormatter` and `FormatterProblem`, which the check of a program and `Render` both ask; `Requires`, the mark of a formatter that reads a relation; the formatters and the layout rule, `IndexSuffix`, that backends share; and `Render`, which turns statements into lines. It is the one place that says where `codes/` is, and it names no backend.
  - keeps `$BackendDefaults`, a constant, read by `ResolveBackend`
  - keeps `$CodesDirectory`, a constant, read by `BackendFile`
  - keeps `$Backends`, written by `DefineBackend` and read by `RegisteredTable` and `ResolveBackend`
  - keeps `$ReadingBackendFile`, written by `RegisteredTable` and read by `DefineBackend`
  - exports for a script or a test, named by no other file here: `CText`, `FindFormatter`, `$BackendDefaults`, `Assign`, `AddAssign` and `DeclareAssignPlain`
- `Emit.wl`: the one write. A file is its header, the lines `Emit` is given and its footer, and it is opened only when the text is whole. The second line of the header is how `Driver.wl` knows a generated file.
- `Program.wl`: the program as a value, and `Generate`, the one entry point. `Load` and `Store` are inert nodes. `Generate` binds every node against the backend and the records and reports every problem, then lowers each bound node to statements, one per component, which is where a right-hand side is evaluated, and hands the statements to `Render` and the lines to `Emit`. It writes no text of the target code. The names of the removed surface stay defined here, each only to stop the run (`RemovedName`).
  - keeps `$Kinds`, a constant, read by `ParseNode`
  - builds the bound node, a node as the check read it: `ParseNode` writes `"Kind"`, `"Mode"`, `"Subject"`, `"Suffix"` and `"Rules"`; `BindNode` writes `"Position"` and `"Subjects"`
  - builds the statement, what a formatter is handed: `LoadStatement` writes `"Kind"`, `"Mode"`, `"Variable"`, `"Component"`, `"Base"` and `"Config"`; `StoreStatement` writes `"Kind"`, `"Mode"`, `"Variable"`, `"Component"`, `"Base"`, `"RHS"` and `"Config"`
  - exports for a script or a test, named by no other file here: `Load`, `Store`, `ExtraReplaceRules`, `Generate`, `LoadStatement`, `StoreStatement`, `SetMainPrint`, `SetOutputFile`, `PrintInitializations`, `PrintEquations` and `pr`
- `Stencil.wl`: finite-difference stencils: their sample points, their coefficients, and the names of grid functions at stencil points. It is a leaf: it reads `Context.wl` for its banner.
  - keeps `$CenteringStencils`, a constant, read by `GetCenteringStencils`
  - exports for a script or a test, named by no other file here: `GetFiniteDifferenceCoefficients`, `GetCenteringStencils`, `GetUpwindCoefficients`, `StencilCoefficient`, `UpwindSymmetricCoefficient`, `UpwindAntisymmetricCoefficient`, `GetGFIndexName` and `GetGFIndexNameMix2nd`
- `Driver.wl`: what the Generato wrapper runs. `RunScript` removes the file an earlier run of the script generated (`ClearStaleOutput`), runs the script, catches every ending, a throw, an abort or a syntax error, and the file sets the exit status from it. Nothing else in `src/` ends the kernel. It loads no other file of `src/`: the script does.
  - keeps `$OutputExtensions`, a constant, read by `ClearStaleOutput`
  - keeps `$GeneratedMark`, a constant, read by `GeneratedFileQ`
- `Generato.wl`: the loader. It reads the files of `src/` in the order given under the stack, and sets the options of xAct.
- `codes/`: one file per backend, and a file is one `DefineBackend` call: a table from the kind of a statement, its mode and the storage of its variable to a formatter. A formatter takes one statement and returns its lines; it calls no getter and the file assigns no symbol. The tables are at the end of this file.
- `module/`: reusable physics: tensors and equations. A file declares with `DefTensors` and names no storage, no backend and no output: the script that reads it binds the lists it returns.

## The configuration

| Key | Default | Read by |
|---|---|---|
| `"CheckInputEquations"` | `False` | `BindVarlist` in `Component.wl` |
| `"PVerbose"` | `False` | `PrintVerbose` in `Context.wl` |
| `"QuietMode"` | `Environment["QUIET"] === "1"` | `Emit` in `Emit.wl`; as they load: `Backend.wl`, `Component.wl`, `Emit.wl`, `Equation.wl`, `Generato.wl`, `Program.wl`, `Stencil.wl`, `Variable.wl` |
| `"PrintDate"` | `True` | `Emit` in `Emit.wl` |
| `"PrintHeaderMacro"` | `True` | `Emit` in `Emit.wl` |
| `"GridPointIndex"` | `""` | `PointIndex` in `Component.wl` |
| `"TilePointIndex"` | `""` | `PointIndex` in `Component.wl` |
| `"SuffixUnprotected"` | `"$Upt"` | `ParseVar` in `Variable.wl` |
| `"Project"` | `"TEST"` | from a statement: `codes/Nmesh.wl` |
| `"SimplifyEquation"` | `True` | `ComputeRHSValue` in `Equation.wl` |
| `"UseLetterForTensorComponent"` | `False` | `NewComponentRecord` in `Component.wl` |
| `"TempVariableType"` | `"double"` | from a statement: `DeclareAssignPlain` and `DeclareAssign` in `Backend.wl` |
| `"InterfaceWithNonCoordBasis"` | `False` | `PointIndex` in `Component.wl` |

- a key is one `defineConfig` call in `Context.wl`, and its setter is its one writer
- a key is read where the table says, by its getter. One that is read while a variable is declared or bound is fixed in the record, so setting it afterwards changes nothing for that variable
- `Generate` copies the whole configuration into each statement, once, after the check. A formatter reads a key from the statement and calls no getter

## What each backend accepts

| Backend | Kind | Mode | Storage | Formatter | Relation it requires |
|---|---|---|---|---|---|
| `$BackendDefaults` | Store | "Out" | any | `Assign` |  |
| `$BackendDefaults` | Store | "AddTo" | any | `AddAssign` |  |
| `$BackendDefaults` | Store | "Temp" | any | `DeclareAssignPlain` |  |
| "AMReX" | Load | "In" | Grid | `gridLoad` |  |
| "AMReX" | Load | "Out" | Grid | `gridLoad` |  |
| "AMReX" | Store | "Temp" | any | `DeclareAssign` |  |
| "CarpetXGPU" | Load | "In" | Grid | `gridLoad` |  |
| "CarpetXGPU" | Load | "In" | Tile | `tileLoad` |  |
| "CarpetXGPU" | Load | "Out" | Grid | `gridLoad` |  |
| "CarpetXGPU" | Load | "Out" | Tile | `tileLoad` |  |
| "CarpetXGPU" | Load | "Derivs" | Temp | `derivLoad` | DerivativeOf |
| "CarpetXGPU" | Load | "Temp" | Temp | `declare` |  |
| "CarpetXGPU" | Store | "Temp" | any | `DeclareAssign` |  |
| "Nmesh" | Load | "In" | Grid | `inLoad` |  |
| "Nmesh" | Load | "Out" | Grid | `outLoad` | TimeDerivativeOf |
| "Nmesh" | Load | "MoreInOut" | Grid | `moreInOutLoad` |  |
| "Nmesh" | Load | "Temp" | Temp | `declare` |  |

- a row is a formatter as the file of the backend states it, at kind, mode and storage. The keys of a table are what the backend accepts, and a node whose mode or storage has no key is a problem of the check
- a table is merged over the one it builds on, key by key down to the storage: the backend its `"Extends"` names, or `$BackendDefaults`. No backend extends another today
- a formatter marked with `Requires` reads a relation the variable declares, and only such a formatter is handed the record of the variable the relation names
