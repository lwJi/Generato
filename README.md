# Generato

A Wolfram Language code generator that produces C/C++ from symbolic tensor expressions using xAct. Designed for numerical relativity and computational physics applications.

## Prerequisites

- [Wolfram Engine](https://www.wolfram.com/developer/) (free) or Mathematica
- [xAct](http://www.xact.es) tensor algebra package

## Installation

```bash
git clone https://github.com/lwJi/Generato.git
export GENERATO="/path/to/Generato"
```

## Quick Start

```wolfram
(* Load Generato *)
Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]

(* Define 3D manifold and coordinates *)
DefManifold[M3, 3, IndexRange[a, z]];
DefChart[cart, M3, {1, 2, 3}, {X[], Y[], Z[]}, ChartColor -> Blue];
DefMetric[1, euclid[-i, -j], CD];
MetricInBasis[euclid, -cart, DiagonalMatrix[{1, 1, 1}]];

(* Declare tensors and bind them to grid storage *)
OutputVars = GridTensors[{rU[i], PrintAs -> "r"}];
InputVars = GridTensors[{uU[i], PrintAs -> "u"}];

(* Set equations *)
SetEQN[rU[i_], 2 uU[i]];

(* Generate code: the backend, the output file and the program *)
Generate["CarpetXGPU", "output.hxx", {
  Load[OutputVars, "Out"],
  Load[InputVars, "In"],
  "",
  Store[OutputVars, "Out"]
}];
```

Run with: `Generato script.wl`

The program is a list. A string is a line of output, `Load[varlist, mode]` brings the components of its variables into scope, and `Store[varlist, mode]` writes their equations. The file is written once, when every line of it has been built. A run that fails prints a message, writes no file, and makes `Generato` exit non-zero.

## Examples

**Simple example:**
```bash
cd test/regression/CarpetXGPU && Generato test.wl
```

**GHG formulation of Einstein's equations:**
- Notebook: [test/regression/Nmesh/GHG_rhs.ipynb](https://github.com/lwJi/Generato/blob/main/test/regression/Nmesh/GHG_rhs.ipynb)
- Script: `cd test/regression/Nmesh && Generato GHG_rhs.wl`

## Architecture

### A script is a value

A script is setters, declarations, bindings, equations and one `Generate` call. Each stage reads a value the stage before it produced:

1. **declare**: a var spec becomes a variable record with its rank, its symmetry and the variable it differentiates (`DefTensors`).
2. **bind**: a variable gets its storage and one record per independent component (`GridTensors`, `TileTensors`, `TempTensors`, `GridValues`, `TileValues`).
3. **lower**: `Generate` checks every node of the program, then turns each into one statement per component, with its right-hand side evaluated. A component of a value storage gets its load before the first statement that reads it.
4. **render**: the backend table turns each statement into lines, and the file is written once.

### Core Modules (src/)

| Module | Purpose |
|--------|---------|
| Generato.wl | Package loader |
| Failure.wl | `Stop`, the one error path |
| Context.wl | User configuration (`$CurrentContext`), one `defineConfig` call per key |
| Variable.wl | Declarations: `DefTensors`, var specs, the variable records |
| Component.wl | Bindings: `GridTensors`, `TileTensors`, `TempTensors`, `GridValues`, `TileValues`, the component records |
| Equation.wl | `SetEQN`, `SetEQNDelayed`, right-hand-side evaluation |
| Backend.wl | `DefineBackend`, the shared formatters, `Render` |
| Emit.wl | The one write |
| Program.wl | `Load`, `Store`, `Generate` |
| Stencil.wl | Finite difference stencils |
| Driver.wl | What the `Generato` wrapper runs: it clears a stale output and sets the exit status |

### Backends (codes/)

Each file is one `DefineBackend` call: a table of formatters keyed by kind of step, mode and storage. The keys of a table are the modes the backend accepts.

| Backend | Output | Description |
|---------|--------|-------------|
| CarpetXGPU.wl | .hxx | GPU-enabled CarpetX |
| CarpetXGPUBlocks.wl | .hxx | The body of a CarpetX kernel that takes the derivatives of a field from its stencils. It extends CarpetXGPU |
| AMReX.wl | .hxx | AMReX AMR library |
| Nmesh.wl | .c | Structured mesh (C output) |

| Backend | `Load` mode | For variables bound by |
|---------|-------------|------------------------|
| CarpetXGPU | `"In"`, `"Out"` | `GridTensors`, `TileTensors` |
| CarpetXGPU | `"Pointer"`, `"In"` | `GridValues`, `TileValues` |
| CarpetXGPU | `"Derivs"` | `TempTensors`, declaring `DerivativeOf` |
| CarpetXGPU | `"Temp"` | `TempTensors` |
| CarpetXGPUBlocks | every mode of CarpetXGPU | as for CarpetXGPU |
| CarpetXGPUBlocks | `"First"`, `"Second"`, `"InAgain"`, `"Again"` | `GridValues` |
| CarpetXGPUBlocks | `"Stencil"` | `TempTensors`, declaring `DerivativeOf` |
| CarpetXGPUBlocks | `"Dissipation"` | `TempTensors`, declaring `DissipationOf` |
| AMReX | `"In"`, `"Out"` | `GridTensors` |
| Nmesh | `"In"`, `"MoreInOut"` | `GridTensors` |
| Nmesh | `"Out"` | `GridTensors`, declaring `TimeDerivativeOf` |
| Nmesh | `"Temp"` | `TempTensors` |

All four take the `Store` modes `"Out"`, `"AddTo"` and `"Temp"`, for any storage, and `"Begin"`, for a temporary. `"Temp"` declares a temporary, which CarpetXGPU and AMReX make `const`. `"Begin"` declares a sum with its first terms, by the temporary type alone, and `"AddTo"` adds to it.

A script selects a backend by its name in the `Generate` call. It may register one of its own first, which states only what differs from the backend it extends:

```wolfram
DefineBackend["CarpetXPoint", <|
  "Extends" -> "CarpetXGPU",
  "Load" -> <|"In" -> <|"Grid" -> Function[statement, {...}]|>|>
|>];

Generate["CarpetXPoint", "output.hxx", {...}];
```

A formatter takes one statement, a record with the variable, the component and the configuration, and returns its lines. `test/regression/CarpetXGPU/testVariant.wl` is a complete example.

A formatter of a load says in the table what the load does to a value at the point, with a mark around it:

```wolfram
"In"     -> <|"GridValue" -> LoadsValue[valueLoad]|>      (* reads the value of a component into its local *)
"Second" -> <|"GridValue" -> Barrier[stencilsSecond]|>    (* ends with a barrier, where the threads of a kernel wait *)
"Temp"   -> <|"Temp" -> Declares[declare]|>               (* declares the local of a temporary and assigns nothing *)
```

`Generate` puts no load of a component after a load marked with `LoadsValue`. A backend that states a formatter of its own for `"In"` on `GridValues` or `TileValues` marks it too: without the mark the load is put a second time. A value that is loaded before a load marked with `Barrier` and read after it is kept across the barrier, and a script states what its program keeps with `KeptAcrossBarriers`, an option of `Generate`. A load of a temporary marked with `Declares` gives the temporary no value: a statement reads it after the `Store` that assigns it, and `StageTable` has it at the block of that `Store`. Without the mark a load of a temporary is taken to read its value, as a derivative is read from its stencils.

#### CarpetXGPUBlocks

The file this backend writes is the body of a loop over points and has no loop of its own: its statements are the body of the lambda that a thorn hands to `Blocks::loop` of FiniteDiffX's `finitediffx_blocks.hxx`. The comment at the head of `codes/CarpetXGPUBlocks.wl` has the names the statements read and the one branch the backend writes. A field is bound with `GridValues` and its derivatives and its dissipation with `TempTensors`, and the stencils read the pointer `p_<component>` that the `"Pointer"` load of CarpetXGPU declares.

| Node | Line in the file |
|------|------------------|
| `Load[W[], "Second"]`, or `"First"` | `const auto st_W = stencils.second(p_W + ijk);`, or `stencils.first` |
| `Load[dW[{1, -cart}], "Stencil"]` | `const auto dW1 = st_W.d1;` |
| `Load[dissW[], "Dissipation"]` | `const auto dissW = st_W.diss;` |
| `Load[alpha[], "In"]` | `const auto alpha = p_alpha[ijk];` |
| `Load[W[], "InAgain"]` | `auto W = p_W[ijk];` |
| `Load[W[], "Again"]` | `W = p_W[ijk];` |
| `Store[dtW[], "Out"]` | `if (store)` before the assignment |

`"Second"` has the second derivatives too, `dd11` to `dd33`, and ends with a barrier. The first load of a field that will be reloaded uses `"InAgain"` because `"In"` declares a `const` local. The backend marks `"InAgain"` with `LoadsValue[formatter, "Mutable"]` and `"Again"` with `LoadsValue[formatter, "Reload"]`. A reload without an earlier mutable declaration of the same component stops generation with `Generate::EReload`.

A script does not write the first three rows. One `Field` node is the loads of one component of a field, and `Generate` finds what is read from the stencils by the declarations: the bound variables that declare `DerivativeOf` or `DissipationOf` the field.

```wolfram
dWVarlist    = TempTensors[{dW[-k], DerivativeOf -> W}];
ddWVarlist   = TempTensors[{ddW[-i, -j], Symmetric[{-i, -j}], DerivativeOf -> W}];
dissWVarlist = TempTensors[{dissW[], DissipationOf -> W}];

Field[W[], {Load[W[], "Again"]}]
```

| The loads of `Field[W[], nodes]`, in order | |
|------|------------------|
| `Load[W[], "Second"]` | `"Second"` where a second derivative of the field is bound, and `"First"` where none is |
| `nodes` | The loads of the values at the point that stand right after the stencils. `Field[W[]]` has none |
| `Load[dW[{k, -cart}], "Stencil"]` | The first derivatives of the component, by direction |
| `Load[ddW[{k, -cart}, {l, -cart}], "Stencil"]` | Its second derivatives, by pair of directions |
| `Load[dissW[], "Dissipation"]` | Its dissipation |

The node takes one component, so a field with more is a `Table` of them: `Table[Field[gamt[{a, -cart}, {b, -cart}]], {a, 3}, {b, a, 3}]`. A derivative that is not bound has no load, and the position `Generate` reports a problem with counts the loads and not the `Field` node. `test/regression/CarpetXGPUBlocks/testBlocks.wl` is a complete example.

A backend of your own that takes what a field has from stencils names the four modes in its table, by what each is for, and without the key a `Field` node stops with `Generate::EField`:

```wolfram
"Field" -> <|"Stencils" -> {"First", "Second"}, "Derivative" -> "Stencil", "Dissipation" -> "Dissipation"|>
```

The value of a field is kept across a barrier when it is loaded before the barrier and read after it with no load between: by a load of the script, or by one `Generate` put before the first statement that reads it. No build without a device has a barrier, so no test on a host can tell a program that keeps one value more or less from the one that was timed. The script states what its program keeps, by the variable whose stencils end with the barrier, and `Generate` stops at a program that keeps anything else and writes nothing:

```wolfram
Generate["CarpetXGPUBlocks", "kernel.hxx", program,
  KeptAcrossBarriers -> <|W -> {alpha, Theta}|>];
```

```text
Generate::EKept: Across the barriers of W the program keeps W, alpha, Theta, and the script states alpha, Theta.
```

A variable the table does not name is stated to keep nothing, and without the option so is every variable: a program that keeps a value across a barrier and states none stops. The message has what the program keeps across the barriers of each variable where the two differ, in the order the values are loaded, so the table can be written from it.

The derivatives of a field are not kept either, so an equation whose terms read the derivatives of several fields is stored in parts, one per stage of the kernel: `SetEQN` with `Stages` splits it and `Contribution` nodes store the parts. See "An equation stored in parts" under Equation Setting.

## API Reference

### Declaring and Binding Tensors

| Function | Description |
|----------|-------------|
| `DefTensors[var, ...]` | Declare tensors without binding them to storage; this is what a file in `module/` does |
| `GridTensors[var, ...]` | Declare tensors and bind them to grid storage (C names carry the grid point index) |
| `TileTensors[var, ...]` | Declare tensors and bind them to tile storage (C names carry the tile point index) |
| `TempTensors[var, ...]` | Declare tensors and bind them as temporaries (no point index) |
| `GridValues[var, ...]` | Declare tensors and bind them to grid storage whose value at the point is a local (a right-hand side has the bare C name) |
| `TileValues[var, ...]` | Declare tensors and bind them to tile storage whose value at the point is a local (a right-hand side has the bare C name) |

A var spec is a list: the tensor with its indices, and optionally a symmetry, `PrintAs -> "name"`, and one of `DerivativeOf -> v`, `TimeDerivativeOf -> v`, `DissipationOf -> v` and `SumOf -> v`. The index letter carries meaning: `i` onward is spatial.

```wolfram
{dgamt[-k, -i, -j], Symmetric[{-i, -j}], DerivativeOf -> gamt, PrintAs -> "dgamt"}
```

- `DerivativeOf -> v` declares a spatial derivative of the declared variable `v`. The derivative indices are the leading ones.
- `TimeDerivativeOf -> v` declares the time derivative of `v`.
- `DissipationOf -> v` declares the dissipation of the field `v`: `{dissgamt[-i, -j], DissipationOf -> gamt}`. It has the indices of `v`, and its symmetry, which the spec may leave out.
- `SumOf -> v` declares the temporary the variable `v` is summed in where the equation of `v` is stored in parts: `{sumgamt[-i, -j], SumOf -> dtgamt}`. It has the indices of `v`, and its symmetry, which the spec may leave out. See "An equation stored in parts" below.
- A binding also takes the list `DefTensors` returned, so a script binds what a module declared: `ADMVarlist = GridTensors[ADMVars]`. A variable is bound once.
- A component bound by `GridValues` or `TileValues` is read from its grid function or tile once, into a local of its bare name. In CarpetXGPU, `Load[varlist, "Pointer"]` copies the pointer under `p_<name>`, and `Load[varlist, "In"]` reads the value through it: `const auto W = p_W[ijk];`. A script need not write the second: `Generate` puts it before the first `Store` whose right-hand side reads the component, unless a `Load` that reads the value stands before: one with `"In"`, or with another mode the backend marks with `LoadsValue`. A right-hand side is simplified as it is for `GridTensors` and `TileTensors`, with its terms and factors in the same order, and written without the point index. `test/regression/CarpetXGPU/testValues.wl` is a complete example.

### Code Generation

| Function | Description |
|----------|-------------|
| `Generate[backend, file, program]` | Check the program, then write `file` through the backend named. Option: `KeptAcrossBarriers` |
| `Load[varlist, mode]` | A node: bring the components of the variables into scope. Option: `ChartName` |
| `Store[varlist, mode]` | A node: write the equations of the variables. Options: `SuffixName`, `ChartName`, `ExtraReplaceRules` |
| `name -> nodes` | An element of a program: a stage of the kernel, its name and the nodes of its block. See "An equation stored in parts" below |
| `Contribution[head]`, `Contribution[component]` | A node of a stage: store the part at that stage of an equation that `SetEQN` set in parts, of a variable or of one component. Option: `SuffixName`. See "An equation stored in parts" below |
| `Contribution[head, stage]`, `Contribution[component, stage]` | The same node with its stage named, in a stage or outside one |
| `Contribution[All]` | A node of a stage: the `Contribution` nodes of every part at that stage that no other `Contribution` of the stage stores. No option. See "An equation stored in parts" below |
| `Field[component]`, `Field[component, nodes]` | A node: the loads of one component of a field, of its derivatives and of its dissipation, for a backend that states `"Field"`. See CarpetXGPUBlocks above |
| `OrderedStages[stages, order]` | The stages a script keeps by name, a list of rules, in the order it states, a list of names: an element of a program. Stops unless the order names every stage once, and at two stages of one name |
| `StageTable[backend, program]` | The stage table of a program, read from its stages: the association `Stages` of `SetEQN` takes. Option: `Dropped`. See "An equation stored in parts" below |

- The program is a list of strings, nodes and lists of these, nested to any depth. Anything that returns nodes may build it: `Table`, `If`, a function of your own. `Do` returns nothing, so a loop over nodes is a `Table`.
- An element of the program may also be a stage of the kernel, `name -> nodes`: a string, and a list of strings, nodes and lists of these, which stand where the stage stands. A script that keeps its stages by name, as a list of rules, and their order as a list hands over `OrderedStages[stages, order]`, the stages in that order. It stops with `OrderedStages::EOrder` unless the order names every stage once, and the one message has each name that no stage has, each stage that is left out and each name that is there more than once. `KeyTake[stages, order]` returns such an order without those, so the program would generate without a stage. Two stages of one name in the list stop with `OrderedStages::EStageTwice`. An association of stages is not taken, by `OrderedStages` or as an element of a program: it keeps one block per name, so of two stages of one name it would have the later, nothing would say the other is gone, and the program would generate without its nodes. `OrderedStages` stops at one with `OrderedStages::EArguments`, and in a program it is no node, which `Generate::ENode` reports. A script that takes some of its stages on purpose hands over their rules. A stage holds no stage, and two stages of one name stop the run with `Generate::EStageTwice`.
- A node takes a head, or a list of heads, where it takes a varlist: `Store[invgamt, "Temp"]`, `Load[{gamt, exKh, exAt}, "In"]`. A head names its bound variable, the statements are in the order the node names the heads in, and a list may mix heads with var specs. So a script names some of the variables of a list it bound and takes no part of the list by position, as `Take[EvolVarlist, {2}]` does: a variable added to the list or taken out of it moves no node that does not name it. A head that is not bound is reported with the position of its node.
- A node takes one component in place of a varlist, written in xAct's notation: `Store[dg[{3, -cart}, {0, -cart}, {1, -cart}], "Out"]`.
- `Generate` checks every node before anything is computed and reports every problem with the position of its node: a mode the backend lacks, a variable that is not bound, a storage the mode is not for, a missing relation, a `Store` without an equation, a `Contribution` at a stage its equation has no part at. The parts of the equations that are set in parts are checked with the nodes, and a problem of them names its component.
- Once the right-hand sides are evaluated, and before it places a load, `Generate` checks what the statements read: what a node of the program stores or loads is read after that node. A `Store` that reads a temporary, a derivative or a dissipation before the first node that stores or loads it stops the run, and so does one that reads a value at the point before the first `Load` of the script that reads that value, with no line of text but a blank one between the two, or the temporary an equation is summed in, or a variable that is summed in itself, before its last part. Nothing is written, and the message names both nodes, each with its stage where it stands in one. A variable has one message, of the first node that reads it too early:

  ```text
  Generate::ERead: Node 16, in the stage "W", reads invW, and node 27, in the stage "invW", stores it after that. What a node of the program stores or loads is read after the node, and a sum after its last part.
  ```

  A value that no node loads is held to nothing, since `Generate` loads it where it is first read, and neither is a name that no node of the program stores or loads: it may come from around the body. A line of text between a read of a value and its `Load` may close the scope of the read, as the end of a loop does, and the `Load` is then the one the next scope needs, so that read is held to nothing either: `Generate` loads the value before the read, and the script loads it again after the line.
- `KeptAcrossBarriers -> <|W -> {gamt, alpha}|>` states the variables whose value at the point the program keeps across the barriers of a variable, for a backend that marks a load with `Barrier`. It is compared once the right-hand sides are evaluated, since what a statement reads is known then, and a program that keeps anything else stops with `Generate::EKept`. `KeptAcrossBarriers -> Automatic` states nothing and compares nothing, for a kernel that is not timed yet: the file is written whatever the program keeps, and `Generate` prints what it keeps as the option, on one line, which is the line to state once the kernel is timed. See CarpetXGPUBlocks above.

### Equation Setting

| Function | When to Use |
|----------|-------------|
| `SetEQN[lhs, rhs]` | Default choice; validates RHS terms |
| `SetEQNDelayed[lhs, rhs]` | When RHS contains `If` statements |
| `SetEQN[{Stages -> table}, lhs, rhs]` | When the equation is stored in parts, one per stage of a kernel |
| `ContractionRule[lhs]` | The equation that is set for `lhs`, as a rule from its right-hand side to `lhs` |

Options: `SuffixName`, `CheckRHS` (SetEQN only), `Stages` (SetEQN only)

#### An equation stored in parts

A kernel that takes the derivatives of a field where it first reads them cannot keep them, so it adds each term of an equation to a sum at the first stage that has everything the term reads. The script writes each stage as a block of the program, a rule from its name to its nodes, and states the order of the stages once, as a list of names. `StageTable` reads from the blocks what `SetEQN` is told: the name of each stage, in the order of the program, and the heads of the tensors a statement can first read there.

```wolfram
stages = {
  "Theta" -> {Field[Theta[]], Contribution[dtTheta]},
  "invW"  -> {Store[invW[], "Temp"], Contribution[dtTheta]},
  "W"     -> {Field[W[]], Store[lapW[], "Temp"], Contribution[dtTheta]}
};
order = {"Theta", "invW", "W"};

program = {Load[dtEvolVarlist, "Out"], Load[EvolVarlist, "Pointer"], OrderedStages[stages, order]};

readable = StageTable["CarpetXGPUBlocks", program, Dropped -> {ddW}];
(* <|"Theta" -> {W, Theta, alpha, dTheta, dissTheta}, "invW" -> {invW}, "W" -> {dW, dissW, lapW}|> *)

SetEQN[{Stages -> readable}, dtTheta[],
  dissTheta[] + alpha[] dTheta[k] dTheta[-k] - alpha[] Theta[]^2 + alpha[] invW[] Theta[] + alpha[] W[] lapW[]];
```

The program is defined before the equations that are set in parts: its nodes are inert, so it needs only the bindings, and `StageTable` reads the backend and the bound variables and no equation. A head is at the block where the last of its components comes into scope, and the heads of a block are in the order of the program:

| Node | Brings into scope |
|------|-------------------|
| the first `Load` of a value at the point, one the backend marks with `LoadsValue` | the value |
| a `Load` of a temporary, which a `Field` node has for a derivative and for a dissipation, unless the backend marks it with `Declares` | the derivative, the dissipation |
| a `Store` of a temporary | the temporary |
| the last `Contribution` that names a head no bound variable declares `SumOf` of | that head, whole: it is summed in itself |
| none: a value that no node loads | the value, at the first stage, since `Generate` loads it where it is first read |

- A node outside a block counts for the next block, even an empty one. What comes into scope after the last block is in no stage.
- The table omits partially computed temporaries, grid outputs and the separate temporary used to accumulate a sum. A tensor needs all its independent components before a staged equation can read it.
- `Dropped -> {ddW}` names the heads that are in scope and that the kernel does not keep: each is contracted right after its stencils are taken. They are left out of the table, so an equation that still reads one stops where it is set. A head `Dropped` names that is at no stage stops the run with `StageTable::EDropped`, which is what a misspelt name gets.
- A head that no node brings into scope is the script's to add. A metric is a number at every stage: `AppendTo[readable[First[order]], euclid]`.
- The table follows `order`, and the parts follow the table: with the stages in another order, a term is at the first stage that now has everything it reads.
- A program without a stage stops with `StageTable::ENoStage`, and one with two stages of one name with `StageTable::EStageTwice`. What `Generate` reports for the program, an element that is no node or a variable that is not bound, brings nothing into scope here.
- `Stages` takes any association of this shape, so a table that is written by hand is taken as it is.

`SetEQN` expands the right-hand side and puts each term at the last of the stages of the tensors it reads, and a term that reads none at the first stage. The part of a stage is the sum of its terms, and the stages of the equation are those that have a term. The parts are kept apart from the equation that is set whole for the same head, which is left as it is. A second call for the same head and suffix name replaces the parts, and `SetEQNDelayed` takes no `Stages`.

A tensor that is in no stage stops the run where the equation is set, since the kernel has a value for it at no stage. That is also what a rewrite that matched nothing leaves behind:

```text
SetEQN::EStage: The equation of dtTheta reads ddW, which is in no stage of its stage table.
```

`ContractionRule` is for such a rewrite. A script names a contraction as a tensor of its own and sets its equation, `SetEQN[lapW[], euclid[k, l] ddW[-k, -l]]`, and `rhs /. ContractionRule[lapW[]]` puts `lapW[]` where another right-hand side has the contraction written out, on any index names. It stops if no equation is set for the head.

A `Contribution` node in a block stores one part, of every component of a variable or of one component, and names no stage and no mode. The stage is that of its block, and where it stands among the stages of the equation decides what the part is assigned to and how:

| The part is | A bound variable declares `SumOf -> head` | None does |
|-------------|--------------------------------------------|-----------|
| the first | the sum, with `"Begin"` | the variable, with `"Begin"` |
| between | the sum, with `"AddTo"` | the variable, with `"AddTo"` |
| the last | the variable, with `"Out"`: the part plus the sum | the variable, with `"AddTo"` |
| the only one | the variable, with `"Out"` | the variable, with `"Begin"` |

`"Begin"` declares what it assigns to, so it is for a temporary. A variable of a grid is summed in a temporary that declares `SumOf` of it: with none bound, its first part has no formatter and the run stops.

With `sumVarlist = TempTensors[{sumTheta[], SumOf -> dtTheta}]` bound, the `Contribution[dtTheta]` of each of the three blocks above writes:

```text
"Theta"    auto sumTheta = ...;
"invW"     sumTheta += ...;
"W"        dtTheta[ijk] = sumTheta + ...;
```

A block that is renamed changes no node in it. `Contribution[dtTheta, "invW"]` names its stage itself: it is the node of a program without blocks, and in a block it keeps the stage it names. `Contribution[dtTheta]` outside a block is no node.

The last part and the sum are one expression before it is simplified. The parts of different equations and of different components stand in any order among each other, which is the script's. Within one component `Generate` holds the program to the stages of the equation before anything is computed: every equation that is set in parts is stored, each part once and in the order of the stages. A part that is left out, stored twice or moved stops the run and writes nothing:

```text
Generate::EParts: The parts of dtTheta[] are at the stages "Theta", "invW", "W", and the program stores "Theta", "W".
```

`Contribution[All]` stores every part at the stage of its block that no other `Contribution` of the block stores. Which equations have a part at a stage follows the stage table, and the table the order of the stages, so a block with this node is moved without an edit:

```wolfram
stages = {
  "Theta" -> {Field[Theta[]], Contribution[All]},
  "invW"  -> {Store[invW[], "Temp"], Contribution[All]},
  "W"     -> {Field[W[]], Store[lapW[], "Temp"], Contribution[All]}
};
order = {"invW", "Theta", "W"};                   (* the one line a trial changes *)
```

- The parts are those of the equations in the order they were set, each with the suffix name it was set with, and of the components of each in the order of its variable.
- A block that names one component, `Contribution[dtexAt[{1, -cart}, {2, -cart}]]`, leaves the others to `Contribution[All]`, and a block that names a head leaves none of it. What a block names counts wherever it stands in the block.
- A stage where no part is left gets no statement and no message. A program in which no equation that is set in parts has a part at any stage with `Contribution[All]` stops with `Generate::EAll`: its nodes would store nothing, which is what an equation set without `Stages` leaves.
- It takes no option and stands in a stage: with an option, or outside a stage, it is no node. Two of them in one stage store each part twice, which stops with `Generate::EParts`.
- `StageTable` reads no equation, so a head that is summed in itself is in no stage where `Contribution[All]` stores its parts. An equation that reads such a head stops where it is set, and the stages then store its parts by name.

So a stage is written in one of two ways, and a script may mix them:

| | Exploring | Pinned |
|---|-----------|--------|
| The parts | `Contribution[All]` | `Contribution[head]`, in the order that was timed |
| The loads of values at the point | none: `Generate` places them | `Load` nodes where a place or a reload was timed |
| What is kept across the barriers | `KeptAcrossBarriers -> Automatic`: printed | the table of the kernel that was timed |
| A stage moved | generates, or stops at a read before its store | stops unless its parts and loads still fit |

A trial is an edit of `order`: the stage table, the parts and the loads follow it, and the run prints what that order keeps. `testOrderB.wl`, with `invW` first, prints:

```text
KeptAcrossBarriers -> <|W -> {W, Theta, alpha}|>
```

An order in which a stage stands before what it reads stops with `Generate::ERead`, which names the two stages. `failOrder.wl` is the same script with `W` first, whose `lapWinvW` reads the `invW` of a later stage: its message is the one under Code Generation above. An order that does not name every stage once stops where the program is built: `failOrderName.wl` misspells the stage that stores `dtW`, which no other stage reads, and stops with `OrderedStages::EOrder`, which names the misspelt name and the stage that is left out, where `KeyTake` would write a file that never stores `dtW`.

For the order that wins, the script names the parts and the loads whose place was timed and states that line in the place of `Automatic`. The order of the statements is then the script's: `Contribution[All]` has the equations in the order they were set, which need not be the order that was timed.

`test/regression/CarpetXGPUBlocks/testBlocks.wl` is a complete example of pinned stages, and `testOrderA.wl` and `testOrderB.wl` beside it are one exploring script in two orders: they differ in `order` alone, and `failOrder.wl` is its third order, which stops. `failOrderName.wl` is the script with an `order` that does not name every stage once.

### Configuration

Settings are setters at the top of the script. Those that shape a C name, `SetGridPointIndex` and `SetTilePointIndex`, come before the first binding. The ones a script usually sets:

| Setter | Default | Sets |
|--------|---------|------|
| `SetGridPointIndex[string]` | `""` | The index appended to a grid variable's C name |
| `SetTilePointIndex[string]` | `""` | The index appended to a tile variable's C name |
| `SetTempVariableType[string]` | `"double"` | The C type of a temporary variable |
| `SetProject[string]` | `"TEST"` | The project name, for a backend that prints it |
| `SetPrintDate[bool]` | `True` | Whether the date is printed in the header of the output file |
| `SetHeaderGuard[bool]` | `True` | Whether the output file is wrapped in a header guard |
| `SetSimplifyEquation[bool]` | `True` | Whether a right-hand side is simplified before it is written |
| `SetRealCoefficients[bool]` | `False` | Whether a rational coefficient of a right-hand side is written as its machine real: `0.3333333333333333*x` in place of `x/3.` |
| `SetLetterIndices[bool]` | `False` | Whether a component is named by letters (`t`, `x`, `y`, `z`) in place of numbers |
| `SetVerbose[bool]` | `False` | Whether progress messages are printed |

## Porting a script

Scripts written before `Generate` held their output program in `SetMainPrint` and wrote it when their last line imported a backend file. Those names were removed. A script that still calls one stops at the call with a message that points here, writes no file, and makes `Generato` exit non-zero.

### The tail of the script

`SetOutputFile`, `SetMainPrint` and the `Import` of the backend file become one `Generate` call. The body of `SetMainPrint` becomes a list: statements separated by `;` become elements separated by `,`.

Before:

```wolfram
DerivVarlist = GridTensors[{dphi[-i], PrintAs -> "dphi"}];

SetOutputFile[FileNameJoin[{Directory[], "testDerivs.hxx"}]];

SetMainPrint[
  pr[];
  PrintInitializations[{Mode -> "MainIn"}, EvolVarlist];
  pr[];
  PrintInitializations[{Mode -> "Derivs", TensorType -> "Vect", DerivsOrder -> 1, DerivsAccuracy -> 4}, DerivVarlist];
  pr[];
  PrintEquations[{Mode -> "Temp"}, TempVarlist];
];

Import[FileNameJoin[{Environment["GENERATO"], "codes/CarpetXGPU.wl"}]];
```

After:

```wolfram
DerivVarlist = TempTensors[{dphi[-i], DerivativeOf -> phi, PrintAs -> "dphi"}];

Generate["CarpetXGPU", "testDerivs.hxx", {
  "",
  Load[EvolVarlist, "In"],
  "",
  Load[DerivVarlist, "Derivs"],
  "",
  Store[TempVarlist, "Temp"]
}];
```

### What each call becomes

| Before | After |
|--------|-------|
| `SetOutputFile[file]`, `SetMainPrint[body]`, `Import[".../codes/Backend.wl"]` | `Generate["Backend", file, {program}]` |
| `pr["text"]`, `pr[]` | `"text"`, `""` |
| `PrintInitializations[{Mode -> "MainIn"}, v]` | `Load[v, "In"]` |
| `PrintInitializations[{Mode -> "MainOut"}, v]` | `Load[v, "Out"]` |
| `PrintInitializations[{Mode -> "MainIn", StorageType -> "Tile"}, v]` | `Load[v, "In"]`, with `v` bound by `TileTensors` |
| `PrintInitializations[{Mode -> "Derivs", TensorType -> "Vect", DerivsOrder -> 1, DerivsAccuracy -> 4}, v]` | `Load[v, "Derivs"]`, with `v` bound by `TempTensors` and declaring `DerivativeOf` |
| `PrintInitializations[{Mode -> "Derivs", StorageType -> "Tile", TensorType -> "Vect"}, v]` | `Load[v, "In"]`, with `v` bound by `TileTensors` and declaring `DerivativeOf` |
| `PrintInitializations[{Mode -> "MoreInOut"}, v]` | `Load[v, "MoreInOut"]` |
| `PrintInitializations[{Mode -> "Temp"}, v]` | `Load[v, "Temp"]`, with `v` bound by `TempTensors` |
| `PrintEquations[{Mode -> "Temp"}, v]` | `Store[v, "Temp"]` |
| `PrintEquations[{Mode -> "MainOut"}, v]` | `Store[v, "Out"]` |
| `PrintEquations[{Mode -> "AddToMainOut"}, v]` | `Store[v, "AddTo"]` |
| `PrintEquations[{Mode -> "MainOut", SuffixName -> "Msqr", ChartName -> cart}, v]` | `Store[v, "Out", SuffixName -> "Msqr", ChartName -> cart]` |
| `WithMode[{"EquationsMode" -> "MainOut"}, PrintComponentEquation[chart, comp, rules]]` | `Store[comp, "Out", ChartName -> chart, ExtraReplaceRules -> rules]` |
| `Do[...print calls..., {k, 3}]` | `Table[...nodes..., {k, 3}]` |

### What a step no longer states

- **Storage comes from the binding.** No node takes `StorageType`. A formatter is looked up under the storage the variable was bound with, so bind each variable as what it is in the generated code: `GridTensors` for a grid function, `TileTensors` for a tile, `TempTensors` for a local. A derivative computed inline with `"Derivs"` is a local, so it is bound with `TempTensors`; a derivative read from a tile is bound with `TileTensors` and loaded with `"In"`.
- **A derivative declares what it differentiates.** No node takes `TensorType`, `DerivsOrder` or `DerivsAccuracy`. Add `DerivativeOf -> v` to the var spec of a spatial derivative and `TimeDerivativeOf -> v` to that of a time derivative. The order is the difference in rank, and the index layout follows from the components of `v`. Nothing is read from a name any more, so the `d` and `dt` prefixes carry no meaning.
- **A relation is required where a backend reads it.** CarpetXGPU's `"Derivs"` load reads `DerivativeOf`, and Nmesh's `"Out"` load reads `TimeDerivativeOf`. A variable that does not declare it fails the check with the rule to add.
- **The suffix is an option.** A `SetSuffixName` call around a print call becomes `SuffixName -> suffix` on the `Store` node. `SetEQN` is unchanged.
- **Modes are not set around a step.** `WithMode` is gone: the mode is the second argument of the node.
- **A module declares and names no storage.** A shared file that called `GridTensors` or `TempTensors` becomes `Vars = DefTensors[...]`, and each script binds the list it returned: `Varlist = GridTensors[Vars]`.

### What a failure looks like

`Generate` checks the whole program before the slow part starts, so one run reports every problem:

```text
Generate::EMode: Node 4: backend "CarpetXGPU" has no Load mode "MoreInOut". It accepts "In", "Out", "Pointer", "Derivs", "Temp".
Generate::EProblems: 1 problem in the program, nothing was generated.
```

A file that an earlier run generated is removed before the script starts, when it is named after the script (`script.wl` writes `script.hxx`, `.cxx`, `.c` or `.h`), so a failed run leaves no stale output behind. Given several scripts, `Generato` runs every one, then exits non-zero if any failed and names the ones that did.

## Tips

- **Variable naming**: Use lowercase to avoid conflicts with built-ins like `Pi`
- **Debugging**: Use `UndefinedParts[rhs]` to list the terms of a right-hand side that are not defined, and `RHSOf[head][indices]` to read the right-hand side an equation was set with
- **Conditional code**: Use the `SuffixName` option to set several equations for one variable, and put each `Store` between the strings of a C branch
- **Checking a generated file**: `Generato --check script.wl ...` runs each script and writes nothing. The file a script would write is compared with the file that is there: one that is what its script generates gets the line `file  same`, and one that differs or is missing gets a message that names the first line that differs. The exit status is non-zero if any file differs or any script fails. Run it where the scripts are, as `Generato` is run.

```text
$ cd Z4cowGPU/wolfram && Generato --check *.wl
Z4cowGPU_applydiss.hxx  same
Emit::EDiffers: Z4cowGPU_set_rhs_blocks.hxx is not what its script generates: line 203 differs. Nothing was written.
...
Generato: 1 of 12 scripts failed the check.
  failed: Z4cowGPU_set_rhs_blocks.wl
```

## Running Tests

```bash
wolframscript -script test/AllTests.wl              # All tests
wolframscript -script test/AllTests.wl --verbose    # Show progress
wolframscript -script test/AllTests.wl --unit-only  # Unit tests only
wolframscript -script test/AllTests.wl --generate   # Update golden files
```

**Environment options:**
- `QUIET=1` - Suppress xAct banners and processing messages

### Test Structure

```
test/
├── AllTests.wl           # Test runner
├── test_cases.txt        # Regression cases
├── unit/                 # Unit tests (one per module)
└── regression/           # Backend integration tests
    ├── golden/           # Reference outputs, and the messages of the runs that must fail
    └── <Backend>/        # Test scripts
```

### Adding Tests

**Unit test** - Create `test/unit/MyTests.wl`:
```wolfram
AppendTo[$AllTests, VerificationTest[expr, expected, TestID -> "MyTest"]];
```

**Regression test**:
1. Create `test/regression/<Backend>/testname.wl`
2. Add to `test/test_cases.txt`: `Backend:testname:extension`
3. Run `--generate` to create golden file

**A run that must fail**:
1. Create `test/regression/<Backend>/failname.wl`
2. Add to `test/test_cases.txt`: `Backend:failname:extension:fails`
3. Write `test/regression/golden/<Backend>/failname.err.golden` by hand: the lines the run must print. `--generate` leaves it alone.
