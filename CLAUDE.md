# Generato

Wolfram Language code generator that produces C/C++ from symbolic tensor expressions using xAct.

## Running

```bash
export GENERATO="/path/to/repo"
Generato test.wl                    # Single file
Generato file1.wl file2.wl          # Multiple files
```

## Design rules

Before adding code, read `agent_docs/design-rules.md`, the rules the code is being arranged to.

## Architecture

A script builds a value: setters, declarations, bindings, equations and one `Generate[backend, file, program]` call. Four stages turn it into a file: declare, bind, lower, render.

### Files

declare is `Variable.wl`, bind `Component.wl`, lower `Program.wl` and render `Backend.wl` with the tables of `codes/`; `Emit.wl` is the one write, and `Driver.wl` is what the `Generato` wrapper runs. `agent_docs/generato-internals.md` draws what each file reads and says what each owns: read it before adding code to `src/` or `codes/`.

A file of `src/` reads only the files its `BeginPackage` names. `Driver.wl` and `Generato.wl` have none: they read the files they load and the files whose context they name. `codes/` and `module/` read only the files of their rows of `$Reads` in `tool/Internals.wl`. `test/unit/InternalsTests.wl` refuses a name without an arrow, an arrow nothing is named along, and a doc that is not what `wolframscript -script tool/Internals.wl --write` writes.

### Key Patterns
- **State**: `$CurrentContext` holds user configuration only, and a key is written by its setter. A variable's facts are its record in Variable.wl; the mode of a step is an argument of its node
- **Stages**: declare → bind → lower → render; a formatter reads the statement it is handed and nothing else
- **Errors**: Raise with `Stop[symbol::tag, args...]`. Only Driver.wl catches a failed run and exits
- **Equations**: Use `SetEQN` normally; use `SetEQNDelayed` when RHS contains `If` statements

## Tests

```bash
wolframscript -script test/AllTests.wl              # All tests
wolframscript -script test/AllTests.wl --unit-only  # Unit tests only
wolframscript -script tool/Internals.wl             # Check what each file reads and the internals doc
wolframscript -script tool/Internals.wl --write     # Rewrite agent_docs/generato-internals.md
```

## Tips

Shell escaping with backticks causes errors. Use pipe instead:
```bash
echo 'Needs["Generato`"]; Print["success"]' | wolframscript
```
