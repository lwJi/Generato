# Design rules

Generato is arranged so that AI coding agents and humans can work in it safely and efficiently. Agents copy existing patterns and take the shortest path to a working change, so the code makes that path the correct one.

- Data: a design is its records and who writes and reads them. A fact about a variable is stated once, by the stage that first knows it, and kept in its record. Later stages read its fields. A name is read for meaning only where a variable is declared, and nothing after that takes one apart.
- Architecture: the layout says where new code goes, and a file reads only what its place allows. Physics goes in `module/`, which names no storage, backend or output. What one backend writes goes in its table in `codes/`, and a backend that extends it inherits it from there. `src/` is the pipeline they plug into, and holds what any other two backends share.
- Boundaries: a backend is one registered value, and the script selects it by name. What a backend accepts is what its table holds, and `src/` asks the table: it names no backend and never branches on which one is running.
- State: a piece of state has one file that owns it, and only that file writes it. What the user set, what a step does and what is known of a variable are kept apart: in the configuration, on a node and in a record, and none is stored in another.
- Failure: a run that cannot produce correct code writes none. The text is whole before the one write, and a failure is raised one way: a message, then a throw that only the driver catches and turns into a non-zero exit.
- Golden: the text a backend writes is pinned by a golden file that a test compares, so a change of output is a diff of that file. What a script can call is named by a test that runs, or it is deleted.
