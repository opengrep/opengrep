# 5. CLI surface and debugging tools

Everything in this document is user-facing.  If you're integrating
opengrep into a CI pipeline or debugging a missing finding, this is
what you have to work with.

## Running an interfile scan

The minimum invocation:

```
opengrep scan --enable-interfile <rules> <target>
```

with rules that carry `options.taint_interfile: true`.

That's it.  No external indexer.  opengrep groups the scan's
targets by the `project_root` carried on each target (set during
target discovery; targets without a discovered root fall back to
`cwd`), builds one interfile call graph per `(language,
project_root)` group in-process via projidx, and runs the analysis.
The standalone `opengrep-interfile-graph` tool takes `--project-root
DIR` explicitly.

The CLI flag and the per-rule option combine by **AND**: a taint rule
runs interfile only when `--enable-interfile` is given *and* the rule
carries `options.taint_interfile: true`.  A rule without the option is
never interfile.  Without the flag, a rule with the option runs as if
the option were absent: per target, and without the intrafile
cross-function analysis that the option implies (unless
`--taint-intrafile` or `options.taint_intrafile: true` turns it on).
`scan` and `ci` then print one warning that lists such rules that have a
target, at most five of them (all under `--verbose`), before the scan
starts; `test` and `scan --test` print it before their report.
`--disable-intrafile` disables interfile too.
`opengrep test` and `opengrep scan --test` take `--enable-interfile`,
`--interfile-depth` and `--disable-intrafile` as well, `opengrep --core`
takes `-enable_interfile`, `-interfile_depth` and `-disable_intrafile`.
The language server does not run interfile: its targets carry no project
root to build the call graph from, so a rule with the option runs there as
if the option were absent.
`--interfile-depth` takes precedence over a rule's own
`taint_interfile_depth`; without the flag, a rule's
`taint_interfile_depth` applies, and a rule without one takes the
default.

`options.interfile: true` is an alias for
`options.taint_interfile: true`; a rule that sets both is rejected as
an invalid rule.

Under `--enable-interfile`, an interfile rule implies `--taint-intrafile`
for that rule because interfile builds on the intrafile per-function
dataflow.

### Finding deduplication

The taint source is part of a finding's dedup key **only when the
rule is interfile** (flag and per-rule option, per the AND above).  The
practical effect:

- **Interfile:** two findings at the same sink reached from different
  sources are kept as distinct findings.
- **Intrafile:** findings at the same sink collapse to one regardless
  of source.

So the same rule and target can report more findings under
`--enable-interfile` than without it: that is the dedup key widening,
not new dataflow.  (`core_unique_key` in
`src/reporting/Core_json_output.ml`.)

### `--interfile-depth N` (default: the rule's `taint_interfile_depth`, or 3)

Bounds the BFS that computes the relevant subgraph (see [§ 3](03-dispatch.md)
"Phase E").  Higher values include longer call chains; runtime grows
with the chain depth.  The flag overrides the `taint_interfile_depth`
option of every rule.

A negative value removes the bound: `--interfile-depth=-1`.

### `--taint-intrafile`

Independent flag.  Enables the intrafile cross-function analysis for
every taint rule, without enabling interfile.  Under
`--enable-interfile` an interfile rule does not need it.

## The interfile call graph as a standalone product

The same call graph that the taint engine consumes is available
through one diagnostic tool, `opengrep-interfile-graph`, with
subcommands covering both the raw index and the engine's view of it:

```
$ bin/opengrep-interfile-graph index      -r /path/to/repo -l go --dump-edges > edges.tsv
$ bin/opengrep-interfile-graph full-graph -r /path/to/repo -l go
$ bin/opengrep-interfile-graph lookup -r /path/to/repo -l go -p "Authenticate"
$ bin/opengrep-interfile-graph edges  -r /path/to/repo -l go -p "Service.Get"
$ bin/opengrep-interfile-graph relevant-graph --rules my-rule.yaml /path/to/code
$ bin/opengrep-interfile-graph topo-order   --rules my-rule.yaml /path/to/code --signatures
```

- `index` — build the raw project index for one language and dump
  it.  This shows the graph *as projidx builds it* (paths may be
  relative to the project root), before the engine absolutifies it.
  Options:
  - `--dump-edges` — TSV of every edge in the call graph
    (source, destination, call site, kind).
  - `--dump-all` — TSV of every entry (function/method/class).
  - `--sample N` — print the first N entries for quick inspection
    (default 10).
  - `--list-files` — print the files that would be indexed, then exit.
  - `--include <glob>` / `--exclude <glob>` — filter the file set
    (repeatable).
- `full-graph` — vertex/edge/file counts and (with `-v`) a
  file-by-file breakdown plus a TSV edge dump to stderr, in the same
  format as `index --dump-edges`.  This shows the graph *as the
  engine consumes it* (absolute paths).
- `dump-interfile-ast -l LANG FILE [-r DIR]` — dump a file's generic
  AST after call-graph callee resolution, so each callee's
  `id_resolved` shows the resolved definition.  With `-r` the projidx
  pipeline resolves callees across files; without it resolution is
  single-file.
- `lookup -p PATTERN` — find vertices whose name matches the regex,
  optionally with their callers/callees (`-v`).
- `edges -p PATTERN [--kind call|dispatch]` — show callers and
  callees of matching vertices, optionally filtered by edge kind.
- `relevant-graph --rules R TARGET...` — compute the per-rule
  relevant subgraph as the taint engine would (§ 3), and report
  vertices/edges/files for each rule.
- `topo-order --rules R TARGET... [--signatures] [--json]` — emit
  the topological order each rule would walk; with `--signatures`
  also run the signature-extraction fold and show the final signature
  for each function.

`relevant-graph` and `topo-order` take only the taint rules that carry
`options.taint_interfile: true`, as a scan under `--enable-interfile`
does.

This is the right tool when a taint finding is missing and you
suspect the call graph or the relevant subgraph.

### `opengrep show dump-interfile-graph`

Quick textual dump of the graph for one language under one project
root, embedded in the main `opengrep show` namespace.  Prints the
vertex/edge counts, then every vertex, then every edge as
`callee <- caller @ call_site, kind`, all on stdout (contrast
`opengrep-interfile-graph full-graph -v`, which prints per-file
vertex counts on stdout and a TSV edge dump on stderr).  Used by
tests and quick interactive checks.

```
$ opengrep show dump-interfile-graph go /path/to/repo
```

### Exporting the call graph: `--format` and `--output`

`opengrep show dump-interfile-graph` and `opengrep show
dump-intrafile-graph` export the call graph in a standard graph format
with `--format`, to the standard output or to the file given with
`--output` (or `-o`).  `dump-interfile-graph` takes `--include PATH`
and `--exclude PATH`, relative to the project root or absolute, and
repeatable, as `opengrep-interfile-graph index` does; a path outside the
project root is refused.  Only the files under an
`--include`, and none under an `--exclude`, are indexed.  The project
index applies no default ignore patterns, so vendored code and tests
are part of the graph unless they are excluded.

| `--format` | Format | Read by |
|---|---|---|
| `dot` | Graphviz DOT | Graphviz, most graph tools |
| `graphml` | GraphML | NetworkX, igraph, yEd, Gephi, Cytoscape |
| `networkx` | NetworkX node-link JSON | `networkx.node_link_graph` |
| `csv` | `nodes.csv` and `edges.csv` in the existing directory given with `--output` | pandas, Neo4j, spreadsheets |

A single-file export is written to the `--output` path as `scan
--output` writes its file: a new file has the mode the umask gives it,
and a path that is a symbolic link or has other hard links is refused,
not written through.  The csv tables are written to new files in the
output directory, which then replace `nodes.csv` and `edges.csv`, so a
failed export leaves the previous pair.  An output directory may be
reached through a symbolic link.  Every format writes a byte that is not UTF-8, a
control character (C0, DEL, C1) or the noncharacter U+FFFE or U+FFFF of
a name or a path as U+FFFD.

Every format carries the same graph.  Each node has an identifier, a
`kind` and a `name` (DOT also writes the name as the `label` Graphviz
draws), and a definition has the `file`, `line`, `col` and `byte`
offset of its identifier.  `line` counts from 1; `col`, the byte offset
in the line, and `byte`, the byte offset in the file, count from 0:

- `function` and `method`: a vertex of the call graph, a function or,
  in `dump-intrafile-graph`, the `Class:` vertex the engine adds for a
  class;
- `class`, `interface`, `trait` or `object`: a class, by its qualified
  name;
- `module`: a file, by its module name, with its `file`;
- `external`: an imported module outside the project;
- `unresolved`: the callee text of a call that the graph does not
  resolve.

Each edge has a `kind`, and an edge with a site has the `file`, `line`,
`col` and `byte` offset of the site:

- `call`, from caller to callee, with the call as its site;
- `dispatch`, from a method to an implementation of it, with the
  identifier of the implementation as its site;
- `contains`, from the innermost definition that encloses a function, a
  lambda that is a vertex of the call graph, or a class to it: a class to
  its methods and nested classes, a function to the functions, lambdas
  and classes defined in its body, a
  Go type to the methods of its receiver, and a module to its top-level
  definitions and its `<top_level>` function;
- `inherits`, from a class to each of its direct parents as the index
  linearises them, to every class node of a parent's qualified name (a
  class reopened across files, a Rust type and its `impl` blocks): superclasses, mixins (Ruby `include`, `extend` and
  `prepend`, PHP `use`), in C# and Kotlin the implemented interfaces, in
  Rust the traits of `impl Trait for S`, and in Go the embedded
  interfaces;
- `superclass_constraint`, from a Dart mixin to each class of its `on`
  clause, which the mixin requires of a class it is applied to and does
  not inherit from;
- `imports`, from a module to what it imports. The export resolves the
  target itself, in an order that differs from the one the index uses to
  resolve a call: through the re-exports of the project (`from pkg
  import X`, where `pkg/__init__.py` does `from .mod import X`, goes to
  the class `pkg.mod.X`) to the class or the function of that name, else to
  the module of that name (Python `from package import submodule`), else
  to the module that defines a name that is no node, such as a constant;
  an import that resolves to nothing in the project goes to an
  `external` node (see the known limits below for the exceptions);
- `unresolved_call`, from a function to an `unresolved` node; a call in a
  nested function or a lambda has one such edge, from the innermost
  vertex that encloses it.  A language whose call graph has no vertex
  for an anonymous lambda (Python, for a lambda not bound to a name)
  attributes its calls to the function around it.

`dump-intrafile-graph` exports the functions and the calls only, every
function, method included, of kind `function`, with the path of the
file as given, normalised (`./a.py` is `a.py`);
`dump-interfile-graph` writes paths
relative to the project root.  The graph is a directed multigraph:
two calls from one function to another are two edges, each with its call
site; an edge the engine adds without a call in the source, such as the
one from a method to its class, has no site.  A call outside every
function belongs to the `<top_level>` function of its file.  Without
`--format`, `dump-interfile-graph` prints its text dump and
`dump-intrafile-graph` the `dot` export.

```
$ opengrep show dump-interfile-graph python /path/to/repo --format networkx --output graph.json
$ opengrep show dump-interfile-graph java /path/to/repo --format graphml --output graph.graphml
$ mkdir out && opengrep show dump-interfile-graph go /path/to/repo --format csv --output out/
$ opengrep show dump-intrafile-graph app.py --format dot | dot -Tsvg > app.svg
```

```python
import json, networkx as nx
graph = nx.node_link_graph(json.load(open("graph.json")), edges="links")
```

Known limits of the export:

- An interface that a Java, TypeScript or PHP class implements has
  `dispatch` edges but no `inherits` edge.
- A Ruby module is a node of kind `class`. A Rust struct and each of its
  `impl` blocks are class nodes with the same qualified name, and a Rust
  `mod` is a class node.
- Where the call graph walks nested functions with their enclosing
  function (JavaScript, Python and others), a call in a nested function
  that resolves only in the scope of an enclosing function has its `call`
  edge from that enclosing function, not from the innermost one.
- In a function body, a Ruby, Crystal or Scala call with a block is two
  `call` edges to the same callee, at two sites: one for the call with
  its block and one for the call inside it.  Outside every function it is
  one edge.
- A file parsed in part is exported without the code that failed to
  parse, with a warning.
- Only call expressions are checked for an unresolved call: a
  construction `new C(...)`, the construction of an anonymous class and a
  Python decorator call are never unresolved calls.  A call of the
  result of a call with one lambda as its argument, the form of a call
  with a trailing block or lambda (Ruby, Crystal, Scala, Kotlin), is
  recorded once, for the inner call, in every language.  A front end
  that encodes syntax as a call (Bash strings and expansions, PHP inline
  HTML) gives unresolved calls with that text, and an OCaml operator
  call without an edge is one.
- A call the call graph does not resolve is an unresolved call even when
  its target is in the project: Java `this(...)` and `super(...)`, and C#
  `base(...)`.  A call of a project class without an explicit constructor
  is neither an edge nor an unresolved call.
- The callee text is the text of its tokens without separators, and
  lacks a token the generic AST drops, such as the closing quote of a C#
  interpolated string.
- A method of a Go alias of an interface type (`type I = interface {
  M() }`) is a node of kind `function` with no interface node and no
  `contains` edge: the project index has a vertex for it but no entry for
  the alias.  A declared interface (`type I interface { M() }`) is an
  `interface` node that contains its methods.
- A function defined inside a Ruby `module` or an inline Rust `mod` is
  contained in the file's module node, not in the class node of that
  `module` or `mod`.
- An import goes to a class or a function of the project, else to a
  module, else to an `external` node, with these exceptions: a name
  re-exported with a star (`from .mod import *` in a package
  `__init__.py`) goes to the package module, while `inherits` reaches
  the class; a TypeScript or JavaScript name re-exported by a barrel
  file, and a default import, go to the module; a C# `using` of a
  project namespace, a PHP `use` of a missing name and a Ruby
  `require_relative` are `external`, since C# and PHP module nodes do not
  carry the namespace (a PHP module node has an empty name); and a
  JavaScript, TypeScript or Dart package import (`'fs'`, `dart:io`) has
  no `imports` edge.
- `--include` of a path with no file gives an empty graph without a
  warning.
- DOT escapes a backslash in the `label` only, where Graphviz reads
  escapes. In another attribute Graphviz keeps backslashes as written,
  except that one before a double quote escapes it, so a run of an odd
  number of backslashes before a double quote or at the end of a value
  is written, and reads back, with one more backslash.

## Configuration knobs you don't usually need

These exist for testing and rare production tuning (on
`opengrep-interfile-graph index`; `--ncores` is also accepted by
`relevant-graph` and `topo-order`):

- `--ncores N` (also `-j N`) — cap projidx parallelism.  Defaults to
  the CPU count.
- `--include <glob>` / `--exclude <glob>` — filter the file set.
  Both are purely additive filters on top of discovery, which runs
  with an empty semgrepignore set and no per-language default
  excludes (the only language-supplied excludes are TypeScript's
  tsconfig `exclude` arrays).
- `--pyrefly-toml <pyrefly.toml>` — read `project-includes` /
  `project-excludes` arrays from a pyrefly config file.  Useful when
  a project already maintains those for another tool.

[Next: § 6, the subtle correctness and performance situations the
code handles.](06-subtleties.md)
