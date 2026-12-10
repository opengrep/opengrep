---
name: bash-parser-upstream-sync
description: Port a new revision of mvdan/sh (package syntax) into opengrep's bash parser in languages/bash/parser. Use when updating the pinned upstream revision in languages/bash/parser/UPSTREAM, when porting an upstream fix or feature of mvdan/sh, or when checking how far the port is behind upstream.
---

# Porting a new revision of mvdan/sh

`languages/bash/parser` is a function-by-function port of the `syntax`
package of mvdan/sh, at the revision in `UPSTREAM`. Read
`languages/bash/parser/README.md` (Files, Translation rules, Strictness,
Lenient, Exceptions, Opengrep deviations) and `AGENTS.md` before starting.
An update ports the upstream diff function by function, so that the
correspondence of the README stays true.

## 1. Get both revisions

- The old revision is the `commit` of `UPSTREAM`; choose the new one
  (a release tag or a commit of the default branch) and record its date.
- Fetch both, for example with the Go module proxy, which needs no
  GitHub credentials:
  `GOPROXY=https://proxy.golang.org go mod download -json mvdan.cc/sh/v3@<commit>`
  (the `Dir` field of the output holds the sources), or a tarball from
  `https://codeload.github.com/mvdan/sh/tar.gz/<commit>`.
- Diff `syntax/` between the two revisions, the tests included:
  `diff -ru <old>/syntax <new>/syntax`. Changes to `filetests_test.go`
  and `parser_test.go` show changes of behaviour even when the parser's
  diff is small.

## 2. Classify each hunk

For each changed function, find its counterpart through the Files table of
the README and the naming rule (upstream name in snake case, in upstream
order within the module; a function moved by the module split, or split
between functions, has a row in the Opengrep deviations table).

| Upstream change | Where it goes |
|---|---|
| `lexer.go` | `Bash_lexer` |
| `parser.go` | `Bash_parser`, or `Bash_parser_state` / `Bash_parser_base` for the helpers listed in the Files table |
| `parser_arithm.go` | `Bash_parser_arithm` |
| `nodes.go` | `AST_bash`, `AST_bash_loc`; then `languages/bash/generic/Bash_to_generic.ml` and its mapping table |
| `tokens.go`, `token_string.go` | `Bash_token` |
| `braces.go` | `Bash_braces` |
| a test table | unit tests (step 4) |
| other files of `syntax/` (printer, simplify, walk, typedjson) | nothing, unless the parser uses them |

Classify each hunk as one of:
- a change of a ported function: port it in place, keeping upstream's
  structure, order and names;
- a new function: add it at its upstream position;
- a change that a `Lenient` alternative (`f_lenient`) or a deviation row
  depends on: port it in `f`, then decide whether `f_lenient` or the row
  must change, and say why in the commit message;
- a fix of a defect that the port works around: remove the workaround and
  its Exceptions entry in the README when upstream now reads as bash does.
  If a local list of upstream defects is kept, update it.

## 3. Port

- Follow the Translation rules of the README (state record, positions as
  byte offsets, `invalid_pos`, recursion where upstream loops).
- Keep `Lenient` and pattern code behind their conventions: ported
  functions hold upstream's code only.
- A change of `nodes.go` changes the tree: update `AST_bash`, the
  converter `Bash_to_generic` and the header table of its mapping, and the
  tests that build or print trees.
- Update `UPSTREAM` (commit and date) and, if upstream's licence file
  changed, `LICENSE.mvdan-sh`.
- Update the README rows that the change makes false; add a row for every
  new deviation.

## 4. Test

- Unit tests: a test with the `Upstream` strictness for each new or
  changed construct (`Unit_bash_parser.ml`), and with `Lenient` where its
  reading is involved (`Unit_bash_parser_lenient.ml`); new error texts in
  the error tests.
- Comparison with upstream, with an oracle (see below): regenerate its
  fixtures at the new revision and run the `Upstream` strictness on all of
  them: every fixture passes, apart from the documented line or column
  differences.
- `make bash-parser-test`, `make core`, `make core-test`.
- Corpus: run `Lenient` on a corpus of real scripts and compare with
  `bash -n` (and `bash -O extglob -n`): no file that bash accepts may get
  an error, and no file may crash or time out. Compare the trees with the
  previous revision of the port and explain every change.
- Linear time: the timing tests of `Unit_bash_parser_recovery.ml` pass;
  add one for a new construct that nests or repeats.

### The oracle

The oracle and its fixtures are a local tool, outside the repository:
neither the repository nor its build and tests contain or require them.
Keep them in a directory of your own, copy them into a worktree only to
run the comparison, and remove them afterwards; never commit them. When
none is at hand, build one from this description.

- A Go program, in a module that requires `mvdan.cc/sh/v3` at the
  revision under test (`go mod edit -require=mvdan.cc/sh/v3@<commit>`),
  which parses each file it receives with `syntax.NewParser` in the bash
  variant (`syntax.Variant(syntax.LangBash)` and
  `syntax.KeepComments(false)`), and prints
  for each file a JSON object: `{"ok": T}`, where `T` is the tree that
  `syntax/typedjson` encodes, or `{"error": E, "offset": N}`, the text of
  the parse error and its byte offset.
- The fixtures: the bash inputs of upstream's test tables (`fileTests` of
  `filetests_test.go` and the error tables of `parser_test.go`), which are
  unexported, so that a test file added to a copy of the `syntax` package
  of the module cache writes them out (input, table, index, and the
  expectation of upstream for bash). Each input becomes `NNNN.sh` with the
  output of the Go program as `NNNN.json`.
- The OCaml side: a decoder of the typed JSON into `AST_bash` positions
  and nodes, and an executable that parses each `NNNN.sh` with
  `Bash_parser` and `Upstream` strictness and compares its tree, or its
  error text and offset, with `NNNN.json`, printing each difference.

## 5. Commit

One commit per coherent upstream change, each building on its own, with
the message conventions of `AGENTS.md` (`bash: <what the code does now>`).
The revision is recorded in `UPSTREAM`; commit messages describe the code,
not the upstream history.
