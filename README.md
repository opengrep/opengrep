<br />
<p align="center">
  <a href="https://opengrep.dev/">
    <picture>
      <source media="(prefers-color-scheme: light)" srcset="images/opengrep-logo-light.svg">
      <source media="(prefers-color-scheme: dark)" srcset="images/opengrep-logo-dark.svg">
      <img src="https://raw.githubusercontent.com/opengrep/opengrep/main/images/opengrep-logo-light.svg" width="40%" alt="Opengrep logo"/>
    </picture>
  </a>
</p>
<br />

Welcome to Opengrep! Opengrep is the most advanced open-source Static Application Security Testing (SAST) engine.

Opengrep is backed by a consortium of AppSec organisations, including: [Aikido](https://www.aikido.dev/), [Amplify](https://amplify.security/), [Endor Labs](https://www.endorlabs.com/), [Kodem](https://www.kodemsecurity.com/), and [Orca Security](https://orca.security/).

More information: [opengrep.dev](https://opengrep.dev/)

<p align="center">
  <img src="images/opengrep-interfile-screenshot.png" width="100%" alt="Opengrep scan output: a command injection traced from src/server.js through a function in src/utils.js"/>
</p>

## About

- Support for 30+ languages
- Semantic and type-aware matching
- Cross-function and cross-file taint tracking
- Advanced dataflow analysis: higher-order functions, field sensitivity, and more
- Superior performance: multicore parallelism with OCaml 5
- Self-contained, Cosign-signed binaries for Linux, macOS, and Windows
- Output formats: SARIF, JSON, and more
- Fine-grained memory and time limits
- Compatible with Semgrep rules

**Supported Languages:** Apex · Bash · C · C++ · C# · Clojure · Crystal · Dart · Dockerfile · Elixir · Go · HTML · Java · JavaScript · JSON · Jsonnet · JSX · Julia · Kotlin · Lisp · Lua · OCaml · PHP · Python · R · Ruby · Rust · Scala · Scheme · Solidity · Swift · Terraform · TSX · TypeScript · Visual Basic · XML · YAML · Generic (ERB, Jinja, etc.)

## Installation

### Quick install (recommended)

#### Linux / macOS

```bash
curl -fsSL https://raw.githubusercontent.com/opengrep/opengrep/main/install.sh | bash
```

Or if you've cloned the repo:

```bash
./install.sh
```

#### Windows (PowerShell)

```powershell
irm https://raw.githubusercontent.com/opengrep/opengrep/main/install.ps1 | iex
```

Or with a specific version:

```powershell
& ([scriptblock]::Create((irm https://raw.githubusercontent.com/opengrep/opengrep/main/install.ps1))) -Version v1.16.0
```

### Manual install

Binaries are available on the [releases page](https://github.com/opengrep/opengrep/releases).

On Windows, the package holds `opengrep.exe` and the DLLs it needs; keep them
together in the directory you install them to.

## For Agents

- [Skill](https://github.com/opengrep/skills/blob/main/skills/opengrep/SKILL.md) - install, write rules, run scans (`npx skills add opengrep/skills`)

## Documentation

- [Wiki](https://github.com/opengrep/opengrep/wiki) - tutorials and language guides
- [Intrafile Tainting Tutorial](https://github.com/opengrep/opengrep/wiki/Intrafile-tainting-tutorial)
- [Higher-Order Functions Tutorial](https://github.com/opengrep/opengrep/wiki/Higher-order-functions-tutorial)

## Call graphs

`opengrep show dump-interfile-graph <LANG> <PROJECT_ROOT>` builds the call
graph of a project, and `opengrep show dump-intrafile-graph [<LANG>] <FILE>`
the call graph of a file. With `--format`, they export it in a standard graph
format: `dot`, `graphml`, `networkx` (node-link JSON) or `csv`.
`--output PATH` writes it to a file (a directory for `csv`, which writes
`nodes.csv` and `edges.csv`) instead of the standard output.
`dump-interfile-graph` indexes only the files under `--include PATH`, and
none under `--exclude PATH`, both paths under the project root and
repeatable.

```
opengrep show dump-interfile-graph python . --format graphml --output callgraph.graphml
opengrep show dump-interfile-graph php . --exclude vendor --exclude tests --format csv --output out/
```

Each function is a node, with its name and the file, line, column and byte
offset of its definition; each call is a `call` edge from caller to callee,
with its call site, and a `dispatch` edge goes from a method to an
implementation of it. The interfile export also
carries the structure of the project: modules and classes; `contains` edges
from each module, class or function to the definitions directly inside it;
`inherits` edges to the direct parents of a class and
`superclass_constraint` edges from a Dart mixin to the classes of its `on`
clause; `imports` edges to the module, class or function an import binds,
through the re-exports of the project, or to an `external` node; and the
calls the graph does not resolve, each from its innermost caller. A file
parsed in part is exported with a warning. See
[the interfile documentation](docs/interfile/05-cli-and-tools.md) for the
formats and the tools that read them.

## Additional file extensions

`opengrep scan --lang-ext LANG:.ext[,.ext...]` treats files with the given
extensions as LANG targets, on top of the extensions LANG has by default. Use
it for files a framework gives its own suffix, such as Drupal's `.module` and
`.inc` files, which hold PHP:

```
opengrep scan --config rules --lang-ext php:.module,.inc .
```

The option is repeatable, and LANG must be a language tag opengrep supports.
A rule's `languages:` tag decides which files the rule runs on, so LANG has
to be the tag the rules use: `--lang-ext python3:.pyw` adds `.pyw` for rules
written against `python3`, `--lang-ext python:.pyw` for rules written against
`python`.

## Community

- [X / Twitter](https://x.com/opengrep)
- [Reddit](https://www.reddit.com/r/opengrep)
- [opengrep.dev](https://opengrep.dev/) - more information

## More

- [Contributing](CONTRIBUTING.md)
- [Build instructions for developers](INSTALL.md)
- [License (LGPL-2.1)](LICENSE)

---

_Opengrep is a fork of Semgrep v1.100.0, created by Semgrep Inc. Opengrep is not affiliated with or endorsed by Semgrep Inc._
