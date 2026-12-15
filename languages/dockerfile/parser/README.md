# Dockerfile parser

This directory is the Dockerfile front end of opengrep: a parser that reads
a Dockerfile into instructions as `docker build` reads it, and the
construction of `AST_dockerfile` from them, whose shell commands the shell
parser of `languages/bash/parser` reads.

The parser follows the behaviour of the Dockerfile front end of BuildKit
release `dockerfile/1.29.0`, the parser that `docker build` uses. It was
implemented from a behavioural specification (SPEC.md) and from black-box
testing of that parser on chosen inputs, together with Docker's user
documentation, without access to BuildKit's source code.

## Modules

| Module | Contents |
|---|---|
| `Dockerfile_tree` | the instructions as `docker build` reads them, with the position of each part: `strictness`, `logical_line`, `word`, `flag`, `json_array`, `pair`, `here_document`, `arguments`, `instruction`, `error`, `result` |
| `Dockerfile_chars` | the classes of bytes and runes: Unicode whitespace, ASCII blanks, the bytes that end flags, the whitespace of directives, the lowercasing of keywords, the re-encoding of flags |
| `Dockerfile_lines` | the physical lines and their reading, which with `Upstream` stops at the first line that is too long |
| `Dockerfile_logical` | continuations, comment and empty lines, the logical lines, and the positions in the source of the bytes of a logical line |
| `Dockerfile_json` | the JSON form of the arguments |
| `Dockerfile_words` | flags, the list form, and the words of names and pairs |
| `Dockerfile_heredoc` | the words of an instruction line, the here-document markers and their names |
| `Dockerfile_parser` | directives, keywords, the arguments of each instruction, the bodies of the here-documents, and the errors |
| `Dockerfile_source` | the source text and the tokens of the parts of logical lines |
| `Dockerfile_strings` | the quoted parts, expansions and metavariables of the strings of arguments |
| `Dockerfile_shell` | the shell programs of the commands and of here-documents, the role of the here-documents of RUN, and the shell that SHELL selects |
| `Dockerfile_to_ast` | `AST_dockerfile` from the instructions |
| `Parse_dockerfile` | the entry points for targets and patterns, with `Lenient` strictness |
| `Unit_dockerfile_*` | the tests |

## The reading

A Dockerfile is read in this order.

1. Physical lines. A byte order mark at the start is removed. The input is
   split at each newline, and the carriage returns and newlines at the end
   of each line are removed. A line of more than 65535 bytes, counted from
   the start of the line (of the input on the first line) up to its newline,
   is an error with `Upstream`.
2. Directives. From the first line, each line that is `#`, Unicode
   whitespace, a name of ASCII letters and digits, `=` between whitespace,
   and a value is a directive when the name, without case, is `syntax`,
   `escape` or `check`. Recognition ends at the first other line. The value
   of `escape` is `\` or a backquote, and sets the escape character.
3. Comments and empty lines. A line whose first byte that is not Unicode
   whitespace is `#` is a comment, also inside a continuation; a line of
   whitespace is skipped, and inside a continuation adds a warning.
4. Logical lines. A line that ends with the escape character and spaces or
   tabs, where the byte before the escape character is not one, continues:
   the escape character and the blanks are removed and the next line, which
   keeps its leading whitespace, is appended.
5. Keyword and flags. The keyword ends at the first ASCII blank; it is
   compared with the keywords of the instructions in lowercase. Flags are the
   words that start with `--` at the start of the argument text, where
   quotes and the escape character are removed; `--` ends them.
6. Arguments, by instruction: the JSON form, the string form, the list
   form, names, pairs (ENV and LABEL), the type and the command of
   HEALTHCHECK, and the nested instruction of ONBUILD.
7. Here-documents. In ADD, COPY and RUN, and ONBUILD of one of them, not in
   the JSON form, the logical line is split into words as a shell splits it,
   with the backslash as escape character; the text of an expansion outside
   double quotes is split at its whitespace. A word of digits, `<<`, an
   optional `-`, whitespace and a rest without `<` is a marker, whose rest,
   with quotes removed and escapes applied, is the name. The bodies follow
   the logical line, each up to the line that is its name, after its leading
   tabs for `<<-`.

## Strictness

`Dockerfile_parser.parse` takes a `strictness`. With `Upstream`, the parser
reads exactly what `docker build` reads and returns its errors: the first
error ends the parse, and no instruction is returned, but for a line that
is too long, after which the instructions before it are returned. Its
results are compared with those of the reference parser; an error is an
`error_kind` with the parts of the source that the message of the
reference parser carries, and opengrep reports it with a message of its
own (`message_of_error_kind`). With `Lenient`,
which opengrep uses, the parser reads what `Upstream` reads in the same way,
except for the continuations below, and recovers from each error of
`Upstream`, which it reports at the range of the source that it concerns;
everything else in the file is returned.

### Lenient

- A line longer than 65535 bytes is read, without an error.
- A second directive of a name, and an `escape` directive whose value is
  not an escape character, are ignored: the escape character is the one
  before them. Recognition goes on after them. Each is an error at its line.
- A here-document without a terminator has a body that runs to the end of
  the input, and the here-documents after it are empty there. Each is an
  error at its marker.
- A file without instructions is an empty program, without an error.
- In a program, an instruction without here-documents whose next logical
  line, as `docker build` reads it, does not start with the keyword of an
  instruction (or of a `cross_build` instruction) continues on the lines up
  to the next instruction, without an error: after shell text (RUN, CMD,
  ENTRYPOINT, HEALTHCHECK CMD, and these after ONBUILD), all of them; after
  other instructions, those after a line that ends with two or more escape
  characters, which are left out. A continuation that would take a
  here-document marker is not read. `docker build` reads the escaped escape
  as text, ends the instruction, and rejects the next line.
- A valid JSON array with an element that is not a string is read in the
  other form of the instruction (string or list), with an error at the
  array.
- HEALTHCHECK with a type other than NONE and CMD and without a command,
  as `HEALTHCHECK $X`, is read with that type, without an error.
- In ENV and LABEL, a word without `=` among pairs is left out, and a key
  without a value leaves the instruction without pairs; each is an error at
  the word or the argument text, and the instruction is kept with the pairs
  that parse.
- A marker in the text of an expansion whose rest does not parse is not a
  marker, with an error at the marker; the other markers of the line are
  read.
- The text of a flag keeps the bytes of the source: `Upstream` re-encodes
  each byte as the UTF-8 encoding of the code point of its value, which
  `Lenient` does not, without an error.

`Dockerfile_to_ast` leaves out, with an error at the instruction, the
instructions that `docker build` rejects and that `AST_dockerfile` cannot
hold: a keyword that is not an instruction, FROM without one argument or
three of the form `image AS name`, ADD and COPY with fewer than two
arguments, SHELL not in the JSON form, ONBUILD without an instruction,
HEALTHCHECK with a type other than NONE and CMD and a command, or CMD
without a command, and ARG, EXPOSE, VOLUME, USER, WORKDIR, STOPSIGNAL and
MAINTAINER without arguments. A keyword that starts with `cross_build` is
an instruction whose argument is its text.

## The AST

- Each name of ARG is an `Arg` instruction of its own. ENV and LABEL with
  a true `--unset` flag, whose arguments are names, have no pairs.
- FROM splits its image at the `@` of the digest and at the last `:` that
  no `/` follows, outside expansions, as image references are read; the
  flags of FROM are a list.
- The strings of ENV, LABEL and ARG values hold their single-quoted and
  double-quoted parts and their expansions; the paths of ADD, COPY and
  VOLUME, the image of FROM, USER, WORKDIR and STOPSIGNAL hold their
  expansions. `${...}` is an expansion of its text.
- A flag `--NAME=VALUE` is a parameter; a flag without a value is a
  parameter with an empty value, and in ADD and COPY a boolean flag. The
  items of `--mount=` are `KEY=VALUE` pairs; an item without `=` has an
  empty value.
- In ADD and COPY, a word of a here-document marker is its template, and
  the other words of the marker, as `EOF` in `<< EOF`, are left out. The
  JSON form gives paths of the JSON strings.
- A command in the string form is a shell program, read by the shell parser
  when the shell is a POSIX shell (the default, or one that SHELL selects).
  For RUN with here-documents, the bodies are the input of the commands of
  the command line, but for a command line that is one here-document, whose
  body is the script of the shell, or of the interpreter of its `#!` line,
  which is not parsed.

## Positions

Every part has a position in the source: the keyword, each flag and the
name and value of a flag (from the offset in the logical line of each byte
of its text), each argument and word, the brackets and strings of JSON
arrays, the here-document markers, bodies and terminators. A logical line
is a sequence of segments of the source (`Bash_source.segment`), and the
continuations and the comment and empty lines between them are gaps: the
value of a part is its text in the logical line, without the gaps, and its
token covers the bytes of the source from its first byte to its last,
gaps included. A shell command is a `Bash_source.t` of the segments of its
text, followed for RUN by the text from the newline before each body
through its terminator, so that every token of the shell program has its
position in the Dockerfile.

## Patterns

With the pattern input kind (`AST_bash.Pattern`), the parser reads:

- `...` and `$X` alone on a line as instructions;
- `RUN ...`, `CMD ...` and the other commands as an ellipsis, and
  `$...ARGS` as an ellipsis metavariable;
- `...` and `$X` as elements of a JSON array;
- `...` as a pair of ENV and LABEL, a port of EXPOSE, a path of ADD, COPY
  and VOLUME, and before the type of HEALTHCHECK as any flags
  (`HEALTHCHECK ... CMD x`); `HEALTHCHECK ...` and `HEALTHCHECK $X` as any
  health check;
- `$X` in strings as a metavariable, and `${$X}` as the expansion of any
  variable; `$X` as the key of ENV, LABEL and ARG and as the value of
  MAINTAINER.

A pattern must parse without an error. `parse_docker_or_bash_pattern` reads
a pattern that does not parse as Dockerfile instructions as a shell
pattern.

## Linear time

The reading of each part is linear in its size: each physical line is read
once, by the reading of instructions, of continuations or of bodies; the
words, flags, JSON values and markers are read in one pass; the closing
braces of the expansions of a string are found in one pass with a stack;
the markers and the words of ADD and COPY are matched in one pass. The
nesting of JSON arrays is limited to 10000.

## Changes from the tree-sitter front end

- CRLF line endings, a missing final newline, comment lines in
  continuations and the escape directive are read as `docker build` reads
  them, without a preprocessing of the input. A carriage return inside a
  line is a part of it, and the bodies of here-documents keep their
  carriage returns, which the shell parser drops before a newline.
- A line that ends with an escaped escape character, and a quoted string
  that a line without a continuation leaves open, continue on the lines
  that follow only up to the next instruction (see Lenient).
- A continuation joins the next line that is neither a comment nor empty,
  also when it is an instruction.
- A keyword that is not an instruction, and an instruction that
  `docker build` rejects, is an error, and the rest of the file is read.
- ARG with several names, ENV and LABEL with several pairs on continued
  lines, flags with quotes and escapes, multi-fragment strings, the heredoc
  markers of every form, and HEALTHCHECK, VOLUME and COPY in the JSON form
  are read.

## Tests

```sh
make dockerfile-parser-test
```

builds the library and runs its inline tests: `Unit_dockerfile_parser`
(`Upstream`, by rule), `Unit_dockerfile_lenient` (the recoveries and the
reading of `Upstream`) and `Unit_dockerfile_to_ast` (the AST,
positions, shell programs, pattern constructs). The fixtures of
`tests/patterns/dockerfile` and `tests/parsing/dockerfile` run with
`make core-test`.
