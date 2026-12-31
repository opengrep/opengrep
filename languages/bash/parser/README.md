# Shell parser

This directory is a port to OCaml of the shell parser of
[mvdan/sh](https://github.com/mvdan/sh), package `syntax`. The upstream
copyright notice and licence are in `LICENSE.mvdan-sh`; the ported
revision is in `UPSTREAM`.

The port keeps a direct correspondence with upstream, so that a change
upstream can be located and applied here, and so that a defect found
here can be reproduced and fixed upstream. The procedure for an update
is the skill `skills/upstream-sync/SKILL.md` in this directory.

## Files

| Upstream file (`syntax/`) | OCaml module | Contents |
|---|---|---|
| `tokens.go` | `Bash_token` | tokens and operators |
| `nodes.go` | `AST_bash` | the syntax tree |
| `nodes.go` (part) | `AST_bash_loc` | the `Pos` methods which the parser uses, returning tokens |
| (none) | `Bash_source` | the input text and its segments |
| `parser.go` (part) | `Bash_parser_state` | `Parser`, `quoteState`, `saveState`, the helpers which do not call the lexer, including those lexer.go and parser_arithm.go use (`backquoteEnd`, `peekRedir`, `ValidName`, `numberLiteral`, and `asciiLetter` and `asciiDigit` of lexer.go); it follows the order of parser.go where it ports it, and holds after the types the helpers which the lexer and the parser share, in the order of their use |
| `lexer.go` | `Bash_lexer` | the lexer |
| `parser.go` (part) | `Bash_parser_base` | the helpers of parser.go which call the lexer and which parser_arithm.go uses (`got`, `followErr`, `followErrExp`, `matchingErr`, `matched`, `getLit`) |
| `parser_arithm.go` | `Bash_parser_arithm` | arithmetic expressions |
| (none) | `Bash_pattern` | `Pattern`: the metavariables and ellipses of patterns, read from the source |
| (none) | `Bash_groups` | `Lenient`: the groups of the input as bash's `parse_matched_pair` reads them (`matching_close`, see Matching groups) |
| (none) | `Bash_lenient` | `Lenient`: `attempt`, which reads a construct again in another way when it does not parse, the scans of the source that the fallbacks and the recovery use (`heredoc_body_end`, `subscript_close`, `program_value`), and the groups that `resync` skips |
| `parser.go` (rest) | `Bash_parser` | the parser and its entry points: the ported functions in upstream order, then, under the heading `(* Pattern *)`, the readings of patterns which have no upstream counterpart (`dollar_part`, `deep_ellipsis`), and under the heading `(* Lenient *)`, the functions of the recursive group without an upstream counterpart |
| `braces.go` | `Bash_braces` | brace expansion; the parser never produces `BraceExp`, as upstream's parser, so that only its tests call it |
| (none) | `Parse_bash` | the entry points for targets and patterns, with `Lenient` strictness: a target returns its errors with the statements that parse, a pattern with an error raises `Parsing_error.Syntax_error` |
| `tokens_parse.go`, `token_string.go` | (none) | `UnmarshalText` is omitted; the strings of `token_string.go` are `Bash_token.to_string` |

Within a module, functions appear in upstream order and carry the
upstream name in snake case (`wordAnyNumber` is `word_any_number`). Each
function starts with a comment carrying the upstream name when it differs
from the snake case form. A function of parser.go which lives in another
module because of the module split is listed in the table of deviations,
and so is an upstream function whose code is split between functions.

A `Lenient` alternative of an upstream function `f` is `f_lenient`, which
the ported code enters through one call marked `Lenient`,
`if lenient st then f_lenient st else f st`, at the place where upstream
calls `f` or at the case of `f` (`word_part_lenient`, `decl_arg_lenient`,
`either_index_lenient`, `arithm_cmd_lenient`, `c_style_loop_lenient`,
`let_clause_lenient`, `heredoc_body_lenient`, `negated_lenient`); `f`
keeps upstream's code. The other `Lenient` functions, which have no
upstream counterpart, carry the names of what they compute, in
`Bash_lenient` when they call nothing of the recursive group of
`Bash_parser`, and else under the heading `(* Lenient *)` of
`Bash_parser`; the readings of patterns of the recursive group are under
the heading `(* Pattern *)` before it.

## Translation rules

- A method `func (p *Parser) f(...)` is a function whose first argument
  is `(st : Bash_parser_state.t)`. A field `p.fooBar` is `st.foo_bar`;
  `p.val` is `st.val_`.
- Inside the lexer and the parser a position is a byte offset
  (`Bash_parser_state.pos`), and upstream's zero `Pos{}` is
  `invalid_pos`. A position stored in the syntax tree is a `Tok.t`
  covering the token at that position: `cur_tok st` while the token is
  the current one, `Bash_parser_state.tok` for a known range. A position
  that upstream recovers after a syntax error is a fake token.
- A `*Lit` is a `lit`: its value and a token covering its source bytes.
- A nil pointer or interface is `None`; a slice is a list.
- A field that upstream assigns after creating the node is `mutable` in
  `AST_bash`. No other field is.
- The language variant is fixed to bash. Each test `p.lang.in(S)` is
  decided when porting: the branch is kept when `S` contains `LangBash`
  (directly or through `langBashLike`) and omitted otherwise, together
  with the state and helpers only that branch uses. The tokens and the
  syntax tree are ported in full, including the parts only other
  variants produce. `checkLang(S)` is decided the same way: a call whose
  set contains `LangBash` succeeds and is omitted, and a call whose set
  lacks it is `reject_lang`, which always fails.
- Comments are not kept (upstream's `KeepComments(false)`). Code that only
  collects comments is omitted; the lexing of comments is kept.
- The whole input is in memory. Upstream's reading in chunks (`fill`,
  `readBuf`, `offs`), `StopAt`, and the streaming entry points
  (`Stmts`, `Interactive`, `Words`, `Document`, `Arithmetic`) are
  omitted. Allocation batching (`litBatch`, `wordBatch`, the
  preallocated arrays of `call`, and in braces.go `singleOffs` and the
  arrays sized before they are filled) is omitted.
- A `goto` loop is a local recursive function, or a top-level function
  when several functions share it (`skip_space` for the `skipSpace`
  label of `next`). A `panic("unreachable")` is removed by matching
  exhaustively, or is an `invalid_arg` where the match is on characters
  or on a word part which upstream asserts to be a literal (braces.go).
- Helpers that have no upstream counterpart (for example
  `Bash_source.next_program_offset`, `skip_program_bytes`, `append_lit`)
  carry a comment stating what they compute. A helper which is the
  translation of a repeated upstream loop carries a comment too
  (`skip_escaped_newlines` is `for r == escNewl { r = p.rune() }`).
- Upstream positions carry a line and a column, which it counts while
  reading; here the line and column of a token are computed from its
  offset (`Bash_source.pos_of_offset`), so the lexer does not count them.

## Strictness

`Bash_parser.parse` takes a `strictness`. With `Upstream`, the parser
accepts exactly what upstream accepts and stops at the first error, so
that its results can be compared with upstream's, and an update from
upstream can be checked. With `Lenient`, which opengrep uses, it accepts
what bash accepts (see Lenient) and recovers from errors so that every
statement that parses is returned: opengrep is a scanner, for which
rejecting a valid program is a defect and accepting an invalid one is
harmless. A change of `Lenient` is conditioned on
`Bash_parser_state.lenient`, but for two which do not change what
`Upstream` reads: `do_redirect` queues no heredoc whose word the recovery
assumed (a fake token, which `Upstream`, without recovery, never builds),
and the loop of `stmts` reads each statement through `next_stmt`, whose
failure only `Lenient` handles (`recover_stmt`).

## Lenient

### Acceptance

`Lenient` accepts the syntax below, by rule of bash, each with the
functions which implement it. Where `Upstream` accepts the input and
reads it otherwise than bash, the tree differs (see Exceptions to the
tree of Upstream).

- R1, text which bash checks or parses at run time is read as text:
  - a `${...}` which does not parse is a literal up to its closing brace
    (`matching_close`, see Matching groups), whose value is read from the
    program bytes as `rune` reads them (`program_value`);
  - the content of `$((`, `$[`, `((`, the header of a C-style for and the
    arguments of `let` which do not parse as arithmetic, which bash
    expands as in double quotes and evaluates at run time, is a `Word`
    read in the state `ArithmWord` up to its closing bracket
    (`arithm_words`, `arithm_text`, `advance_lit_nested`, `zsh_sub_depth`),
    or `ZshSubscript` for `$[`, so that its expansions remain nodes; the
    word must end at the byte that `matching_close` finds, or the content
    is a literal of its text, as `${x` in `$[ ${x]}`. The header of a
    C-style for has three such words, read in the state `ArithmWordFor`,
    which also ends them at `;`, and the arguments of `let` are words
    (`let_words`);
  - a subscript which does not parse as arithmetic is a word in the state
    `ZshSubscript` (ported with `zshSubDepth`, without zsh's flags), as
    bash reads the subscript of an associative array (`${a[$x:$y]}`,
    `[8.6]=x`);
  - a command substitution in backquotes which does not parse is a literal
    up to the closing backquote, outside other backquotes, also inside
    another attempt (`backquote_cmd_subst` is the case of upstream);
  - a process substitution `<((...))` or `>((...))`, and the command
    substitution of a `$((` which is not arithmetic, which do not parse,
    are literals of their text, found with `Paren_group`, without
    comments, as bash reads the content of `((`;
  - in an unquoted heredoc body, an expansion which does not parse
    (`$(...)`, `${...}`, `$((...))`, backquotes) is a literal of its text,
    found before the line which ends the body (`heredoc_body_end`,
    `hdoc.limit`); a body which does not parse anyway is a quoted body
    (`quotedHdocWord`);
  - arithmetic which bash checks at run time: an assignment, `++` or `--`
    whose operand is not a name, `a ? b` without `:` (a `TernQuest` whose
    right operand is `b`), `$(( ))` and `(( ))` without an expression
    (`X` of `ArithmExp` and `ArithmCmd` is optional), a literal which
    holds or starts with `.` (`$((1.5))`, `$((.5))`), and zsh's subscript
    flags, whose check is not reported;
  - parameter expansions which bash checks at run time: a subscript of a
    special parameter, several prefixes (`${#a:-b}`), a parameter name
    which is neither a number nor a valid name (`${1a}`), and any `@`
    operator;
  - `let` without arguments, a lone `!`, repeated negations `! ! cmd` and
    `time ! cmd`: `Stmt.Negated` is set by the first `!`, and
    `Stmt.repeated_negations`, which upstream lacks, holds the tokens of
    the others (`negated_lenient`);
  - expansions in a heredoc word (`ensureNoNested`), an array or an
    element as an assignment before a command (`checkInlineAssigns`), and
    an array assigned to an element, `a[i]=(x)`, as upstream reads it with
    zsh.
- R2, `((` and `$((` are arithmetic when the parenthesis after them closes
  with `))`, as in bash (`parse_matched_pair` and the test of `))` in
  parse.y): `matching_close` with `twice`, where an escaped newline or a
  gap may separate the two bytes, and `closing_tok` builds the token of
  the two bytes. Otherwise, decided before any attempt, `((` is two nested
  subshells and `$((` a command substitution of a subshell
  (`arithm_cmd_lenient`, `subshell_cmd_subst`), which the lexer reads
  again from the second parenthesis (`reread_from_second_paren`).
- R3, assignments and words, as bash reads them:
  - bash reads `NAME[...]` as an assignment exactly when the subscript
    closes and `=` or `+=` follows its `]` (`subscript_assigns`, with the
    subscript read by `subscript_close` and `Subscript_group`, where the
    expansions nest): otherwise the word is read as a word without an
    attempt (`subscript_without_assignment`), and an array element
    `[...]v` is an index only before `=`;
  - a word `NAME[...]` which is not an assignment extends up to the `]`
    which matches its `[` (`subscript_word`, `assignment_or_word`), as
    bash reads the subscript of an assignment: `a[)]` and `foo[ x ]` are
    words, in command position, after assignments (`x=1 a[x]`) and as
    arguments of a declaration; the subscript is read in the state
    `ZshSubscript`, so that its expansions remain nodes;
  - an argument of a declaration which is not an assignment (`foo[]`,
    `a[]=1`, an invalid name before `=`) is a naked word
    (`decl_arg_lenient`), and redirects may come between the arguments
    (`readonly <f a`);
  - an array element which starts with `=` (`a=(=x)`, `a=([x]==)`) and one
    which starts with `[` and is not an index followed by `=`
    (`foo=([^_]*.txt)`, upstream issue 558) are words (`prefix_word`,
    `element_value`);
  - the parentheses of an array followed by a word without a space are a
    part of the word, the value (`a=(1)x`);
  - an assignment after `coproc` starts a simple command, without a name
    (`coproc a=1 cat`, `coproc a=(1)x`);
  - after the command word `eval` or `alias`, the arguments are those of a
    declaration when they do not parse otherwise (`eval_arguments`,
    `reads_compound_assignments`, `decl_args`), as bash reads compound
    assignments after its assignment builtins, `eval` and `let`
    (`PST_ASSIGNOK` in parse.y): `eval a=(b)` is a `DeclClause` whose
    variant is `eval`.
- R4, function definitions and command names:
  - the body of a function is one command with its redirects, as in bash,
    where a function definition is a command and its body a compound
    command: an operator after the body, `&&`, `||`, `|` or `|&`,
    continues the list or the pipeline of the definition (`func_decl`,
    which reads the body with `got_stmt_pipe` in place of `get_stmt`);
  - any word is the name of a function: `function foo[x] { }`,
    `bar[x]() { }` (upstream issue 1013), `"f"() { }`, `function $f { }`
    (`paren_function`, `word_name`, `AST_bash_loc.word_last_tok`). The name
    is the value of the word without quotes when its parts are literals
    and quotes of literals, and else its value read as `rune` reads it;
  - after the first name of `function`, a reserved word which opens a
    compound command is the body (`function f if ...; fi`), and `( ... )`
    which is not `()` is the body (`function f ( : )`, `bytes_follow`);
  - `let` and the declaration builtins followed by `()`, with blanks and
    escaped newlines around the parentheses, are names of functions
    (`function_parens_follow`, `Bash_source.skip_blanks_forward`), as bash
    allows `let() { ...; }`;
  - a command word which ends with an empty extended glob and is followed
    by a function body is the name of a function, as bash reads
    `f@() { ...; }` without extglob (`empty_glob_function_name`,
    `glob_function_or_call`), and a command name otherwise;
  - the loop variable can be any word (`for 'i' in`, `for $i in`), whose
    name is read as by `word_name`;
  - `select` is a compound command (`compound_command`), as in
    `coproc select x in a; do :; done`;
  - after a redirect, a reserved word is the name of a command: `>f { foo }`
    runs the command `{`, `>f time rm` the command `time`, and in
    `>f { foo; }` the `}` closes nothing; `]]` outside a test is a plain
    word.
- R5, tokens, as bash's lexer reads them:
  - the escaped newlines inside an operator are removed, as bash removes
    them before it reads operators: `operator_rune` consumes the next byte
    of an operator and `peek_operator` looks ahead to it, past escaped
    newlines (`$\<newline>((` is `$((`, `&\<newline>&` is `&&`,
    `$((1<\<newline><2))` is a shift, `;;\<newline>&` is `;;&`,
    `@\<newline>(a)` an extended glob, `a=\<newline>(1 2)` an array and
    `${x/<\<newline>(a)/b}` a process substitution);
  - a byte which is not valid UTF-8 is a rune of width 1 whose value is the
    byte, which no syntax matches, and stays in the literal;
  - in backquotes, the backslash which is the value of `\\` escapes no
    closing backquote (`skip_escaped`, `reduced_backslash`): `` `\\` ``
    runs the command `\`; and a single quote does not hold the closing
    backquote, as bash finds the end of the substitution before it reads
    the quotes inside;
  - `<(` and `>(` in the word of a parameter expansion are process
    substitutions (`param_exp_processes`): in a pattern and in a
    replacement, and outside double quotes and heredoc bodies in the word
    of any operator but `@`;
  - inside the parentheses of a regular expression after `=~`, a blank or
    a newline after an expansion is a part of the expression when the
    parenthesis closes later as bash's `parse_matched_pair` finds it
    (`rx_paren_closes`, with `matching_close` and `Paren_group`, which
    skips quotes and escaped bytes): `[[ a =~ (${x} ) ]]` matches `(`, the
    value of `x` and ` )`; otherwise the blank ends the expression, as
    upstream reads it. The `)` found is kept (`rx_paren_close`) for the
    later blanks before it;
  - an empty pattern list (`@()`, `+()`) is an extended glob, as bash reads
    it with extglob (`echo +()c`, `[[ x == @() ]]`; `extended_glob`,
    `peek_rune`);
  - the pattern of an extended glob ends at the `)` which closes its `(` as
    bash's `parse_matched_pair` finds it (`ext_glob_close_lenient`, with
    `matching_close` and `Paren_group`): quotes, backquotes and escaped
    bytes nest in it, so that `@(")")`, ``@(`echo )`)`` and `@(\))` are
    extended globs; `${` does not nest, as in bash, which rejects
    `@(${y-)})`. Upstream's loop counts the parentheses only;
  - the arguments of `let` which hold a byte which bash reads as an
    operator outside quotes and expansions (`holds_shell_operator`, which
    skips what nests as `matching_close` does, `skip_nested`) are words,
    so that `let a=1<<2` has a heredoc; a group `(...)` which follows a
    word without a space is a part of it (`let a=(1+2)`), redirects may
    come between the arguments, and the token after them, which the lexer
    read in the state of arithmetic, is read again as a shell token
    (`|&` in `let a=1 |& cat`).
- R6, heredocs, as bash reads them:
  - the delimiter of a heredoc which holds an expansion is its text
    (`heredoc_stop`); the lexer compares only the lines without
    expansions with the delimiter, so the parser finds the line of the
    text of the delimiter (`heredoc_body_end`, where a line after an
    escaped newline continues the line before it), and the body, read as
    an unquoted body with its expansions, ends there (`hdoc.raw_stop`,
    `at_raw_stop`, `read_raw_stop`);
  - a delimiter in `$'...'` has the value of its escapes (`ansi_c_value`);
  - the body of a heredoc in a command or a process substitution, also in
    a subshell in it, but not in backquotes, also ends at a line which
    starts with its stop word and holds a `)` after it, as bash 5.3 reads
    `$(cat <<EOF ... EOF)`, `EOF) ; cmd` or `EOF x)`, also when the
    delimiter holds an expansion (`line_ends_body`, `body_end_after_stop`,
    `in_comsub`, `hdoc.in_cmd_subst`); the
    rest of the line after the stop word is read as shell input
    (`end_body_at_stop_word`, `hdoc.stop_line_rest`), and in an unquoted
    body the line is not read as a part of the body: the lexer decides from
    the line itself, at the start of a line of the body, whether it holds
    the stop word and a `)` (`at_stop_word_line`, `stop_line`). A line of
    the stop word followed by text without `)` is a line of the body;
  - `heredoc_body_end` reads the lines as the lexer does, without the
    bytes that it drops, and joined with the lines after their escaped
    newlines, as bash reads them (`Bash_parser_state.stop_line`,
    `Bash_source.escaping_backslash` with `Heredoc_lines`, where a newline
    is escaped by the last backslash of a run of odd length, and a
    backslash before a carriage return and a newline escapes none, where
    bash reads the carriage return):
    `\<newline>E` and `E\<newline>` followed by an empty line end the body
    of `<<E`, also in a command substitution (`E\<newline>)`), and `E\\`
    ends nothing. The lexer does not join the lines, so the body whose end
    line is joined ends at `hdoc.limit` (`stop_line.joined`,
    `hdoc.raw_stop`). The lexer reads no rune of a body past the line which
    ends it (`hdoc.read_end`), and no rune of a construct in the body past
    the start of that line (`hdoc.limit`): a construct which does not close
    in the body ends there, as bash reads the body as text. The body of a
    heredoc inside another body ends before the end of the other one, and a
    reading inside a body leaves no construct around the body open at the
    end of the input (`parse_error`);
  - the token of the literal of a body ends at the first rune of the line
    which ends the body, after the leading tabs of `<<-`, which the value
    holds as upstream's does: the lexer records it when it closes the body
    (`close_body`, `body_lit_end`, read by `lit_value_end`).

`Lenient` also accepts the syntax of other variants which upstream reads
with them, built as upstream builds it: mksh's unsigned expressions
`$((# x))` and `((# x))`; zsh's process substitution `=(...)`
(`CmdInTemp`); zsh's flags `${(f)a}` (with `zshFlags`, ported for this),
mksh's `${%a}`, zsh's `${+a}` and further subscripts `${a[1][2]}`; zsh's
nested expansions `${${a}}`, `${#$(cmd)}` and `${"$(cmd)"}`; zsh's
operators `:#`, `:|`, `:*` and mksh's `@#`; zsh's redirects `>>|`, `&>|`,
`&>>|`; zsh's anonymous functions (`() { ...; }`, `function { ...; }`)
and functions with several names; zsh's `{ ... } always { ... }`; zsh's
loops over several names, `for a b in ...`; mksh's `case x { ... }`; and
zsh's math function calls in arithmetic (`call_arithm`).

### Readings in another way

An attempt (`attempt`, `attempt_either`, `attempt_stmt`, which also
restores the redirects and the command of a statement) reads a construct
in a first way and, when it fails, in a second way. The kinds of attempt
(`attempt_kind`), by rule:

| Kind | Rule | First reading | Second reading |
|---|---|---|---|
| `Param_expansion` | R1 | `param_exp` | a literal (`or_literal`) |
| `Arithm_expansion` | R1 | `arithm_exp_part` | words (`arithm_exp_fallback`) |
| `Arithm_command` | R1 | `arithm_exp_cmd` | words (`arithm_cmd_lenient`) |
| `Arithm_words` | R1 | the content as a word | a literal |
| `C_style_header` | R1 | `c_style_loop` | words (`c_style_loop_words`) |
| `Let_arguments` | R1 | `let_clause` | words (`let_words`) |
| `Subscript` | R1 | `arithm_index` | `zsh_subscript` |
| `Backquotes` | R1 | `backquote_cmd_subst` | a literal, or the same with recovery when it does not close |
| `Process_substitution` | R1 | `proc_subst` | a literal |
| `Command_substitution` | R1, R2 | `cmd_subst` in a heredoc body, and of `$((` which is not arithmetic | a literal |
| `Heredoc_body` | R1 | an unquoted body | a quoted body |
| `Assignment` | R3 | `get_assign` | `subscript_word`, or a word (`assignment_or_word`) |
| `Declaration` | R3 | `get_assign` | a naked word (`decl_arg_lenient`) |
| `Array_index` | R3 | an index before `=` (`subscript_assigns`) | a word (`prefix_word`), when the index does not parse, as `[]=v` |
| `Eval_arguments` | R3 | the arguments as words | a declaration (`eval_arguments`) |
| `Glob_function` | R4 | a function (`glob_function_or_call`) | a command |

`try_or_restore` reads the input again after a failure without the memo
of attempts: the recovery (`recover_stmt`, `resync`) and the heredocs read
at the end of the input.

### Matching groups

`matching_close` (`Bash_groups`) finds the byte which closes a group as
bash's `parse_matched_pair` does, for the fallbacks which read a construct
that does not parse as text, for the regular expressions of R5 and for the
recovery. The group is the context, and `rules_of` gives its rules
(`group_rules`):

| Group | Content of | Closes at | Nests as a group of its own | Expansions which nest | Comments and `case` patterns |
|---|---|---|---|---|---|
| `Parameter_group` | `${ }` | `}` | nothing | `$( )`, `${ }`, `$[ ]`, `<( )`, `>( )` | no |
| `Command_group` | `$( )` | `)` | `(` | `$( )`, `${ }`, `$[ ]`, `<( )`, `>( )` | yes, as `parse_comsub` |
| `Paren_group` | `( )`, `(( ))`, `$(( ))` | `)` | `(` | `$( )` | no |
| `Bracket_group` | `$[ ]` | `]` | `[` | `$[ ]` | no |
| `Subscript_group` | `NAME[ ]` (`subscript_close`) | `]` | `[` | `$( )`, `${ }`, `$[ ]`, `<( )`, `>( )` | no |
| `Backquote_group` | backquotes | `` ` `` | nothing | none, and no quotes | no |

In every group, an escaped byte is skipped; in every group but
backquotes, single and double quotes, `$'...'`, `$$` and backquotes nest,
and `$((` is arithmetic, without comments, when its content closes with
`))`, and a command substitution otherwise. As in bash, a `{` which does
not follow `$` nests nothing, a `(` nests nothing in `${ }`, and in
`$(( ${x:-))} ))` the arithmetic is ` ${x:-`. In `Command_group`, `case`
and `esac` are reserved words in command position only, as
`parse_comsub` reads them (`word_position`, `reserved_words`):
`$(echo case)` opens no case statement, also after `coproc`; the bodies
of the heredocs of a `Command_group` are skipped, up to the line of their
delimiter or a line which starts with it and holds a `)`. The bytes are read
through program
offsets, across escaped newlines and the gaps between segments
(`Bash_source.next_rune`), and with `twice` the next byte that `rune`
reads must close too, as the `))` of arithmetic. A group is read up to
`hdoc.limit`: the end of the heredoc body being read, or of the input.
`subscript_word` reads the subscript as a word up to the `]` where the
word ends, which bash reads as the end of the subscript, and the text up
to the `]` of `Subscript_group` only when the word does not end at a `]`,
so that the subscripts of nested substitutions are read once.

### Recovery

With `Lenient`, the parse returns every statement that parses and the
list of errors, in two ways:

- Upstream's recovery of missing tokens (`RecoverErrors`, with up to
  `max_recovered_errors`): a missing closing token, such as a quote, a
  parenthesis or `fi` at the end of the input, is assumed, and its
  position is a recovered token. Each assumed token is reported as an
  error by `recover`: the error that upstream reports without the
  recovery, at the token which opens the construct when the closing one
  is missing, such as ``reached EOF without matching `{` with `}` `` at
  the `{`. A heredoc whose word is assumed reads no body.
- Statement recovery, in `stmts` (`recover_stmt`): when a statement
  fails, the state is restored to the start of the statement
  (`snapshot`, `restore`), the error is recorded, the input is skipped to
  the point that `resync` finds, and the list continues.
  `parsed.skipped` holds each skipped statement: its error, and the
  offsets of its first byte and after its last byte, before the newline
  or the token which ends it, or after its separator. A list whose
  statements all failed is empty: no missing statement is assumed for
  it.
- Operand recovery, in `get_stmt` and `pipeline` (`recover_operand`):
  when an operand of an and-or list or an element of a pipeline fails,
  it is skipped in the same way up to the operator after it (`&&`, `||`,
  `|`, `|&`), and it is an empty statement, so that the other operands
  remain, as in `RUN apt-get update && foo ( bar ) && pip install x`.
  An operand after an operator is skipped to the end of the statement
  when no operator follows it; a first operand that no operator follows
  fails its statement. The skipped operand is in `parsed.skipped`.

Neither recovery runs during an attempt (`recovering`). The errors are
returned in the order of the input.

`resync` reads the tokens of the failed statement with the lexer, and its
words and redirects with the parser, without recovery, so that quotes,
expansions, comments and heredocs follow the rules of the parse: a
heredoc delimiter is the one that `heredoc_stop` computes, and the bodies
of the heredocs opened in the statement are read by the lexer at the
newline after them, into redirects which no node holds, while those of
the heredocs pending before the statement are read into their nodes. In
command position, a word which starts an assignment is read as an
assignment, so that its subscript is arithmetic. A word which does not
parse is skipped up to the close of what its first token opens (an
expansion, a quote, backquotes, a process substitution; `skip_nested`),
and a word whose first token opens what does not close is not read: it
extends to the end of the input, as the parse reads it, since `resync`
runs in no heredoc body (the bodies are read in an attempt, without
recovery).
The array of `NAME=(` is skipped up to the `)` which closes it, as bash
reads the words of a compound assignment. A statement is skipped at least
up to its error (`until`), which the parse read as a part of it, so that
its text is not read again as a statement. The groups (`skipped_group`,
opened and closed by the reserved words of `group_words`) are kinds of
their own, apart from those of `Bash_groups`: `resync` reads tokens, not
bytes, and reads the bodies of the pending heredocs into their nodes.
They are:

- `Subshell`: `(` in command position, and `((` which does not close
  with `))` (two subshells, R2);
- `Compound`: `if`, `while`, `until` and `{` in command position, up to
  `fi`, `done` or `}` (`closing_word`);
- `Loop_header`: the header of `for` and `select`, up to `do` or `{`,
  when a word or `((` follows the reserved word; otherwise, as bash
  rejects a `for` without a name at the token after it, the reserved word
  opens no group, so that a later `do` or `{` is not read as the body of
  a loop;
- `Case_head`, `Case_body` and `Case_patterns`: the word of a case up to
  `in`, where a redirect operator is a word, its items up to `esac`, and
  the patterns of an item, after `in` or a case operator, up to their
  `)`;
- `Test` and `Test_paren`: a test up to `]]`, where `<`, `>`, `<<`, `>>`,
  `(` and `)` are operators, and its parentheses.

After `function NAME`, `NAME()` and `coproc NAME`, a command starts;
after `NAME()`, `function NAME`, `&&`, `||`, `|` and `|&`, the statement
goes on past a newline, as in bash. A parenthesis after a word, which
bash rejects, is skipped with its content when that content is words and
quotes up to a `)` on its line (escaped newlines included), without an
operator, a nested parenthesis, a comment, backquotes, a substitution or
an ANSI-C quote, so that this `)` closes no enclosing group; otherwise it
opens nothing. The statement ends at the first newline, `;` or `&`
outside all groups, or at a token which closes the enclosing list (one of
its stop words, `)` in a command substitution, a case operator in a case
item, the backquote which ends backquotes); the first token of the
statement closes nothing, and a closing token which closes no group and
not the list is skipped.

### Linear time

No budget limits the work: each construct is read a bounded number of
times, which the memo tables (`memo`, which `restore` does not change)
ensure. Their keys are hashed by their offset (`Memo_table`), which needs
no call to the runtime. In a heredoc body, a construct which does not close
before the end of the body fails before it is read (`or_literal`,
`unclosed_in_body`): a body which fails is read again as a quoted body,
and the bodies nested in such constructs would be read again for each body
around them.

| Table | Key | What it saves |
|---|---|---|
| `failed_attempts` | offset, kind, quote state, whether the recovery runs, the limit before which the fallbacks read (`hdoc.limit`) | at a point where the first reading of an attempt failed, a second reading runs the other reading only, and where both failed, it fails at once; a first reading which reaches the end of the input inside an open construct, in a reading without recovery (an enclosing attempt, `resync`, the heredocs read at the end of the input), fails that attempt too without its other reading, as the enclosing construct cannot close either |
| `group_ends` | offset, group, limit (`hdoc.limit`) | the end of each group that `matching_close` read, also of the groups nested in it; when the group does not close, also at each offset at the start of a word and outside a case where the same scan continues, so that a later scan stops there; `$[` inside `$[ ]` is a group of its own |
| `body_ends` | line, stop word, tabs, in a command substitution | the end of a heredoc body found from a line, for every line read (`heredoc_body_end`) |
| `group_skips` | offset, quote state | the end of each group that `resync` skipped, from the offset of its opening token, unless a heredoc opened in it is pending; the groups inside it are not recorded (`opened_at` unset); a later recovery of an enclosing statement jumps past it |
| `rx_paren_close` (state) | none | the `)` which closes the innermost parenthesis of a regular expression, found from the first blank after an expansion, for the later blanks before it (`rx_paren_closes`) |

## Exceptions to the tree of Upstream

Where `Upstream` accepts an input, `Lenient` builds the same tree, except
where upstream reads the input otherwise than bash, a defect of upstream;
there `Lenient` follows bash (rules R2 to R6). The exceptions:

- In backquotes, a quote does not hold the closing backquote:
  `` echo `echo 1 '` 2 `echo 3 '` `` holds two substitutions, which are
  literals since their quotes do not close. Upstream reads one
  substitution whose quote holds `` ` 2 ` ``.
- A heredoc delimiter in `$'...'` has the value of its escapes:
  `<<$'E\'F'` ends at the line `E'F`. Upstream compares the lines with the
  text `E\'F`.
- The arguments of `let` are words, where `<`, `>`, `|`, `&` and `;` are
  operators: `let a=1<<2` is `let a=1` with a heredoc whose delimiter is
  `2`. Upstream reads `1<<2` as a shift.
- An assignment after `coproc` starts a simple command: `coproc a=1 cat`
  runs `cat` with the assignment. Upstream reads `a=1` as the first
  argument of `cat`.
- The body of a function is one command with its redirects (R4):
  `f() { g; } && h` defines `f` with the body `{ g; }`, then runs `h`.
  Upstream reads the list `{ g; } && h` as the body, also after `||` and
  `|`, so that `h` runs only when `f` is called.
- The parentheses of an array followed by a word are a part of the word:
  `declare a=(1 2)y` assigns the word `(1 2)y`. Upstream reads the array
  `(1 2)` and the argument `y`.
- In the word of a parameter expansion, `<(...)` and `>(...)` are process
  substitutions, which bash runs: in a pattern (`${x%<(a)}`, `${x/<(a)/b}`),
  and outside double quotes in the word of any operator but `@`
  (`${x:-<(a)}`). Upstream reads them as literal text.
- Escaped newlines inside an operator are removed: `$(\<newline>( 1 + 2 ))`
  is arithmetic, which upstream reads as a command substitution of a
  subshell.
- Escaped newlines inside the operator of a parameter expansion are
  removed: `${x:\<newline>-y}` is the default `:-`, `${x%\<newline>%c}`
  the operator `%%` and `${x,\<newline>,}` the operator `,,`. Upstream
  reads a slice with the offset `-y`, the operator `%` with the word `%c`
  and `,` with the word `,`.
- `((` whose parenthesis does not close with `))` is two nested
  subshells, as bash reads it (R2): `((${x-)}))` is a subshell of a
  subshell whose command is `${x-)}`. Upstream reads an `ArithmCmd`.
- A line of an unquoted heredoc body is joined with the lines after its
  escaped newlines before it is compared with the stop word (R6):
  `cat <<E`, `\<newline>E` ends the body at its first line. Upstream never
  ends a body at a line which follows an escaped newline, and ends this one
  at a later `E`.
- An expansion or a substitution in an unquoted heredoc body ends with the
  body, as bash reads the body as text: in `cat <<E`, `` `a ``, `E`,
  `cat <<F`, `` b` ``, `F`, the bodies are `` `a `` and `` b` ``. Upstream
  reads one substitution from the first backquote to the second one,
  across the line `E`.

## Opengrep deviations

Each deviation from upstream behaviour or structure is listed here, by
upstream function, with its category. A change not listed here is a
defect of the port.

Categories:

- **input**: the input is a list of segments of a text (`Bash_source`).
  A bash file is one segment. A Dockerfile instruction is the list of
  segments that remain once Docker has removed its line continuations,
  the comment lines and the empty lines inside them. The lexer reads the
  segments in order, so that the program is the concatenation of the
  segments: a gap produces no rune, and its position is recorded in
  `esc_newl_pos` and `esc_newl_end` like a run of escaped newlines, for
  `lit_end`. Unlike an escaped newline, a gap does not split an operator
  or end a comment, as in the program Docker passes to the shell.
- **modules**: OCaml modules cannot be mutually recursive. The functions
  of parser.go which the lexer and the arithmetic parser call are reached
  through `Bash_parser_state.hooks`.
- **positions**: positions in the syntax tree are tokens (see above).
- **dialect**: the variant is fixed to bash (see above).
- **comments**: comments are not kept (see above).
- **errors**: the first error ends the parse (see `err_pass`).
- **patterns**: the pattern constructs of opengrep.
- **accept**: with `Lenient`, syntax which upstream rejects is accepted;
  the rows are in the section Lenient, by rule.
- **immutability**: the syntax tree is immutable, except for the fields
  marked `mutable` in `AST_bash`; a function which upstream applies to a
  node in place returns a new node.
- **construction**: the order in which a node is built.
- **types**: a value which upstream builds by a conversion between
  integer types, and which has no constructor otherwise.

| Upstream function | Category | Deviation |
|---|---|---|
| `wordPart` | construction | the case `dollar` is `dollar` (and `dollar_part` in a pattern), the case `dollDblParen` and `dollBrack` is `arithm_exp_part`, the case `bckQuote` after `backquoteEnd` is `backquote_cmd_subst`, the cases `cmdIn` and `cmdOut` are `proc_subst`, and the cases of the extended globs are `ext_glob`. |
| `paramExp` | construction | its code is `param_exp_body`, which `param_exp` calls with `param_exp_processes` restored after it, and `p.tok = p.paramToken(p.r)` is `set_param_token`. |
| `eitherIndex` | construction | the part after the test of zsh is `arithm_index`; with `Lenient`, `either_index_lenient` reads it in an attempt, and else `zsh_subscript`. |
| `assign` | construction | the value is `assign_value`, and the value of an array element is `element_value`. |
| `letClause` | construction | with `Lenient`, `let_clause_lenient` reads `let_clause` in an attempt, checks where the arguments end, and else reads them as words (`let_words`). |
| `loop` | construction | the C-style for is `c_style_loop`; with `Lenient`, `c_style_loop_lenient` reads it in an attempt, and else `c_style_loop_words`. |
| `declClause` | construction | the arguments after the variant are `decl_args`, which `eval_arguments` also calls with the variant `eval` or `alias`; with `Lenient`, an argument which is not an assignment is `decl_arg_lenient`. |
| `unquotedWordBytes`, `doHeredocs` | construction | `unquoted_word_bytes` is `unquoted_word_bytes_with` without expansions, and the delimiter of a heredoc and whether it is quoted are `heredoc_stop`. |
| `Parser` | input | `bs`, `bsp`, `offs` are replaced by `src`, `seg` and `bsp`, an offset in the whole text. |
| `peek`, `peekTwo` | input | they read the next bytes of the program, across the gap between two segments. |
| `Parser` | positions | `tok_end` records the end of the current token for `cur_tok`. |
| `Parser` | modules | `hooks` holds `doHeredocs`, `getWord` and `eitherIndex`. |
| `Parser` | input | `src` (a reader), `f`, `readErr`, `readEOF`, `readBuf`, `litBuf`, `stopAt` are omitted. |
| `Parser` | positions | `line` and `col` are omitted. `hdoc_close_pos` is a token, since it is only stored in the tree. |
| `Parser` | dialect | the fields of zsh (`zsh*`), `lang`, `unsepEnds` and `stops`, which only zsh's short loops read, are omitted. |
| `Parser` | comments | `keepComments`, `accComs`, `curComs` and `lineCom` are omitted. |
| `quoteState` | dialect | `zshSubscript` is only used with `Lenient` (see accept). |
| `saveState` | dialect | `zshBraceDepth` is omitted. |
| `saveState` | comments | `accComs` is omitted. |
| `litEnd` | dialect | `zshRbrace` is omitted. |
| `rune` | input | at the end of a segment followed by another, `rune` continues at the next segment's start; the gap extends the run of escaped newlines in `esc_newl_pos` and `esc_newl_end`, or starts one at the end of the segment. At the end of the last segment `bsp` is one past it, so that `next_pos` is the end of the program. The byte after a backslash is read with `peek`. A UTF-8 sequence which crosses the end of a segment is invalid. |
| `escapedNewline` | input | it takes whether a run of escaped newlines or gaps precedes the backslash, in place of the test of `p.r`; the newline is consumed across a gap. |
| (none) | input | the helpers which read the program bytes of a text read them through program offsets (`Bash_source.program_offset_at`, `program_offset_before`), across the gaps between segments; the next byte that `rune` reads, past the null bytes, the carriage return before a newline, the escaped newlines and the gaps that it drops and removes, is `Bash_source.next_rune`, from a cursor which carries whether the rune before is a backslash, and the end of the last one before an offset `rune_end_before`, with the backslash which escapes a newline `escaping_backslash`; `Bash_source.segment_at` is a binary search; the end of the input is the end of the program (`Bash_source.program_end`), which text may follow. |
| `next` | positions | `tok_end` is `token_end st st.pos` once the token is read; for a `BckQuote`, which `regToken` and `dqToken` leave in `r`, it is the end of the backquote. For `EOF` and `Newl`, upstream does not move `pos`, so `cur_tok` runs from the position of the previous token. |
| `next` | comments | `lineCom` and the collection of comments are omitted. |
| `next`, `nextKeepSpaces` | errors | the final test of `p.err` is omitted, since an error raises `Parse_failure`. |
| `next`, `nextKeepSpaces`, `regToken`, `arithmToken`, `advanceLitOther`, `advanceLitNone`, `extendedGlob` | dialect | the branches of zsh are omitted: `zshRbrace`, `zshSplit`, `zshBraceDepth`, the `zshSubscript` state (but for `Lenient`, see accept), numeric ranges, the unmatched `}` of a word, and the tokens which only zsh produces. |
| `zshNumRange`, `zshBraces`, `zshWordEnd`, `zshSplitRbrace`, `zshWordStart`, `advanceLitZshSubscript` | dialect | omitted. |
| `advanceLitHdoc`, `quotedHdocWord` | positions | `hdoc_close_pos` is the token from the start of the closing line to its end, which ends before the bytes that `rune` drops (`hdoc_close_tok`, `lit_token_end`). |
| `checkLang` | dialect | the variant is bash; the error of `reject_lang` carries the set of variants. |
| (none) | errors | the arguments that upstream formats with `%#q` are printed as Go does (`quoted`, `can_backquote`, `go_quote`): in double quotes, a code point which `unicode.IsPrint` rejects is escaped as `\uXXXX` or `\UXXXXXXXX`, and each invalid byte as `\xNN`. `go_is_print` takes the general category of Uucp, whose version of Unicode may be newer than the Go release's for the code points assigned since. |
| `errPass` | errors | the first error raises `Parse_failure`, which carries it and which only the entry point handles; `err` is omitted. Upstream moves to the end of the input and keeps building nodes, which it discards; here no node is built after an error, so a field that upstream leaves nil after an error is not optional. |
| `enterNode` | errors | the error of a nesting deeper than `maxNesting` raises `Nesting_failure`, which no attempt handles: with `Upstream` the parse ends at once; with `Lenient` the statement of the top-level list that holds it fails as a statement does (`recover_stmt`), and the other statements are kept. Inside a construct the failure is not recovered, since every enclosing construct would reach the limit too. |
| `wordPart` (extended globs) | errors | with `Lenient`, a pattern whose group does not close before the end of the input (`ext_glob_close_lenient`) fails at once with the error that upstream reports after reading it to the end, so that the recovery after each of many such patterns reads the input once. |
| `wordPart` (extended globs) | positions | the pattern of an extended glob starts at the first byte of its value (`ext_glob`), past the escaped newlines and gaps after `(`; upstream places it two bytes after the operator. |
| `next` | positions | the end of a token is `lit_end` before the null bytes and the carriage return of a carriage return and a newline which `rune` drops (`lit_token_end`), so that `fi` before `\r\n` covers `fi`; a token which is not a literal also ends before the backslashes removed for backquotes (`token_end`, from `bquote_start`, which `rune` records), so that `$(` before `` \` `` in backquotes covers `$(`, as upstream's end of a token of a known text does, while a literal ends after them, as upstream's `ValueEnd`. Upstream's `ValueEnd` of a literal includes such a carriage return (an upstream defect), which the oracle compares: with `Upstream` the literal of a word ends there (`lit_value_end`), and with `Lenient` before it. |
| `Pos` | positions | columns start at 0, as in `Pos.t`. The line and column of a token are those of its offset, so they differ from upstream's counting where upstream's does not follow the offset: the line after an escaped carriage return and newline starts at column 0, and so does a position after a backslash at the end of the input or after an escaped newline inside a parameter expansion. Upstream also counts the column of an error in invalid UTF-8 otherwise: in `echo ─\xe2@`, the error at offset 6 is at 1:9 for upstream and at 1:7 here. A line or column beyond upstream's `lineMax` or `colMax`, which upstream prints as `?`, is kept. |
| `matched`, `arithmEnd`, `followRsrv`, `stmtEnd` | positions | they return the token of the closing word, or a recovered token (`recovered_tok`). |
| `SplitBraces` | immutability | it returns the word with its brace expansions split, or `None` where upstream returns false and leaves the word unchanged. |
| `SplitBraces` | positions | it takes the `Bash_source.t` of the word, from which it builds the tokens of the literals it slices and of the braces. |
| `braceSplitter.list`, `braceSplitter.sequence` | immutability | they return the elements; `split` builds the `BraceExp` with its braces, which upstream assigns after creating the node. |
| `braceSplitter.pos`, `braceSplitter.appendLit` | positions | an offset in the value of a literal is the same offset from the start of its token, as upstream adds it to `ValuePos`. Where the lexer removed bytes from the value (an escaped newline, a segment gap, the carriage return of a carriage return and newline, a null byte, a backslash inside backquotes), the tokens after the first removed byte start too early, and the token of a brace then covers the source byte at that offset, which is not the brace. A brace ending the literal and a slice ending it are placed from the end of its token, which is exact. An offset is clamped to the end of the literal's token (`pos`, `sub_lit_tok`), so that a token never extends past the literal. |
| `NewParser`, `KeepComments`, `Variant`, `RecoverErrors`, `IsIncomplete` | errors | omitted: `Bash_parser.parse` is `Parse` with bash and without comments. It returns the file and the list of errors; with `Upstream`, it has no recovered errors (upstream's default), the list holds the first error and the file is then empty; with `Lenient`, `RecoverErrors` is `max_recovered_errors`. |
| `ParExpOperator` | types | `Star` is upstream's `ParExpOperator(star)`, which `paramExp` builds for `${!name*word}`. |
| `arithmExprValue` | construction | the case `_LitWord` after `getLit` is `arithm_lit_word`, which the case of `++` and `--` calls, and the part after the switch is `arithm_postfix`. |
| `checkLang` | dialect | a call whose set of variants contains bash is omitted, in parser.go and parser_arithm.go, and so is the test of `unexpectedInCallExpr` which only guards such a call, with its argument; a call whose set lacks bash is `Bash_parser_state.reject_lang`, which always fails, and the code after it upstream is omitted; with `Lenient`, `callArithm` is read as with zsh (see Lenient). |
| `unclosedHdoc`, `posixReserved`, `zshSubFlagsValid`, `zshLbraceEnd`, `repeatClause`, `zshCaseGroup`, `testDecl`, `anonFuncArgs` | dialect | omitted, as are the branches of the other variants in `stmts` (`unsepEnds`), `followStmts`, `wordPart` (glob qualifiers), `paramExp` (prefixes, modifiers and subscripts of zsh), `nestedParameterStart`, `paramExpParameter`, `stopToken`, `hasValidIdent`, `getAssign`, `assign`, `gotStmtPipe` (`foreach`, `repeat`, `end`, `@test`, the POSIX reserved words, the POSIX check of a function name after `foo(`, the condition `p.r == ')'` and the continuation of a word after `!p.spaced` of zsh, and the `break` of mksh at `|&`), `openBlock`, `loopBody`, `wordIter`, `caseItems`, `testExprUnary`, `isDeclKeyword`, `bashFuncDecl`, `callExpr` and `funcDecl` (the test of a `TryClause` body, which only zsh produces). `getAssign` calls `assign` only. `zshSubscript` and `zshFlags` are only used with `Lenient` (see accept). |
| `isKeyword` | dialect | omitted: with bash it is `IsKeyword` (`is_keyword`). |
| `nestedParameterStart` | dialect | it returns `Dollar` for a parameter starting with a double quote, or `IllegalTok`; the position of the quote is only used by the nested expansions of zsh. |
| `stmts`, `stmtList` | comments | `stmtList` is `stmts`, since the rest of it splits comments; the statements are returned as a list instead of passed to `yield`, and `stops` is omitted, since only zsh's short loops read it. |
| `getStmt`, `loopBody`, `gotLineCom` | comments | `gotLineCom` is omitted, and so are the `fnBody` argument of `getStmt` and the `s` argument of `loopBody`, which only select comments. |
| `stmtEnd`, `loopBody` | positions | they take the offset of the node instead of the node; `loopBody` takes whether the node is a `WhileClause`. |
| `gotRsrv` | positions | it returns the token of the reserved word when it matches; `getStmt` takes the token of the current word itself. |
| `wordPart`, `paramExp` | positions | a token whose runes the parser reads itself ends at the next rune (`tok_to_next_rune`): the closing quote of `SglQuoted` and `ParamExp.Rbrace`. After `paramToken`, `set_param_token` sets `tok_end` to `lit_end st st.pos` with `tok`. |
| `doRedirect`, `coprocClause` | errors | upstream converts `p.tok` to a `RedirOperator` after a `LitRedir`, and stores a nil `Stmt` for a compound command which sets no command. Neither case occurs: a `LitRedir` precedes a redirect operator, and each compound command sets its command or fails. Here both raise `Common.Impossible`. |
| (all) | construction | a node which no other function holds before its fields are set is built once they are known, so that a field is `mutable` only when upstream assigns it on a node that other code holds: `Stmt` (all fields but `Position`), `CallExpr.Args` (`coprocClause`), the fields of `ParamExp` that `paramExp` and `paramExpParameter` set, `Redirect.Hdoc` and `Redirect.ClosePos`. `ifClause` builds its clauses once `fi` is read, since they share its token. |
| `callExpr`, `declClause`, `caseItems`, `letClause`, `assign`, `wordIter`, `bashFuncDecl`, `wordParts`, `stmts` | construction | a list which upstream appends to is accumulated in reverse and reversed once. |
| `doRedirect`, `gotStmtPipe` | construction | `doRedirect` adds a redirect to the front of `Stmt.Redirs`, and `gotStmtPipe` reverses the list once the redirects after the command are read; in between only its length is used. |
| `Parser`, `doHeredocs`, `preNested`, `wordPart`, `next` | construction | `heredocs` holds the pending heredocs, the last one first, with their number in `heredocs_count`: `push_heredoc` is the append, and `take_unburied_heredocs` returns `heredocs[buriedHdocs:]` in source order and truncates the list to `buriedHdocs`. |
| `doHeredocs` | construction | upstream's `hdocs` is a slice of `p.heredocs` which shares its array, so that the heredocs which a body queues once `p.heredocs` is truncated overwrite the pending heredocs that follow: in `cat <<A <<B` whose body of `A` holds `$(cat <<C <<D ...)`, upstream gives `D` the body of `B` and `B` none. `take_unburied_heredocs` returns a list of its own, and the bodies are those of bash. |
| `paramExpParameter`, `assign` | positions | the token of a literal covers the source bytes of its value, from the first one, where upstream adds an offset in the value to a position in the source, which is wrong after removed bytes. The name of a parameter starts at its first rune after escaped newlines (`$\<newline>a`, `${\<newline>a}`). With `Lenient`, the end of the name and the start of the value of `NAME=value` and `NAME+=value` are placed from the `=` in the source (`find_program_byte`), past the escaped newlines, null bytes and gaps that `rune` removes (`Bash_source.rune_end_before`, `next_rune`); with `Upstream`, they are the offsets in the value added to the start of the literal, as upstream computes them (`a=\<newline>b` has its value at offset 2). The value after `a[i]=` and `a[i]+=` is placed from the source with `Lenient`, and with `Upstream` one byte after the `+` and the `=`, as upstream places it. With `Lenient`, the subscript of `a[i]=` starts at the `[` in the source, which upstream places one byte after the start of the name. |
| `Assign` | positions | `eq_pos` is the token of `=` or `+=`, unset when the assignment is naked; upstream has no position for it. `assign` takes it from the source like the name. |
| `SglQuoted` | positions | `Value` is a `string wrap`, whose token covers the bytes between the quotes. |
| `Parse`, `stmts`, `recoverError` | errors | with `Lenient`, the parse recovers (see Recovery), and `recover` records for each assumed token the error that upstream reports without the recovery; the errors are returned in the order of the input. |
| `paramExp`, `isArithName`, `arithmExprValue`, `gotStmtPipe` | patterns | a metavariable is a name: the subscripted parameter of `${$X[1]}`, the operand of an assignment or of `++` and `--` in arithmetic (`(( $X = 1 ))`, `let $X=1`, the prefix `(( ++$X ))`), the name of a function (`$F() { ...; }`). |
| `Node` | patterns | `AST_bash.input_kind`, and the word parts `Ellipsis`, `Metavar`, `Named_ellipsis` and `Deep_ellipsis`, which only a pattern produces. |
| `Parser` | patterns | `is_pattern` holds when `input_kind` is `Pattern`; a metavariable name is one that `AST_generic.is_metavar_name` accepts, so that the library depends on `ast_generic`. Each addition below is marked `Pattern:` in the code, and only runs with `Pattern`. |
| `wordAnyNumber` | patterns | a word which is only the literal `...` is an `Ellipsis`. A `...` in a concatenation stays a literal, which the converter reads as an ellipsis. |
| `wordPart` | patterns | `$...X` is a `Named_ellipsis`; a short `ParamExp` without index whose name `X` makes `$X` a metavariable is a `Metavar` whose token covers `$X`; `<... word ...>`, a `RdrIn` followed by `...`, is a `Deep_ellipsis`. |
| `paramExpParameter` | patterns | in `${$X}` the parameter is the literal `$X`, with its dollar. |
| `hasValidIdent`, `assign`, `callExpr` | patterns | `$X=v` and `$X+=v` are assignments whose name is the literal `$X`, also as a declaration argument and after other assignments of a command. |
| `assign`, `gotStmtPipe`, `callExpr` | patterns | a value, a command name and an argument which are a whole `LitWord` `...` are an `Ellipsis` (`whole_word_part`). |
| `gotStmtPipe`, `callExpr` | patterns | a `RdrIn` which starts `<...` is a word, not a redirect. |
| `gotStmtPipe` | construction | the case `_LitWord` after `foo(` is `paren_function`, which a metavariable and (Lenient) a word as the name of a function share. |
| `loop` | patterns | a C-style header which is only `...` has no condition and no post statement. |
| `wordIter`, `bashFuncDecl` | patterns | the loop variable and the name after `function` can be a metavariable, as the literal `$X`. |
| `arithmExprValue` | patterns | a `...` is an `Ellipsis` word. |
| `callExpr` | patterns | a `}` after a statement which is a single ellipsis ends the statement, so that `{ ... }` is a block whose statement is the ellipsis. |
| `caseItems` | patterns | an ellipsis which neither `)` nor `|` follows is in place of case items (`case $X in ... esac`): a `Case_ellipsis` entry of `CaseClause.items`, which holds `Case_item`s otherwise, with the `;;` after it, if any; another case operator after it is an error (`Bash_pattern.case_ellipsis`). |
| `next` | patterns | in arithmetic, `...` is a `LitWord`, where upstream reads three `Period` tokens. |

## Tests

`make bash-parser-test` builds this directory and runs its tests.
The tests of the parser share `Unit_bash_helpers`: the parse of a string,
the nodes of its first command, `compact`, the printed form of a node
without tokens and without the fields which hold no value, to which a
test compares the tree. The tests of patterns run with both
strictnesses.
