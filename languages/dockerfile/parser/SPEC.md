# Behaviour of the Dockerfile front end of `docker build`

This document specifies, as observable behaviour, how the Dockerfile front
end of BuildKit (release `dockerfile/1.29.0`, the parser used by
`docker build`) reads a Dockerfile into instructions. It describes inputs
and results only, not how any program computes them, and contains no code
of BuildKit. Its author had read BuildKit's parser; the parser in this
directory was implemented from this document, black-box testing and
Docker's documentation by a party that had not. Every example below was
checked against the results of BuildKit's parser (section 11).

Terms: a *byte* is an octet of the input. A *rune* is a Unicode code point
decoded from UTF-8. *Unicode whitespace* is the set: U+0009 to U+000D,
U+0020, U+0085, U+00A0, U+1680, U+2000 to U+200A, U+2028, U+2029, U+202F,
U+205F, U+3000. *ASCII blank* is the set: tab, vertical tab, form feed,
carriage return, space (not newline). The *escape character* is `\` unless
the `escape` directive sets it to a backquote.

## 1. Physical lines

1. A UTF-8 byte-order mark (EF BB BF) at the very start of the input is
   removed.
2. The input is divided into physical lines at each `\n`. The last line may
   lack a `\n`. A physical line is numbered from 1.
3. Before anything else is done with a physical line, every trailing `\r`
   and `\n` byte is removed from its end (so `a\r\r\n` becomes `a`).
4. A physical line of more than 65535 bytes before its `\n` (carriage
   returns and a leading byte-order mark count) is an error, "dockerfile
   line greater than max allowed size of 65535". The instructions read
   before that line are still returned. Inside a continuation, the first
   65536 bytes of such a line end the instruction, and the error is located
   at the last line read.

## 2. Parser directives

1. Directives are recognised only at the top of the file. Each physical line
   from the first is examined in turn; directive recognition stops for good
   at the first line that is not a directive (see 3). The lines examined are
   the physical lines with leading Unicode whitespace removed.
2. A directive line is `#`, optional whitespace, a name made of an ASCII
   letter followed by ASCII letters or digits, optional whitespace, `=`,
   optional whitespace, and a non-empty value; trailing whitespace of the
   value is not part of it. The name is case-insensitive. Only the names
   `syntax`, `escape` and `check` are directives.
3. A line is not a directive (and recognition stops) when it does not start
   with `#` (this includes an empty line and an instruction), when it does
   not have the form above, or when its name is not one of the three.
   Examples: a first line `#!/usr/bin/env docker` stops recognition, so a
   following `# escape=`\`` is a plain comment. `# foo=bar` stops
   recognition.
4. A second directive with the same name is an error, "only one <name>
   parser directive can be used" (`<name>` lowercase).
5. The `escape` directive's value must be exactly one backquote or one
   backslash; otherwise it is an error, "invalid escape token '<value>' does
   not match ` or \". The escape character takes effect for the lines that
   follow.
6. A directive line is otherwise a comment (section 3).
7. Errors of directives are located at the number of the directive's line
   minus one (the first line gives line 0).

## 3. Comments and empty lines

1. A physical line whose first byte that is not Unicode whitespace is `#` is
   a comment line, ignored entirely. This holds for a line that would start
   an instruction and for a line inside a continuation (section 4); a
   comment line inside a continuation does not end the continuation.
2. A line that is empty or only whitespace is ignored where an instruction
   would start. Inside a continuation it is skipped and does not end the
   continuation; the instruction then gets the warning "Empty continuation
   line found in: <logical line>".
3. `#` elsewhere is an ordinary character: `RUN echo # hi` has the
   argument `echo # hi`.
4. Lines of a here-document body (section 9) are never comments.

## 4. Line continuation and logical lines

1. A line *continues* when it ends with the escape character followed only
   by spaces and tabs, and either the escape character is the whole content
   of the line before those blanks, or the character before it is not the
   escape character. So `RUN echo \\` (the escape character itself escaped)
   does not continue, and neither does a line ending in three escape
   characters.
2. When a line continues, the final escape character and the blanks after
   it are removed; the rest of the line, including blanks before the escape
   character, is kept.
3. The first physical line of an instruction has its leading Unicode
   whitespace removed. The following physical lines of a continuation keep
   their leading whitespace.
4. A logical line is the first line, continued by appending each following
   physical line (directly, with no separator) after removing its
   continuation, until a line that does not continue or the end of the
   input. Comment lines and empty lines in between are skipped (section 3).
   Example: `RUN echo a \`, `  # c`, ``, `  b` give `RUN echo a   b`.
5. A continuation that reaches the end of the input ends the logical line
   there: `RUN echo \` at the end of the file gives `RUN echo `.
6. A line that is only the escape character (and blanks) continues and
   contributes nothing. Where an instruction would start, it starts a
   logical line made of the lines after it: `\` / `RUN x` is one
   instruction `RUN x` spanning both lines. `RUN \` / `\` / `  b` is one
   instruction `RUN` with the argument `b`.
7. An instruction spans from its first physical line to the last physical
   line read for it: the last line of its logical line, or the terminator
   line of its last here-document.

## 5. Instruction keyword and flags

1. The logical line is trimmed of Unicode whitespace at both ends. Its
   keyword is the text up to the first run of ASCII blanks; the rest after
   that run is the *argument text*. `FROM\u00a0a` has the keyword
   `FROM\u00a0a` and no argument text. The keyword is case-insensitive for
   dispatch; its text is kept as written (`run x` has keyword `run`).
2. Flags are read from the start of the argument text, byte by byte, with
   these rules. A byte is whitespace when it is tab, newline, vertical tab,
   form feed, carriage return, space, 0x85 or 0xA0 (so a byte 0xA0 inside a
   multi-byte UTF-8 character separates words).
   - Whitespace before a word is skipped. A word is a flag only if it starts
     with `--`; at the first word that does not, flag reading stops and
     the argument text continues from the start of that word.
   - A word that is exactly `--` ends flag reading; it is not a flag, and
     the argument text continues after it (then trimmed again).
   - Inside a flag word, `'` or `"` opens a quoted part that ends at the
     same quote character; the quote characters are removed; whitespace in
     a quoted part does not end the word. The escape character, inside or
     outside quotes, is removed and makes the next byte literal; an escape
     character at the end of the text is dropped (and ends a quoted part).
   - Each byte of a flag value is re-encoded as the UTF-8 encoding of the
     code point equal to the byte's value: `--chown=\u00e9` (bytes C3 A9)
     becomes the flag `--chown=\u00c3\u00a9`.
   - A word starting with a quote (`"--x=1"`) is not a flag.
   Examples: `--chown=a\ b c` gives the flag `--chown=a b` and argument
   text `c`; `--x="a b" c` gives `--x=a b`; `COPY -- --a b` gives no flags
   and arguments `--a`, `b`.
3. The argument text after the flags is trimmed of Unicode whitespace.

## 6. Arguments by instruction

The keyword, lowercased, selects the form of the arguments. An empty
argument text gives no arguments, in every form (unless stated). Argument
values below are exact strings; quotes are kept unless stated.

| Keyword | Form |
|---|---|
| `add`, `copy`, `volume` | JSON or list |
| `cmd`, `entrypoint`, `run`, `shell` | JSON or string |
| `expose`, `from` | list |
| `maintainer`, `stopsignal`, `user`, `workdir` | string |
| `arg` | names |
| `env`, `label` | pairs (names when an `--unset` flag is true) |
| `healthcheck` | type and command |
| `onbuild` | nested instruction |
| anything else | no arguments; one empty-string argument is returned |

- **String**: one argument, the argument text.
- **List**: the argument text split at runs of ASCII blanks (`EXPOSE 1\u00a02`
  is one argument).
- **JSON**: the argument text, with leading whitespace removed, starts with
  `[` and the whole text is one valid JSON value (JSON whitespace around it
  allowed), an array. If every element is a string, the arguments are the
  decoded strings (`\u0041` gives `A`; an unpaired surrogate gives U+FFFD)
  and the instruction is in JSON form; `[]` gives JSON form with no
  arguments. If the array is valid but an element is not a string (number,
  null, array, object), it is an error, "when using JSON array syntax,
  arrays must be comprised of strings only". If the text is not valid JSON
  (`["a"]x`, `["a",]`, `['a']`, `["a"] ["b"]`, `["a\xb"]`, an unclosed
  array), the instruction uses its other form.
- **JSON or string**: JSON if it applies, else string.
- **JSON or list**: JSON if it applies, else list (`COPY ["a", "b"] c`
  gives `["a",`, `"b"]`, `c`).
- **Names**: the argument text split into words (section 7); each word is
  an argument. `ARG a="b c" d` gives `a="b c"`, `d`.
- **Pairs**: the argument text split into words (section 7).
  - If the first word contains no `=`, it is the old form: the argument
    text is split at its first run of ASCII blanks into a key and a value
    (the value is everything after, as written); the arguments are key,
    value, and an empty string. A key without a value is an error, "ENV
    must have two arguments" or "LABEL must have two arguments".
  - Otherwise every word must contain `=` (else the error "Syntax error -
    can't find = in "<word>". Must be of the form: name=value", with the
    word quoted as a Go string literal). Each word is split at its first
    `=` into key and value; the arguments are, for each word, key, value,
    and `=`. Examples: `a=b=c` gives `a`, `b=c`, `=`; `=x` gives ``, `x`,
    `=`; `"a b"=c` gives `"a b"`, `c`, `=`.
  - An `--unset` flag is true when a flag is `--unset` or `--unset=v` with
    `v` not equal to `false` ignoring case; the first such flag decides.
- **Type and command**: the type is the argument text up to its first
  whitespace byte (as in 5.2), and the command is the rest after the
  whitespace that follows, read as JSON or string. Arguments: the type,
  then the command's arguments. `HEALTHCHECK NONE` gives `NONE`;
  `HEALTHCHECK --interval=5s CMD curl x` gives flag `--interval=5s` and
  arguments `CMD`, `curl x`; `HEALTHCHECK CMD ["a"]` gives `CMD`, `a` in
  JSON form.
- **Nested instruction**: the argument text is read as an instruction line
  (sections 5 and 6, without comments or continuations), which is the only
  argument. Its line numbers are 0. `ONBUILD` alone has no nested
  instruction. `ONBUILD ONBUILD RUN x` nests twice. Flags before the nested
  keyword belong to `ONBUILD` (`ONBUILD --x RUN y`).

## 7. Word splitting (names and pairs)

The argument text is read rune by rune.

1. Unicode whitespace outside quotes separates words; runs of it are
   skipped (`a\u2003b` gives two words).
2. `'` or `"` outside quotes opens a quoted part that ends at the same quote
   character. The quote characters stay in the word.
3. Outside quotes, the escape character and the rune after it are both kept
   in the word, and that rune does not separate or quote (`a\ b` is one
   word `a\ b`). An escape character at the end of the text is dropped
   (`ARG a\` gives `a`).
4. Inside double quotes, the escape character and the rune after it are both
   kept, and that rune does not close the quote; an escape character at the
   end of the text is dropped and closes the quoted part. Inside single
   quotes the escape character is an ordinary character.
5. An unclosed quote extends the word to the end of the text (no error).

## 8. Here-document markers

1. Only instructions whose keyword is `add`, `copy` or `run`, or an
   `onbuild` whose nested instruction is one of these, can have
   here-documents, and only when not in JSON form. The logical line must
   contain `<<`.
2. The whole logical line (keyword and flags included) is split into words
   by the rules below, which keep quote characters and escapes in the word
   text. In this section and in 8.4 the escape character is always `\`,
   whatever the `escape` directive says (with `# escape=``, `<<E\OF` has
   the name `EOF` and `<<E`OF` the name ``E`OF``). If the line cannot be
   split (an unclosed quote, or an expansion error in 2.4, for example
   `${x=y}`), the instruction has no here-documents, and the lines after it
   are read as instructions.
   1. Unicode whitespace outside quotes separates words. A `\` is kept,
      and the rune after it is kept and does not separate; a `\` at the end
      of the line is kept.
   2. `'...'` is kept as written, including its quotes; inside it nothing is
      special.
   3. `"..."` is kept as written, including its quotes; inside it, a `\`
      followed by `"`, `$` or `\` keeps both (and the second does not close
      the quote or start an expansion), another `\` is kept, a `\` before
      the end of the line is dropped, and `$` starts an expansion (2.4).
   4. `$` outside single quotes: `$` followed by a name (a run of Unicode
      letters, digits or `_`; a run of digits; or one of `@ * # ? - $ ! 0`)
      is kept as written; `$` followed by anything else is the text `$`.
      `${` must be followed by a name and then by `}` or by an operator:
      `-`, `+`, `?`, `#`, `%`, `/`, or `:` followed by any one character
      (`${x:=y}` is accepted). `${}`, `${{`, `${:`, `${` at the end,
      `${name` followed by any other character (`${x=y}`), `${name:#` and
      `${name:%` are errors. After the operator the text up to the matching
      `}` is read with the rules of this section (for `/`, up to `/` and
      then up to `}`); a missing `}` or `/` is an error. The expansion is
      kept as its text, except that for `-`, `+`, `?` (with or without
      `:`) a `\` inside it is removed and the next character kept. Whitespace inside the
      text of an expansion separates words (`${x:-a <<B}` gives the words
      `${x:-a` and `<<B}`).
   5. `<<` followed by spaces, tabs or carriage returns: the `<<` and those
      blanks are kept in the current word and do not separate it
      (`<< EOF` is one word). A single `<` is an ordinary character.
3. A word is a here-document marker when it is: optional ASCII digits (the
   file descriptor, default 0), `<<`, an optional `-` (chomp), optional
   whitespace, and a non-empty rest that contains no `<`. Examples: `<<EOF`,
   `3<<F`, `12<<-E`, `<< EOF`, `<<EOF>out` (rest `EOF>out`), `<<E;` (rest
   `E;`). Not markers: `a<<EOF`, `"<<EOF"`, `<<`, `<<- EOF` (the `-` is not
   followed by the rest in the same word: `<<-` and `EOF` are two words).
4. The rest is split again into words, this time with quotes removed and
   escapes applied (a `\` removed and the next character literal; inside
   double quotes only before `"`, `$` or `\`). If that does not give exactly one word, the marker is not a
   here-document (`<<""` gives none). The word is the here-document's
   *name* (the terminator). `$X` stays `$X`.
5. The here-document *expands* when the rest contains no quote characters
   that the second split removes, that is when the number of `'` and `"`
   is the same in the name and in the rest: `<<"A"`, `<<B"C"D` (name
   `BCD`), `<<'E'` do not expand; `<<E\OF` (name `EOF`) and `<<$X` do.
6. The here-documents of an instruction are its markers in the order of the
   words.

## 9. Here-document bodies

1. The body of the first here-document starts at the physical line after the
   last line of the instruction's logical line; each next here-document's
   body starts after the previous one's terminator line.
2. A body line is the terminator when, with its trailing `\r` and `\n`
   removed and, for a chomp here-document, its leading tabs removed, it is
   exactly the name. Otherwise the line, with its line ending as in the
   input, is part of the body. Body lines are not comments and have no
   continuations. With CRLF line endings the body keeps `\r\n`.
3. The end of the input before the terminator is an error, "unterminated
   heredoc", located at the instruction's first line and the last line
   read.
4. The body is returned as read; chomp does not remove tabs from it
   (`<<-EOF`, `\tx`, `\tEOF` gives the body `\tx\n`).
5. An `onbuild` instruction's here-documents belong to the `onbuild`
   instruction itself.
6. Lines that follow a non-marker such as `echo a<<EOF` are instructions:
   `RUN echo a<<EOF`, `x`, `EOF` gives three instructions `RUN`, `x`, `EOF`
   (the last two of unknown keywords).

## 10. File-level results and errors

1. A file without any instruction is an error, "file with no instructions",
   located at the last line number.
2. Errors of an instruction (sections 6, 8, 9) are located at the
   instruction's first line through its last line read. An error stops the
   parse: no instruction is returned.
3. Results: for each instruction, its keyword as written, its flags, whether
   it is in JSON form, its arguments, its nested instruction, its
   here-documents (name, file descriptor, expands, chomp, body), its first
   and last physical line numbers, the logical line, and its warnings.

## 11. Checking

The examples of this document and the `Upstream` strictness of the parser
in this directory were checked against the results of BuildKit's parser,
run as a black box by a local tool that is not part of the repository. It
prints, for each file, the error (its first line and the line numbers it is
located at), the escape character, the warnings, and for each instruction
the keyword, flags, JSON form, arguments, nested instruction,
here-documents (name, file descriptor, expands, chomp, body), first and
last lines and logical line. For `env` and `label` the arguments are the
triples of section 6; for an unknown keyword they are one empty string.

## 12. Behaviour established by experiment

The implementation found the following by comparing results with the
black-box parser, where the sections above are silent.

1. Directives: after `#`, Unicode whitespace is skipped; elsewhere in a
   directive only tab, newline, form feed, carriage return and space are
   whitespace. A value made only of blanks is its last byte; an empty value
   is not a directive.
2. Keywords are lowercased by Unicode simple case mapping for dispatch, so
   U+0130 maps to `i` and U+212A to `k`.
3. Flags: `--""` ends flag reading, as `--` does; the comparison is made on
   the word after quote removal.
4. JSON: a number out of range (`1e999`) makes the text invalid, so the
   other form is used. Leading Unicode whitespace is skipped before `[`.
5. Names: a lone escape character at the end of the text gives no word.
   Invalid UTF-8 bytes become U+FFFD in word values.
6. Here-document markers: the first split of section 8.2 reads the logical
   line before it is trimmed; `<<` pairs are taken from left to right. In
   the second split (8.4), a leading byte-order mark is skipped, a trailing
   `\` is dropped, `$$` is a special parameter and `${x//p/r}` replaces all
   matches. The file descriptor saturates at 2^64 - 1.
7. A marker whose rest holds an operator expansion (`<<B${x-a}`) is not a
   here-document, without an error. A syntax error in a rest is the error
   "failed to process ..." only when the word comes from the text of an
   expansion; otherwise the marker is silently not a here-document.
8. In `RUN <<A ${z:-x <<B${x-a}}`, the parser accepts a marker whose name
   was not found by experiment; this input remains unexplained.
