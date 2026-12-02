(* Tests of the reading of Dockerfiles with [Upstream] strictness, which
   reads as docker build reads. Each rule of README.md has its tests,
   checked against docker build. An error is compared by its kind and the
   parts of the source it carries, which determine the text of the error
   of docker build, and not by its message. *)

open Dockerfile_tree
open Unit_dockerfile_helpers

let u = Upstream

(* Physical lines *)

let%test "a byte order mark at the start is removed" =
  pairs_equal (readings u "\xef\xbb\xbfFROM a\n") [ ("FROM", [ "a" ]) ]

let%test "trailing carriage returns are removed" =
  pairs_equal
    (readings u "FROM a\r\r\nRUN b\r\n")
    [ ("FROM", [ "a" ]); ("RUN", [ "b" ]) ]

let%test "a carriage return inside a line is kept" =
  strings_equal (args u "RUN a\rb\n") [ "a\rb" ]

let%test "the last line may lack a newline" =
  strings_equal (args u "RUN b") [ "b" ]

let%test "a line of 65535 bytes before its newline is read" =
  strings_equal
    (args u ("RUN " ^ String.make 65531 'x' ^ "\n"))
    [ String.make 65531 'x' ]

let%test "a longer line stops the reading, after the instructions before it" =
  let r = parse u ("FROM a\nRUN " ^ String.make 65532 'x' ^ "\nRUN c\n") in
  Int.equal (List.length r.instructions) 1
  &&
  match r.errors with
  | [ { kind = Line_too_long 65535; error_lines = 1, 1; _ } ] -> true
  | _ -> false

let%test "the carriage returns and the byte order mark count in the length" =
  let r1 = parse u ("FROM a\nRUN " ^ String.make 65531 'x' ^ "\r\n") in
  let r2 = parse u ("\xef\xbb\xbfRUN " ^ String.make 65529 'x' ^ "\n") in
  Int.equal (List.length r1.errors) 1 && Int.equal (List.length r2.errors) 1

let%test
    "a continuation that reaches a long line reads its first 65536 bytes as an \
     instruction" =
  match
    parse u ("FROM a\nRUN a \\\n" ^ String.make 70000 'x' ^ "\nRUN c\n")
  with
  | {
   instructions = [ _; run; long ];
   errors = [ { error_lines = 3, 3; _ } ];
   _;
  } ->
      strings_equal (argument_values run.arguments) [ "a" ]
      && Int.equal run.last_line 2
      && Int.equal (String.length long.keyword.value) 65536
  | _ -> false

let%test "a file whose first line is too long has no instructions" =
  match parse u (String.make 70000 'x') with
  | {
   errors = [ { kind = No_instructions; error_lines = 0, 0; _ } ];
   _;
  } ->
      true
  | _ -> false

(* Parser directives *)

let%test "the escape directive sets the escape character" =
  let r = parse u "# escape=`\nFROM a\nRUN a `\n b\n" in
  Char.equal r.escape '`'
  && strings_equal
       (argument_values (List.nth r.instructions 1).arguments)
       [ "a  b" ]

let%test
    "directive names are case-insensitive and blanks surround the equal sign" =
  Char.equal (parse u "#ESCAPE = `\nFROM a\n").escape '`'

let%test "Unicode whitespace after the hash is skipped" =
  Char.equal (parse u "#\xc2\xa0\x0bescape=`\nFROM a\n").escape '`'

let%test "a non-breaking space before the equal sign ends recognition" =
  Char.equal (parse u "# escape\xc2\xa0=`\nFROM a\n").escape '\\'

let%test "a directive after a comment is a comment" =
  Char.equal (parse u "# hi\n# escape=`\nFROM a\n").escape '\\'

let%test "a directive after an empty line is a comment" =
  Char.equal (parse u "\n# escape=`\nFROM a\n").escape '\\'

let%test "an unknown name ends recognition" =
  Char.equal (parse u "# foo=bar\n# escape=`\nFROM a\n").escape '\\'

let%test "a shebang ends recognition" =
  Char.equal (parse u "#!/usr/bin/env docker\n# escape=`\nFROM a\n").escape '\\'

let%test "an empty value is not a directive" =
  Char.equal (parse u "# escape=\n# escape=`\nFROM a\n").escape '\\'

let%test "a value of blanks is its last blank" =
  match error u "# escape=  \nFROM a\n" with
  | Invalid_escape " ", (0, 0) -> true
  | _ -> false

let%test "trailing non-ASCII whitespace stays in the value" =
  match error u "# escape=`\xc2\xa0\nFROM a\n" with
  | Invalid_escape "`\xc2\xa0", _ -> true
  | _ -> false

let%test "a second directive of a name is an error at the line before it" =
  match error u "# syntax=a\n# check=b\n# SYNTAX=c\nFROM a\n" with
  | Repeated_directive "syntax", (2, 2) -> true
  | _ -> false

let%test "an invalid escape token is an error" =
  match error u "# escape=x\nFROM a\n" with
  | Invalid_escape "x", (0, 0) -> true
  | _ -> false

(* Comments and empty lines *)

let%test "comment lines and indented comment lines are ignored" =
  pairs_equal
    (readings u "# a\n  # b\n\xc2\xa0# c\nFROM a\n")
    [ ("FROM", [ "a" ]) ]

let%test "a hash elsewhere is an ordinary character" =
  strings_equal (args u "RUN echo # hi\n") [ "echo # hi" ]

let%test "comment and empty lines inside a continuation are skipped" =
  let r = parse u "FROM a\nRUN echo a \\\n  # c\n\n  b\n" in
  strings_equal
    (argument_values (List.nth r.instructions 1).arguments)
    [ "echo a   b" ]
  && List.equal equal_warning r.warnings
       [ Empty_continuation_line "RUN echo a   b" ]

let%test "a comment line inside a continuation gives no warning" =
  List.is_empty (parse u "FROM a\nRUN a \\\n# c\nb\n").warnings

(* Continuations *)

let%test "an escaped escape character does not continue the line" =
  pairs_equal
    (readings u "FROM a\nRUN echo \\\\\nb\n")
    [ ("FROM", [ "a" ]); ("RUN", [ "echo \\\\" ]); ("b", [ "" ]) ]

let%test "three escape characters do not continue the line" =
  Int.equal (List.length (readings u "FROM a\nRUN a \\\\\\\nb\n")) 3

let%test "blanks after the escape character continue the line" =
  strings_equal (args u "RUN a \\ \t\n b\n") [ "a  b" ]

let%test "a continuation at the end of the input ends the line" =
  strings_equal (args u "RUN echo \\") [ "echo" ]

let%test "a lone escape character starts a logical line made of the next" =
  match instructions u "FROM a\n\\\nRUN x\n" with
  | [ _; i ] ->
      String.equal i.keyword.value "RUN"
      && Int.equal i.first_line 2 && Int.equal i.last_line 3
  | _ -> false

let%test "a lone escape character inside a continuation contributes nothing" =
  strings_equal (args u "RUN \\\n\\\n  b\n") [ "b" ]

let%test "a lone escape character at the end gives an empty instruction" =
  pairs_equal (readings u "FROM a\n\\\n") [ ("FROM", [ "a" ]); ("", [ "" ]) ]

let%test
    "the last line of a continuation that reaches the end is the last line read"
    =
  Int.equal (second u "RUN a \\\n# c\n").last_line 3

(* Keyword and flags *)

let%test "the keyword ends at the first run of ASCII blanks" =
  pairs_equal (readings u "FROM\xc2\xa0a\n") [ ("FROM\xc2\xa0a", [ "" ]) ]

let%test "the keyword keeps its case" =
  String.equal (second u "run x\n").keyword.value "run"

let%test "keywords are lowercased with the simple mapping of Unicode" =
  strings_equal (args u "HEALTHCHEC\xe2\x84\xaa CMD x\n") [ "CMD"; "x" ]
  && strings_equal (args u "MA\xc4\xb0NTAINER x\n") [ "x" ]

let%test "flags with escapes and quotes" =
  let i = second u "COPY --chown=a\\ b --x=\"c d\" e f\n" in
  strings_equal (flag_values i) [ "--chown=a b"; "--x=c d" ]
  && strings_equal (argument_values i.arguments) [ "e"; "f" ]

let%test "a double dash ends the flags" =
  strings_equal (args u "COPY -- --a b\n") [ "--a"; "b" ]

let%test
    "a flag that is a double dash after its quotes are removed ends the flags" =
  let i = second u "COPY --\"\" a b\n" in
  List.is_empty i.flags
  && strings_equal (argument_values i.arguments) [ "a"; "b" ]

let%test "a word that starts with a quote is not a flag" =
  strings_equal (args u "COPY \"--a\" b\n") [ "\"--a\""; "b" ]

let%test "each byte of a flag is re-encoded as UTF-8" =
  strings_equal
    (flag_values (second u "COPY --chown=\xc3\xa9 a b\n"))
    [ "--chown=\xc3\x83\xc2\xa9" ]

let%test "the byte 0xA0 inside a character ends a flag" =
  strings_equal
    (flag_values (second u "COPY --a=b\xc2\xa0c d\n"))
    [ "--a=b\xc3\x82" ]

(* Arguments *)

let%test "string form" = strings_equal (args u "MAINTAINER  a  b \n") [ "a  b" ]

let%test "list form splits at ASCII blanks only" =
  strings_equal (args u "EXPOSE 1\xc2\xa02 3\t4\n") [ "1\xc2\xa02"; "3"; "4" ]

let%test "JSON form with escapes and surrogates" =
  strings_equal
    (args u "RUN [\"\\u0041\", \"\\ud83d\\ude00\", \"\\ud800\"]\n")
    [ "A"; "\xf0\x9f\x98\x80"; "\xef\xbf\xbd" ]
  && Dockerfile_parser.is_json (second u "RUN []\n").arguments

let%test "an invalid JSON array is the other form" =
  List.for_all
    (fun (text : string) ->
      not (Dockerfile_parser.is_json (second u text).arguments))
    [
      "RUN [\"a\"]x\n";
      "RUN [\"a\",]\n";
      "RUN ['a']\n";
      "RUN [\"a\"] [\"b\"]\n";
      "RUN [\"a\\xb\"]\n";
      "RUN [\"a\"\n";
      "RUN [1e999]\n";
    ]

let%test "a JSON array with an element that is not a string is an error" =
  match error u "FROM a\nRUN [\"a\", 1]\n" with
  | Json_element_not_string, (2, 2) -> true
  | _ -> false

let%test "JSON or list" =
  strings_equal (args u "COPY [\"a\", \"b\"] c\n") [ "[\"a\","; "\"b\"]"; "c" ]

let%test "leading Unicode whitespace before a JSON array" =
  Dockerfile_parser.is_json
    (second u "HEALTHCHECK CMD \xc2\xa0[\"a\"]\n").arguments

let%test "a keyword that is not an instruction has one empty argument" =
  strings_equal (args u "FOO --x a\n") [ "" ]

let%test "names keep quotes and escapes" =
  strings_equal (args u "ARG a=\"b c\" d\\ e\n") [ "a=\"b c\""; "d\\ e" ]

let%test "an escape character at the end of the names is dropped" =
  strings_equal (args u "ARG a\\\n") [ "a" ]

let%test "Unicode whitespace separates names" =
  strings_equal (args u "ARG a\xe2\x80\x83b\n") [ "a"; "b" ]

let%test "an unclosed quote extends the word" =
  strings_equal (args u "ARG a=\"b c\n") [ "a=\"b c" ]

let%test "pairs are split at their first equal sign" =
  strings_equal
    (args u "ENV a=b=c =x \"a b\"=c\n")
    [ "a"; "b=c"; "="; ""; "x"; "="; "\"a b\""; "c"; "=" ]

let%test "the old form of a pair" =
  strings_equal (args u "ENV a b  c\n") [ "a"; "b  c"; "" ]

let%test "a key without a value is an error" =
  match error u "FROM a\nENV a\n" with
  | Key_without_value "ENV", (2, 2) -> true
  | _ -> false

let%test "a word without an equal sign among pairs is an error" =
  match error u "FROM a\nLABEL a=b \"c\xc3\xa9\\x\"\n" with
  | Pair_without_equal "\"c\xc3\xa9\\x\"", _ -> true
  | _ -> false

let%test "the unset flag selects the names" =
  strings_equal (args u "ENV --unset a b\n") [ "a"; "b" ]
  && strings_equal (args u "ENV --unset=FALSE a=b\n") [ "a"; "b"; "=" ]
  && strings_equal (args u "ENV --unset=0 a\n") [ "a" ]

let%test "health checks" =
  strings_equal
    (args u "HEALTHCHECK --interval=5s CMD curl x\n")
    [ "CMD"; "curl x" ]
  && strings_equal (args u "HEALTHCHECK NONE x\n") [ "NONE"; "x" ]
  && strings_equal (args u "HEALTHCHECK\n") []
  && strings_equal (args u "HEALTHCHECK CMD\xc2\xa0x\n") [ "CMD\xc2"; "x" ]
  && Dockerfile_parser.is_json (second u "HEALTHCHECK CMD [\"a\"]\n").arguments

let%test "nested instructions and their flags" =
  match second u "ONBUILD --x ONBUILD RUN y\n" with
  | {
   flags = [ { value = "--x"; _ } ];
   arguments = Nested ({ arguments = Nested run; _ } as inner);
   _;
  } ->
      String.equal inner.keyword.value "ONBUILD"
      && strings_equal (argument_values run.arguments) [ "y" ]
      && Int.equal inner.first_line 0
  | _ -> false

(* Here-document markers *)

let%test "here-document markers and names" =
  let names (line : string) : string list =
    List.map
      (fun (h, _, _, _, _) -> h)
      (here_documents u (line ^ "\nA\nB\nEOF\n"))
  in
  strings_equal (names "RUN <<A <<B") [ "A"; "B" ]
  && strings_equal (names "RUN << A") [ "A" ]
  && strings_equal (names "RUN a<<A") []
  && strings_equal (names "RUN \"<<A\"") []
  && strings_equal (names "RUN <<- A") []
  && strings_equal (names "RUN <<\"\"") []

let%test "the descriptor, the chomp and the expansion of a here-document" =
  match here_documents u "RUN 3<<-'A' <<B\"\"\n\tx\n\tA\ny\nB\n" with
  | [ ("A", "3", false, true, "\tx\n"); ("B", "", false, false, "y\n") ] -> true
  | _ -> false

let%test "a backslash escapes in a name whatever the escape character" =
  match here_documents u "RUN <<E\\OF\nx\nEOF\n" with
  | [ ("EOF", _, true, _, _) ] -> true
  | _ -> false

let%test "a line that does not split has no here-documents" =
  pairs_equal
    (readings u "FROM a\nRUN <<A ${x=y}\nA\n")
    [ ("FROM", [ "a" ]); ("RUN", [ "<<A ${x=y}" ]); ("A", [ "" ]) ]

let%test "whitespace in an expansion separates words" =
  strings_equal
    (List.map
       (fun (h, _, _, _, _) -> h)
       (here_documents u "RUN <<A ${x:-a <<B}\nA\nB}\n"))
    [ "A"; "B}" ]

let%test "a name in an expansion whose quote does not close is an error" =
  match error u "FROM a\nRUN <<A ${x:-\"a <<B\"}\nA\n" with
  | Marker_rest ("B\"}", Unclosed_double_quote), (2, 2) -> true
  | _ -> false

let%test "a name is read after a byte order mark" =
  match here_documents u "RUN <<\xef\xbb\xbfA\nA\n" with
  | [ ("A", _, _, _, _) ] -> true
  | _ -> false

let%test "the blanks at the end of the logical line stay in the last word" =
  match instructions u "# escape=`\nFROM a\nCOPY /d <<'A'\\\nA\nA \n" with
  | [ _; { here_documents = [ { name = "A"; _ } ]; _ }; _ ] -> (
      match instructions u "# escape=`\nFROM a\nCOPY /d <<'A'\\ \nA\nA \n" with
      | [ _; { here_documents = [ { name = "A "; _ } ]; _ } ] -> true
      | _ -> false)
  | _ -> false

let%test "here-documents of ONBUILD belong to it" =
  match second u "ONBUILD RUN <<A\nx\nA\n" with
  | {
   here_documents = [ { name = "A"; _ } ];
   arguments = Nested { here_documents = []; _ };
   _;
  } ->
      true
  | _ -> false

let%test "JSON form and other instructions have no here-documents" =
  pairs_equal
    (readings u "FROM a\nCMD <<A\nA\n")
    [ ("FROM", [ "a" ]); ("CMD", [ "<<A" ]); ("A", [ "" ]) ]

(* Here-document bodies *)

let%test "bodies keep their line endings and are not comments" =
  match here_documents u "RUN <<A\r\n# x\r\nA\r\n" with
  | [ ("A", _, _, _, "# x\r\n") ] -> true
  | _ -> false

let%test "a chomp terminator may be indented with tabs only" =
  match here_documents u "RUN <<-A\n\tx\n \tA\nA\n" with
  | [ ("A", _, _, true, "\tx\n \tA\n") ] -> true
  | _ -> false

let%test "an unterminated here-document is an error" =
  match error u "FROM a\nRUN <<EOF\nx\n" with
  | Unterminated_here_document, (2, 3) -> true
  | _ -> false

let%test "an instruction ends at the terminator of its last here-document" =
  Int.equal (second u "RUN <<A <<B\na\nA\nb\nB\n").last_line 6

(* File-level errors *)

let%test "a file without instructions is an error at its last line" =
  match error u "# only\n\n" with
  | No_instructions, (2, 2) -> true
  | _ -> false

let%test "an error of an instruction stops the parse" =
  List.is_empty (parse u "FROM a\nENV a\nRUN b\n").instructions
