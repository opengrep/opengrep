(* Tests of the recovery of Lenient: the statements which remain, the text
   which is skipped, and the errors and their order. *)

open AST_bash
open Unit_bash_helpers

let%test "echo a\nfi\necho b\n" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers src expected errors)
    [
      ("echo a\nfi\necho b\n", [ "echo a"; "echo b" ], 1);
      ("echo a; done; echo b\n", [ "echo a"; "echo b" ], 1);
      ("echo a\nfoo ) bar\necho b\n", [ "echo a"; "echo b" ], 1);
    ]

(* An operand of an and-or list or of a pipeline which fails is skipped up
   to the operator after it, and is an empty statement: the other operands
   remain, also in a subshell or a command substitution, whose [)] the [)]
   of the failed operand does not close. The control: a failed operand that
   no operator follows fails its statement. *)
let%test "a failed operand is skipped to its operator" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers src expected 1)
    [
      ("echo a && foo ( bar ) && echo b\n", [ "echo a &&  && echo b" ]);
      ("foo ( bar ) || echo b\n", [ " && echo b" ]);
      ("foo ( bar ) | echo b && echo c\n", [ " && echo b && echo c" ]);
      ("echo a | foo ( bar ) | echo b\n", [ "echo a &&  && echo b" ]);
      ("echo a && foo ( bar )\necho b\n", [ "echo a && "; "echo b" ]);
      ("foo ( bar )\necho b\n", [ "echo b" ]);
      ("(foo ( bar ) && echo b)\necho c\n", [ "?"; "echo c" ]);
      ("x=$(foo ( bar ) && echo b)\necho c\n", [ "x=$( && echo b)"; "echo c" ]);
    ]

(* The control: a parenthesis after a word whose content is not words opens
   nothing, so that the [)] of the enclosing group, a case operator, a
   heredoc operator or a comment after it is read. *)
let%test "a parenthesis after a word whose content is not words" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers src expected 1)
    [
      ("(echo a; foo ( ; echo b)\necho c\n", [ "?"; "echo c" ]);
      ( "case x in a) foo ( b ;; c) echo c ;; esac\necho d\n",
        [ "case  | echo c"; "echo d" ] );
      ( "foo ( cat <<EOF ) && echo a\nrm x\nEOF\necho c\n",
        [ " && echo a"; "echo c" ] );
      ("(foo ( # ) ; echo b\necho c)\necho d\n", [ "?"; "echo d" ]);
      ("foo ( $'\\')' )\necho c\n", [ "echo c" ]);
      ("(foo ( a \\\n#) ; echo b\necho c)\necho d\n", [ "?"; "echo d" ]);
    ]

(* A parenthesis after a word whose content is words, quotes and escaped
   newlines is skipped with its content. *)
let%test "a parenthesis of words after a word is skipped" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers src expected 1)
    [
      ("(foo ( \"x)\" 'y)' ) && echo b)\necho c\n", [ "?"; "echo c" ]);
      ("(foo ( a \\\n b ) && echo b)\necho c\n", [ "?"; "echo c" ]);
    ]

(* As in bash, a [for] or [select] which no name follows on its line opens
   no loop: the statements of the next lines remain, and a later block is
   not read as the body of the loop. *)
let%test "echo a\nfor\necho b\nf() { echo c; }\necho d\n" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers src expected 1)
    [
      ( "echo a\nfor\necho b\nf() { echo c; }\necho d\n",
        [ "echo a"; "echo b"; "f{echo c}"; "echo d" ] );
      ( "echo a\nselect\necho b\n{ echo c; }\necho d\n",
        [ "echo a"; "echo b"; "{echo c}"; "echo d" ] );
    ]

(* The control: a [for] which a word follows opens its header, whose body
   is the block after it, so that no statement is read inside the block. *)
let%test "for {set i 0} {$i < 3} {incr i} {\necho b\n}\n" =
  recovers "echo a\nfor {set i 0} {$i < 3} {incr i} {\necho b\n}\necho c\n"
    [ "echo a"; "echo c" ] 1

let%test "echo a\n}\necho b\nesac\necho c\n)\necho d\n" =
  recovers "echo a\n}\necho b\nesac\necho c\n)\necho d\n"
    [ "echo a"; "echo b"; "echo c"; "echo d" ]
    3

(* The text skipped after an error is not read as statements: a heredoc
   body, and the rest of a construct which fails. *)
let%test "cat <<EOF; foo )\nbody line\necho notcmd\nEOF\necho after\n" =
  recovers "cat <<EOF; foo )\nbody line\necho notcmd\nEOF\necho after\n"
    [ "cat <<body line\necho notcmd\n"; "echo after" ]
    1

(* The array of an assignment which fails is skipped up to the [)] which
   closes it: no statement is read from its elements. The control: an
   array which does not close. *)
let%test "a failed array is skipped to its )" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers src expected 1)
    [
      ("a=(\n x\"()\"() y\n echo inside\n)\necho after\n", [ "echo after" ]);
      ( "declare -a a=(\n x\"()\"() y\n echo inside\n)\necho after\n",
        [ "echo after" ] );
      ("a+=(\n x\"()\"() y\n)\necho after\n", [ "echo after" ]);
      ("x=1 a=(\n (x) \n)\necho after\n", [ "echo after" ]);
      ("a=(\n x\"()\"() y\n echo inside\n", [ "echo inside" ]);
    ]

(* The [)] which a command substitution misses at the end of the input is
   a token at the start of the current token, [b], without text. *)
let%test "a recovered token holds no text" =
  match (parse Lenient "echo $(a b").file.stmts with
  | [
   {
     cmd =
       Some
         (CallExpr { args = [ _; { parts = [ CmdSubst { right; _ } ] } ]; _ });
     _;
   };
  ] -> (
      match Tok.loc_of_tok right with
      | Ok { str; pos } -> String.equal str "" && Int.equal pos.bytepos 9
      | Error _ -> false)
  | _ -> false

(* A failed statement is skipped at least up to its error, which the parse
   read as a part of it: its text is not read again as a statement, and its
   error is reported once. The control: an error before the newline. *)
let%test "a failed statement is skipped up to its error" =
  all_cases
    (fun ((src, expected, skipped) : string * string list * (int * int)) ->
      recovers src expected 1
      &&
      match (parse Lenient src).skipped with
      | [ { start; end_; _ } ] ->
          Int.equal start (fst skipped) && Int.equal end_ (snd skipped)
      | _ -> false)
    [
      (* the [$((] does not close: the statement extends to the end *)
      ("echo A\necho$(( B\necho 'C\necho D\n", [ "echo A" ], (7, 31));
      ("echo A\nfoo ) bar\necho D\n", [ "echo A"; "echo D" ], (7, 16));
    ]

let%test "foo ) <<EOF\necho notcmd\nEOF\necho after\n" =
  recovers "foo ) <<EOF\necho notcmd\nEOF\necho after\n" [ "echo after" ] 1

let%test "echo a\nfoo ) $(\necho notcmd\n)\necho after\n" =
  recovers "echo a\nfoo ) $(\necho notcmd\n)\necho after\n"
    [ "echo a"; "echo after" ] 1

let%test "echo a\nfoo ) \"\necho notcmd\n\"\necho after\n" =
  recovers "echo a\nfoo ) \"\necho notcmd\n\"\necho after\n"
    [ "echo a"; "echo after" ] 1

let%test "echo a\nfoo ) if x; then\necho notcmd\nfi\necho after\n" =
  recovers "echo a\nfoo ) if x; then\necho notcmd\nfi\necho after\n"
    [ "echo a"; "echo after" ] 1

(* A failure inside a compound command skips the statement only. *)
let%test "a failure inside a compound command" =
  recovers "echo a\nif x; then\n  bad ( syntax\n  echo inside\nfi\necho after\n"
    [ "echo a"; "if x then echo inside"; "echo after" ]
    1

let%test "f() {\n  bad ( x\n  echo inner\n}\necho after\n" =
  recovers "f() {\n  bad ( x\n  echo inner\n}\necho after\n"
    [ "f{echo inner}"; "echo after" ]
    1

let%test "case x in\n a) foo ) bar;;\n b) echo b;;\nesac\necho after\n" =
  recovers "case x in\n a) foo ) bar;;\n b) echo b;;\nesac\necho after\n"
    [ "case  | echo b"; "echo after" ]
    1

(* The bodies of the heredocs pending before a failed statement
   are read after its first newline. *)
let%test "cat <<EOF; echo \"a\nb\" ) ; echo c\nbody\nEOF\necho d\n" =
  recovers_to "cat <<EOF; echo \"a\nb\" ) ; echo c\nbody\nEOF\necho d\n"
    [ "cat <<body\n"; "echo c"; "echo d" ]
    1

let%test "cat <<EOF; foo )\nbody $(rm -rf x)\nEOF\necho c\n" =
  recovers_to "cat <<EOF; foo )\nbody $(rm -rf x)\nEOF\necho c\n"
    [ "cat <<body $(rm -rf x)\n"; "echo c" ]
    1

(* The bodies of the heredocs opened in a failed statement are
   skipped. *)
let%test "foo <<X ) ; echo c\nxbody\nX\necho d\n" =
  recovers_to "foo <<X ) ; echo c\nxbody\nX\necho d\n" [ "echo c"; "echo d" ] 1

(* [<<] in arithmetic is no heredoc. *)
let%test "[<<] in arithmetic is no heredoc" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("echo $((1<<2)) )\necho b\necho c\n", [ "echo b"; "echo c" ], 1);
      ("x=$((1<<2)) foo )\necho b\n", [ "echo b" ], 1);
      ("x=$((1<<2)) foo\necho b\n", [ "foo"; "echo b" ], 0);
    ]

(* ANSI-C quotes. *)
let%test "echo $'it\\'s' )\necho b\necho c\n" =
  recovers_to "echo $'it\\'s' )\necho b\necho c\n" [ "echo b"; "echo c" ] 1

let%test "echo 'it' )\necho b\n" =
  recovers_to "echo 'it' )\necho b\n" [ "echo b" ] 1

(* '#' in a parameter expansion is no comment. *)
let%test "'#' in a parameter expansion is no comment" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("echo ${#a} )\necho b\necho c\n", [ "echo b"; "echo c" ], 1);
      ("echo ${a#b} )\necho b\n", [ "echo b" ], 1);
      ("echo a #b )\necho b\n", [ "echo a"; "echo b" ], 0);
    ]

(* Operators which hold '&'. *)
let%test "Operators which hold '&'" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("echo a ) >&2\necho b\n", [ "echo b" ], 1);
      ("echo a ) &>/dev/null\necho b\n", [ "echo b" ], 1);
      ("foo ) |& cat\necho b\n", [ " && cat"; "echo b" ], 1);
      ("foo ) ;& cat\necho b\n", [ "echo b" ], 1);
      ("foo ) && rm x\necho b\n", [ " && rm x"; "echo b" ], 1);
      ("a && b )\necho c\n", [ "a && "; "echo c" ], 1);
      ("foo ) & echo b\n", [ "echo b" ], 1);
    ]

(* ]] closes a test in any position. *)
let%test "[[ a == b ]] && foo )\necho b\necho c\n" =
  recovers_to "[[ a == b ]] && foo )\necho b\necho c\n"
    [ "? && "; "echo b"; "echo c" ]
    1

(* A case pattern which is a reserved word opens nothing. *)
let%test "case x in\n a b) echo;;\n if) echo;;\nesac\necho c\n" =
  recovers_to "case x in\n a b) echo;;\n if) echo;;\nesac\necho c\n"
    [ "echo c" ] 1

(* '{' opens a block in command position only. *)
let%test "echo { )\necho b\necho c\n" =
  recovers_to "echo { )\necho b\necho c\n" [ "echo b"; "echo c" ] 1

let%test "{ foo )\necho b\n}\necho c\n" =
  recovers_to "{ foo )\necho b\n}\necho c\n" [ "{echo b}"; "echo c" ] 1

(* A list whose statements failed is empty, without a recovered
   statement. *)
let%test "if [[ a ]]; then echo ) ; fi\necho b\n" =
  recovers_to "if [[ a ]]; then echo ) ; fi\necho b\n"
    [ "if ? then "; "echo b" ] 1

(* Each of many errors on one line is reported. *)
let%test "many errors on one line" =
  Int.equal (List.length (parse Lenient (repeated 1_000 ");")).errors) 1_000

(* The location of an error ends at the next error in the same word. *)
let%test "errors in one word" =
  let _, errors = Parse_bash.parse_source Program (source ");););") in
  List.equal String.equal
    (List.map (fun (e : Parse_bash.error) : string -> e.loc.str) errors)
    [ ");"; ");"; ");" ]
  || (Printf.eprintf "got [%s]\n"
        (String.concat ", "
           (List.map
              (fun (e : Parse_bash.error) : string -> e.loc.str)
              errors));
      false)

(* A statement of the top-level list that nests too deeply fails alone: the
   statements before and after it remain. *)
let%test "a top-level statement nested too deeply" =
  let deep =
    "a" ^ repeated (Bash_parser_state.max_nesting + 1) " && a" ^ "\n"
  in
  recovers_to ("echo a\n" ^ deep ^ "echo b\n") [ "echo a"; "echo b" ] 1

(* A word nested too deeply fails its statement, which the recovery skips
   as it skips a word that fails. *)
let%test "a word nested too deeply" =
  let n = Bash_parser_state.max_nesting + 1 in
  let deep = "echo " ^ repeated n "$(echo " ^ "x" ^ repeated n ")" ^ "\n" in
  recovers_to ("echo a\n" ^ deep ^ "echo b\n") [ "echo a"; "echo b" ] 1

(* Inside a construct, a nesting too deep fails the enclosing top-level
   statement only. *)
let%test "a nested statement nested too deeply" =
  let deep =
    "{ a" ^ repeated (Bash_parser_state.max_nesting + 1) " && a" ^ "; }\n"
  in
  recovers_to ("echo a\n" ^ deep ^ "echo b\n") [ "echo a"; "echo b" ] 1

(* An unterminated quote or parenthesis ends at the end of the input, as
   upstream's recovery of a missing token assumes. *)
let%test "an unterminated quote or parenthesis ends at the end of the input" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers src expected errors)
    [
      ("echo a\necho \"unterminated\necho b\n", [ "echo a"; "echo ?" ], 1);
      ("echo a\necho 'unterminated\necho b\n", [ "echo a"; "echo ?" ], 1);
      ("echo a\n( echo b\necho c\n", [ "echo a"; "?" ], 1);
      ("echo a\nif x; then\n  echo b\n", [ "echo a"; "if x then echo b" ], 1);
    ]

(* An unterminated heredoc ends at the end of the input, as in bash. *)
let%test "echo a\ncat <<EOF\nbody\n" =
  recovers_to "echo a\ncat <<EOF\nbody\n" [ "echo a"; "cat <<body\n" ] 0

(* Upstream stops at the first error. *)
let%test "Upstream stops at the first error" =
  match parse Upstream "echo a\nfi\necho b\n" with
  | { errors = [ _ ]; file = { stmts = [] }; _ } -> true
  | _ -> false

(* A closer which the enclosing list does not accept is skipped, and
   reported once. *)
let%test "a closer which the enclosing list does not accept" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("if x; then foo ); echo b; fi\n", [ "if x then echo b" ], 1);
      ("{ foo ); echo b; }\n", [ "{echo b}" ], 1);
      ("f() {\n foo )\n echo b\n}\n", [ "f{echo b}" ], 1);
      ("( foo ; echo b )\n", [ "?" ], 0);
    ]

(* With the recovery of missing tokens exhausted, a failed statement which
   holds compound commands is skipped up to its end. *)
let exhausted : string = repeated Bash_parser.max_recovered_errors "x >;\n"

let recovers_tail (src : string) (expected : string list) : bool =
  let got = List.map stmt_text (parse Lenient (exhausted ^ src)).file.stmts in
  let tail = List.drop (List.length got - List.length expected) got in
  List.equal String.equal tail expected
  ||
  (Printf.eprintf "%S: got [%s]\n" src (String.concat ", " tail);
   false)

let%test "a statement with compound commands after the recovery is exhausted" =
  List.for_all
    (fun (src : string) -> recovers_tail src [ "x"; "echo after" ])
    [
      "function f() { a; echo inner; } > ;\necho after\n";
      "coproc foo { a; echo inner; } > ;\necho after\n";
      "coproc { a; echo inner; } > ;\necho after\n";
      "for ((;;)) { a; } > ;\necho after\n";
      "for x in a; { a; } > ;\necho after\n";
      "echo \"${a:-{}\" > ;\necho after\n";
    ]

(* The heredocs: their delimiters are those of the parse. *)
let%test "heredoc delimiters in skipped statements" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("a[1<<2]=x foo )\necho b\necho c\n", [ "echo b"; "echo c" ], 1);
      ("a=([1<<2]=x) foo )\necho b\n", [ "echo b" ], 1);
      ("cat <<$'EOF' )\nbody\nEOF\necho b\n", [ "echo b" ], 1);
      ("cat <<E\\\nOF )\nbody\nEOF\necho b\n", [ "echo b" ], 1);
    ]

(* [((] which closes with [))] is arithmetic, nested subshells
   otherwise. *)
let%test "((echo a) ; bad ) ; echo b )\necho c\n" =
  recovers_to "((echo a) ; bad ) ; echo b )\necho c\n" [ "?"; "echo c" ] 1

let%test "(( a b )) )\necho c\n" =
  recovers_to "(( a b )) )\necho c\n" [ "?"; "echo c" ] 1

let%test "foo ) && ((echo a) ; b\n echo x ) ; c\necho d\n" =
  recovers_to "foo ) && ((echo a) ; b\n echo x ) ; c\necho d\n"
    [ " && ?"; "c"; "echo d" ]
    1

let%test "foo ) && (( a\n b )) ; c\necho d\n" =
  recovers_to "foo ) && (( a\n b )) ; c\necho d\n" [ " && ?"; "c"; "echo d" ] 1

(* In a command substitution, the [)] ends a failed statement also when a
   compound command in it is not closed. *)
let%test "x=$()" =
  List.for_all
    (fun (src : string) -> recovers_tail src [ "x=$()"; "echo after" ])
    [
      "x=$(if a; then b > ; )\necho after\n"; "x=$(while a > ; )\necho after\n";
    ]

let%test "x=$( (if a; then b > ; ) )\necho after\n" =
  recovers_tail "x=$( (if a; then b > ; ) )\necho after\n"
    [ "x=$(?)"; "echo after" ]

(* The control: a newline after a complete statement ends it. *)
let%test "a ) && b\nc\necho d\n" =
  recovers_to "a ) && b\nc\necho d\n" [ " && b"; "c"; "echo d" ] 1

(* A heredoc operator whose word the recovery assumed reads no body. *)
let%test "cat << ;echo b\necho c\n\necho d\n" =
  recovers_to "cat << ;echo b\necho c\n\necho d\n"
    [ "cat"; "echo b"; "echo c"; "echo d" ]
    1

let%test "if x; then cat <<\nfi\necho c\nfi\n\necho d\n" =
  recovers_to "if x; then cat <<\nfi\necho c\nfi\n\necho d\n"
    [ "if x then cat"; "echo c"; "echo d" ]
    2

(* A skipped statement carries the offsets of the text that the recovery
   skipped: from its first byte to its separator, or to the last byte
   before the newline or the token which ends it. *)
let%test "skipped ranges" =
  all_cases
    (fun ((src, expected) : string * (int * int) list) ->
      let got =
        List.map
          (fun ({ start; end_; _ } : Bash_parser_state.skipped) ->
            (start, end_))
          (parse Lenient src).skipped
      in
      offsets_list_equal got expected
      ||
      (Printf.eprintf "%S: %s\n" src
         (String.concat " "
            (List.map
               (fun ((a, b) : int * int) -> Printf.sprintf "%d-%d" a b)
               got));
       false))
    [
      ("foo ) bar\necho b\n", [ (0, 9) ]);
      ("foo ) bar ; echo b\n", [ (0, 11) ]);
      ("{ foo ) bar\n}\n", [ (2, 11) ]);
      ("echo a\nfoo ) &&\n bar\necho b\n", [ (7, 12) ]);
      (* a trailing escaped newline is not a part of the statement *)
      ("foo ) bar \\\n\necho b\n", [ (0, 9) ]);
      (* the control: an error which is recovered skips nothing *)
      ("echo \"a\n", []);
    ]

(* The recovery reads [<], [>], [(] and [)] in a test as operators of the
   test, and a [>] in the word of a case as a word. *)
let%test "the recovery in a test and in the word of a case" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("foo ) [[ a > ]]\necho b\n", [ "echo b" ], 1);
      (* after the test, [;] ends the statement *)
      ("foo ) [[ ( -n a ) && ]] ; echo in )\necho after\n", [ "echo after" ], 2);
      ("foo ) ( case > in a) b;; esac )\necho after\n", [ "echo after" ], 1);
      (* the control: a redirect after the test *)
      ("foo ) [[ a ]] > f\necho b\n", [ "echo b" ], 1);
    ]

(* A word which does not parse is skipped up to the close of the group
   that its first token opens, so that no statement is read inside it. *)
let%test "a failing word is skipped up to its close" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("foo ) $(a && ; rm -rf x; )\necho after\n", [ "echo after" ], 1);
      ("foo ) ${a b; rm x; }\necho after\n", [ "echo after" ], 1);
      ("foo ) `a && ; rm x`\necho after\n", [ "echo after" ], 1);
      ("foo ) <(a && ; rm x)\necho after\n", [ "echo after" ], 1);
      (* the control: a group which does not close is one token *)
      ("foo ) $(a && \necho after\n", [], 1);
    ]

(* The errors are in the order of the input, also when the recovery from an
   inner one ends before an outer one is found. *)
let%test "the errors are in the order of the input" =
  all_cases
    (fun (src : string) ->
      let positions =
        List.map Bash_parser_state.error_pos (parse Lenient src).errors
      in
      List.equal Int.equal positions (List.sort Int.compare positions)
      && List.length positions > 1)
    [ "{ echo a\nfoo >\necho b\n"; "if > then\n  foo\nfi\necho b\n" ]

(* A fallback inside a command substitution in a heredoc body does not read
   past the end of the body. *)
let%test "a fallback in a command substitution in a heredoc body" =
  recovers_to "cat <<EOF\n$(echo ${a b\nEOF\necho })\necho c\n"
    [ "cat <<$(echo ${a b\n"; "echo c" ]
    1
