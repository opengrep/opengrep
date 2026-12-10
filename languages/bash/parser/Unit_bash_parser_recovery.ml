(* Tests of the recovery of Lenient: the statements which remain, the text
   which is skipped, the errors and their order, and the linear time of the
   parse. *)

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
      ("foo ) |& cat\necho b\n", [ "echo b" ], 1);
      ("foo ) ;& cat\necho b\n", [ "echo b" ], 1);
      ("foo ) && rm x\necho b\n", [ "echo b" ], 1);
      ("a && b )\necho c\n", [ "echo c" ], 1);
      ("foo ) & echo b\n", [ "echo b" ], 1);
    ]

(* ]] closes a test in any position. *)
let%test "[[ a == b ]] && foo )\necho b\necho c\n" =
  recovers_to "[[ a == b ]] && foo )\necho b\necho c\n" [ "echo b"; "echo c" ] 1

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

(* Many errors on one line are recovered in linear time. *)
let%test "many errors on one line" =
  Int.equal (List.length (parse Lenient (repeated 1_000 ");")).errors) 1_000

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
    [ "c"; "echo d" ] 1

let%test "foo ) && (( a\n b )) ; c\necho d\n" =
  recovers_to "foo ) && (( a\n b )) ; c\necho d\n" [ "c"; "echo d" ] 1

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
  recovers_to "a ) && b\nc\necho d\n" [ "c"; "echo d" ] 1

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
      ("echo a\nfoo ) &&\n bar\necho b\n", [ (7, 20) ]);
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

(* Linear time: the parse of each input of size [n] and of twice the size
   takes a time linear in the size (see [linear]). The nested constructs
   which fail are read again a bounded number of times, the groups which do
   not close are read once, and the nesting limit ends the parse at once. *)
let nested (n : int) (prefix : string) (open_ : string) (inner : string)
    (close : string) : string =
  prefix ^ repeated n open_ ^ inner ^ repeated n close ^ "\n"

(* [open_] and [close] around [:], [n] times *)
let wrapped (n : int) (open_ : string) (close : string) : string =
  nested n "" open_ ":" close

let linear_inputs :
    (string * Bash_parser_state.strictness * (int -> Bash_source.t) * int) list
    =
  let text (f : int -> string) (n : int) : Bash_source.t = source (f n) in
  let repeated_text (s : string) : int -> Bash_source.t =
    text (fun (n : int) -> repeated n s)
  in
  [
    ("many errors on one line", Lenient, repeated_text ");", 3125);
    ( "blanks after expansions in a regular expression",
      Lenient,
      text (fun (n : int) -> "[[ x =~ (" ^ repeated n "$a " ^ ") ]]\n"),
      312 );
    ( "nested case statements in command substitutions",
      Lenient,
      repeated_text "$( case y in ",
      25 );
    ( "nested case subjects in command substitutions",
      Lenient,
      repeated_text "$( case y ",
      50 );
    ( "nested subscripts in command substitutions after an assignment",
      Lenient,
      text (fun (n : int) -> "x=1 " ^ repeated n "a[$(" ^ repeated n ")]"),
      62 );
    ( "nested subscripts in command substitutions",
      Lenient,
      text (fun (n : int) -> repeated n "a[$(a[" ^ repeated n ")]"),
      62 );
    ( "newlines after expansions in a regular expression",
      Lenient,
      text (fun (n : int) -> "[[ x =~ (" ^ repeated n "$a\n" ^ ") ]]\n"),
      312 );
    ( "nested $((",
      Lenient,
      text (fun (n : int) -> nested n "echo " "$((" "a b" ""),
      125 );
    ( "nested subscripts in arrays",
      Lenient,
      text (fun (n : int) -> nested n "a=(" "[$((1" "x" ""),
      125 );
    ( "nested subscripts in expansions",
      Lenient,
      text (fun (n : int) -> nested n "echo ${a[" "$((1" "x" ""),
      125 );
    ( "nested assignments of substitutions",
      Lenient,
      text (fun (n : int) -> nested n "" "a[x]=$(" "if" ")"),
      125 );
    ("nested { after redirects", Lenient, repeated_text ">f { ", 500);
    ("nested if after redirects", Lenient, repeated_text ">f if ", 500);
    ("nested while after redirects", Lenient, repeated_text ">f while ", 500);
    ( "a long heredoc body, Upstream",
      Upstream,
      text (fun (n : int) ->
          "cat <<EOF\n" ^ repeated n "line of text $x\n" ^ "EOF\n"),
      2500 );
    ( "a long heredoc body",
      Lenient,
      text (fun (n : int) ->
          "cat <<EOF\n" ^ repeated n "line of text $x\n" ^ "EOF\n"),
      2500 );
    ( "nested $[",
      Lenient,
      text (fun (n : int) -> "echo " ^ repeated n "$[ a b " ^ repeated n "]"),
      500 );
    ( "nested $(( which close",
      Lenient,
      text (fun (n : int) -> "echo " ^ repeated n "$(( a b " ^ repeated n "))"),
      500 );
    ("a[x]=$(if) in sequence", Lenient, repeated_text "a[x]=$(if)\n", 500);
    ("$(( a b )) in sequence", Lenient, repeated_text "echo $(( a b ))\n", 500);
    ("let a+ b in sequence", Lenient, repeated_text "let a+ b\n", 500);
    ( "nested $(( ${a[ $[",
      Lenient,
      text (fun (n : int) -> "echo " ^ repeated n "$(( a b ${a[ $[ x y "),
      500 );
    ( "nested ${a[",
      Lenient,
      text (fun (n : int) -> "echo " ^ repeated n "${a[${a[" ^ "x"),
      500 );
    ( "nested $( (",
      Lenient,
      text (fun (n : int) -> "echo " ^ repeated n "$( ( a b "),
      500 );
    ("nested {", Lenient, repeated_text "{ a b; ", 500);
    ( "many segments",
      Lenient,
      (fun (n : int) -> gap_source (List.init n (fun (_ : int) -> "a=1 "))),
      2000 );
    ( "many segments of groups",
      Lenient,
      (fun (n : int) -> gap_source (List.init n (fun (_ : int) -> "$[ ${x ] "))),
      2000 );
    ("groups which do not close", Lenient, repeated_text "$[ ${x ] ", 1000);
    ("expansions which do not close", Lenient, repeated_text "echo ${x ", 1000);
    ("(( in sequence", Lenient, repeated_text "(( a b\n", 500);
    ("for (( in sequence", Lenient, repeated_text "for (( a b\n", 500);
    ("<(( in sequence", Lenient, repeated_text "echo <(( a b\n", 500);
    ("subscripts which do not close", Lenient, repeated_text "a[x\n", 500);
    ( "declarations which do not close",
      Lenient,
      repeated_text "declare a[x\n",
      500 );
    ( "array subscripts which do not close",
      Lenient,
      repeated_text "a=([x\n",
      500 );
    ( "nested subscripts which do not close",
      Lenient,
      text (fun (n : int) -> "a" ^ repeated n "a[" ^ "\n"),
      500 );
    ("(( without ))", Lenient, repeated_text "((\n", 500);
    ( "function names which continue",
      Lenient,
      repeated_text "function a[x\n",
      500 );
    ("f() in sequence", Lenient, repeated_text "f()\n", 500);
    ( "nested heredocs which do not end",
      Lenient,
      repeated_text "echo $(cat <<E\n",
      250 );
    ( "nesting deeper than the limit in quotes",
      Lenient,
      text (fun (n : int) ->
          "echo " ^ repeated n "\"$(" ^ "a" ^ repeated n ")\""),
      626 );
    ( "nesting deeper than the limit",
      Lenient,
      text (fun (n : int) -> "echo " ^ repeated n "$(" ^ "a" ^ repeated n ")"),
      1252 );
    ( "blocks which fail at every level",
      Lenient,
      text (fun (n : int) -> wrapped n "{ " "; } && foo )"),
      62 );
    ( "loops which fail at every level",
      Lenient,
      text (fun (n : int) -> wrapped n "while @; do " "; done && foo )"),
      62 );
    ( "functions which fail at every level",
      Lenient,
      text (fun (n : int) -> wrapped n "f() { @; " "; } && foo )"),
      62 );
    ( "if which fails at every level",
      Lenient,
      text (fun (n : int) -> wrapped n "if :; then @; " "; fi && foo )"),
      62 );
    ( "extended globs which do not close",
      Lenient,
      repeated_text "echo @(a\n",
      500 );
    ("extended globs in backquotes", Lenient, repeated_text "`(@(\\`\n", 500);
    ( "heredoc bodies with a $( which does not close",
      Lenient,
      repeated_text "cat <<E\nx=$(\nfoo\nE\n",
      16 );
    ( "heredoc bodies with a ${ which does not close",
      Lenient,
      repeated_text "cat <<E\nx=${\nfoo\nE\n",
      16 );
    ( "heredoc bodies with a \"$( which does not close",
      Lenient,
      repeated_text "cat <<E\nx=\"$(\nfoo\nE\n",
      16 );
    ( "heredoc bodies with a $(( $( which does not close",
      Lenient,
      repeated_text "cat <<E\nx=$(( $(\nfoo\nE\n",
      16 );
    ( "heredoc bodies with a ${x:-$( which does not close",
      Lenient,
      repeated_text "cat <<E\nx=${x:-$(\nfoo\nE\n",
      16 );
    ( "heredocs in command substitutions in heredoc bodies",
      Lenient,
      text (fun (n : int) -> repeated n "x=$(cat <<E\n" ^ repeated n "E\n)\n"),
      62 );
    ( "heredocs in command substitutions in defaults in heredoc bodies",
      Lenient,
      text (fun (n : int) ->
          repeated n "x=${y:-$(cat <<E\n" ^ repeated n "E\n)}\n"),
      62 );
    ( "heredocs in command substitutions in arithmetic in heredoc bodies",
      Lenient,
      text (fun (n : int) ->
          repeated n "x=$(( $(cat <<E\n" ^ repeated n "E\n) ))\n"),
      62 );
    ( "subscripts with a ) in a command substitution",
      Lenient,
      text (fun (n : int) -> "x=$(" ^ repeated n " a[)] " ^ ")\n"),
      62 );
  ]

let%test "linear time" =
  all_cases
    (fun ((name, strictness, input, n) :
           string * Bash_parser_state.strictness * (int -> Bash_source.t) * int)
       ->
      linear input
        (fun (src : Bash_source.t) ->
          ignore
            (Bash_parser.parse ~strictness ~input_kind:Program src
              : Bash_parser.parsed))
        n
      ||
      (Printf.eprintf "not linear: %s\n" name;
       false))
    linear_inputs
