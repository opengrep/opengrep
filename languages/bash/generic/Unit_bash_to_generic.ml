(* Tests of Bash_to_generic on programs and patterns that the parser reads
   from their text. Tokens are not compared. *)

module G = AST_generic

let file = Fpath.v "test.bash"
let tok (s : string) : Tok.t = Tok.make ~str:s ~file ~bytepos:0
let fb = Tok.unsafe_fake_bracket

let program (text : string) : G.any =
  let src = Bash_source.of_string ~file text in
  match Parse_bash.parse_source Program src with
  | program, [] -> G.Ss (Bash_to_generic.program src program)
  | _, err :: _ -> failwith (Option.value ~default:"" err.message)

let pattern (text : string) : G.any =
  let src, pattern = Parse_bash.parse_pattern text in
  Bash_to_generic.any src pattern

let hidden_of (construct : AST_generic_helpers.shell_construct) : G.expr =
  G.N
    (G.Id
       ( (AST_generic_helpers.shell_callee_id construct, tok ""),
         G.empty_id_info ~hidden:true () ))
  |> G.e

let hidden (name : string) : G.expr =
  let construct =
    List.find
      (fun (c : AST_generic_helpers.shell_construct) ->
        String.equal
          (AST_generic_helpers.shell_callee_id c)
          ("!sh_" ^ name ^ "!"))
      AST_generic_helpers.shell_constructs
  in
  hidden_of construct

let call (name : string) (args : G.argument list) : G.expr =
  G.Call (hidden name, fb args) |> G.e

let str (s : string) : G.expr = G.L (G.String (fb (s, tok s))) |> G.e

let id (s : string) : G.expr =
  G.N (G.Id ((s, tok s), G.empty_id_info ())) |> G.e

let flag (key : string) : G.argument =
  G.ArgKwdOptional ((key, tok key), G.L (G.Bool (true, tok key)) |> G.e)

let expr_stmt (e : G.expr) : G.stmt = G.s (G.ExprStmt (e, G.sc))

let cmd (words : string list) : G.expr =
  call "cmd" (List_.map (fun (w : string) -> G.Arg (str w)) words)

let check (actual : G.any) (expected : G.any) : bool =
  G.equal_any actual expected
  ||
  (Printf.eprintf "actual:\n%s\nexpected:\n%s\n" (G.show_any actual)
     (G.show_any expected);
   false)

let differ (a : G.any) (b : G.any) : bool = not (G.equal_any a b)

(* echo $x *)
let%test _ =
  check (program "echo $x")
    (G.Ss
       [
         expr_stmt
           (call "cmd"
              [ G.Arg (str "echo"); G.Arg (call "expand" [ G.Arg (id "x") ]) ]);
       ])

(* foo, in a pattern, is a word and not a command *)
let%test _ = check (pattern "foo") (G.E (str "foo"))

(* "..." in a pattern *)
let%test _ =
  check (pattern {|"..."|})
    (G.E (call "quoted_concat" [ G.Arg (G.Ellipsis (tok "...") |> G.e) ]))

(* a=1 *)
let%test _ =
  check (pattern "a=1") (G.E (G.Assign (id "a", tok "=", str "1") |> G.e))

(* declare -r a=b c: the builtin called with its flag, assignment and name *)
let%test _ =
  check
    (pattern "declare -r a=b c")
    (G.E
       (call "cmd"
          [
            G.Arg (str "declare");
            G.Arg (str "-r");
            G.Arg (G.Assign (id "a", tok "=", str "b") |> G.e);
            G.Arg (id "c");
          ]))

(* exec ${foo%.bar}: the operator is an optional argument of the expansion *)
let%test _ =
  check
    (program "exec ${foo%.bar}")
    (G.Ss
       [
         expr_stmt
           (call "cmd"
              [
                G.Arg (str "exec");
                G.Arg
                  (call "expand"
                     [
                       G.Arg (id "foo");
                       G.ArgKwdOptional (("%", tok "%"), str ".bar");
                     ]);
              ]);
       ])

(* a=b cmd: the assignment is an optional argument of the command *)
let%test _ =
  check (program "a=b cmd")
    (G.Ss
       [
         expr_stmt
           (call "cmd"
              [ G.Arg (str "cmd"); G.ArgKwdOptional (("a", tok "a"), str "b") ]);
       ])

(* for x in 1 2; do echo; done *)
let%test _ =
  let header =
    G.ForEach
      ( G.PatId (("x", tok "x"), G.empty_id_info ()),
        tok "in",
        G.Container (G.List, fb [ str "1"; str "2" ]) |> G.e )
  in
  let body = G.s (G.Block (fb [ expr_stmt (cmd [ "echo" ]) ])) in
  check
    (program "for x in 1 2; do echo; done")
    (G.Ss [ G.s (G.For (tok "for", header, body)) ])

(* select x in a; do echo; done: a loop over the choice of the user *)
let%test _ =
  let items = G.Container (G.List, fb [ str "a" ]) |> G.e in
  let header =
    G.ForEach
      ( G.PatId (("x", tok "x"), G.empty_id_info ()),
        tok "in",
        G.OtherExpr (("select", tok "select"), [ G.E items ]) |> G.e )
  in
  let body = G.s (G.Block (fb [ expr_stmt (cmd [ "echo" ]) ])) in
  check
    (program "select x in a; do echo; done")
    (G.Ss [ G.s (G.For (tok "select", header, body)) ])

(* ! a | b: the negation applies to the pipeline *)
let%test _ =
  check (program "! a | b")
    (G.Ss
       [
         expr_stmt
           (G.opcall
              (G.Not, tok "!")
              [ G.opcall (G.Pipe, tok "|") [ cmd [ "a" ]; cmd [ "b" ] ] ]);
       ])

(* a |& b: a pipe that carries the standard error, unlike a | b *)
let%test _ =
  check (program "a |& b")
    (G.Ss
       [
         expr_stmt
           (G.Call
              ( G.IdSpecial (G.Op G.Pipe, tok "|&") |> G.e,
                fb [ G.Arg (cmd [ "a" ]); G.Arg (cmd [ "b" ]); flag "|&" ] )
           |> G.e);
       ])
  && differ (program "a |& b") (program "a | b")

(* echo b > f | cat: the operand of the pipe is the redirected command, as
   a statement is; echo b | cat has no redirection *)
let%test _ =
  let redirected =
    G.OtherStmtWithStmt
      ( G.OSWS_Redirection,
        [ G.E (call "redirect" [ G.ArgKwdOptional ((">", tok ">"), str "f") ]) ],
        expr_stmt (cmd [ "echo"; "b" ]) )
    |> G.s
  in
  check
    (program "echo b > f | cat")
    (G.Ss
       [
         expr_stmt
           (G.opcall
              (G.Pipe, tok "|")
              [ G.StmtExpr redirected |> G.e; cmd [ "cat" ] ]);
       ])
  && check (program "echo b > f") (G.Ss [ redirected ])
  && differ (program "echo b > f | cat") (program "echo b | cat")

(* (x=1): a subshell, whose statements $(x=1) also runs *)
let%test _ =
  let subshell =
    G.OtherStmtWithStmt
      ( G.OSWS_Subshell,
        [],
        G.s
          (G.Block
             (fb [ expr_stmt (G.Assign (id "x", tok "=", str "1") |> G.e) ])) )
    |> G.s
  in
  check (program "(x=1)") (G.Ss [ subshell ])
  && check (program "echo $(x=1)")
       (G.Ss
          [
            expr_stmt
              (call "cmd"
                 [
                   G.Arg (str "echo");
                   G.Arg
                     (call "cmd_subst" [ G.Arg (G.StmtExpr subshell |> G.e) ]);
                 ]);
          ])
  && differ (program "(x=1)") (program "{ x=1; }")

(* case $1 in a) x;& b) y;; esac: ';&' ends the body with a fallthrough,
   ';;' does not *)
let%test _ =
  let case (w : string) : G.case =
    G.Case (tok w, G.OtherPat (("pattern", tok w), [ G.E (str w) ]))
  in
  let fallthrough =
    G.OtherStmt (G.OS_Fallthrough, [ G.Tk (tok ";&") ]) |> G.s
  in
  check
    (program "case $1 in a) x;& b) y;; esac")
    (G.Ss
       [
         G.s
           (G.Switch
              ( tok "case",
                Some (G.Cond (call "expand" [ G.Arg (id "1") ])),
                [
                  G.CasesAndBody
                    ( [ case "a" ],
                      G.s
                        (G.Block (fb [ expr_stmt (cmd [ "x" ]); fallthrough ]))
                    );
                  G.CasesAndBody ([ case "b" ], expr_stmt (cmd [ "y" ]));
                ] ));
       ])
  && differ
       (program "case $1 in a) x;& b) y;; esac")
       (program "case $1 in a) x;; b) y;; esac")

(* break, continue, return and exit are commands *)
let%test _ =
  check
    (program "break; break 2; continue; return 1; exit")
    (G.Ss
       [
         expr_stmt (cmd [ "break" ]);
         expr_stmt (cmd [ "break"; "2" ]);
         expr_stmt (cmd [ "continue" ]);
         expr_stmt (cmd [ "return"; "1" ]);
         expr_stmt (cmd [ "exit" ]);
       ])

(* ${!x} is the expansion of the variable that x refers to, unlike ${x} *)
let%test _ =
  check (program "echo ${!x}")
    (G.Ss
       [
         expr_stmt
           (call "cmd"
              [
                G.Arg (str "echo");
                G.Arg
                  (call "expand" [ G.Arg (G.DeRef (tok "!", id "x") |> G.e) ]);
              ]);
       ])
  && differ (program "echo ${!x}") (program "echo ${x}")
  && differ (program "echo ${!x}") (program "echo ${!x*}")

(* the value of an ANSI-C string has its escapes decoded *)
let%test _ =
  let ansi_c (text : string) : G.any =
    G.Ss [ expr_stmt (call "cmd" [ G.Arg (str "echo"); G.Arg (str text) ]) ]
  in
  check (program {|echo $'a\nb'|}) (ansi_c "a\nb")
  && check
       (program {|echo $'\x41\101\u00e9\cA\z\t\''|})
       (ansi_c "AA\xc3\xa9\001\\z\t'")
  && check (program {|echo 'a\nb'|}) (ansi_c {|a\nb|})

(* x=$((y + 1)) *)
let%test _ =
  let one = G.L (G.Int (Some 1L, tok "1")) |> G.e in
  check (pattern "x=$((y + 1))")
    (G.E
       (G.Assign
          ( id "x",
            tok "=",
            call "arithm_exp"
              [ G.Arg (G.opcall (G.Plus, tok "+") [ id "y"; one ]) ] )
       |> G.e))

(* A negative control: the converter does not equate distinct words. *)
let%test _ = differ (pattern "foo") (pattern "bar")

(* The rows of the specification in the header of Bash_to_generic, each
   with a form that it keeps apart *)

let word_of (text : string) : G.expr =
  match program ("echo " ^ text) with
  | G.Ss
      [
        { s = G.ExprStmt ({ e = G.Call (_, (_, [ _; G.Arg w ], _)); _ }, _); _ };
      ] ->
      w
  | any -> failwith (G.show_any any)

(* '${ x;}' runs in the shell itself, '$(x)' in a subshell *)
let%test _ = differ (G.E (word_of "${ x;}")) (G.E (word_of "$(x)"))

(* the three process substitutions are distinct *)
let%test _ =
  differ (G.E (word_of ">(x)")) (G.E (word_of "<(x)"))
  && differ (G.E (word_of "=(x)")) (G.E (word_of "<(x)"))

(* an extended glob, an unquoted glob and a tilde are not their strings; a
   backslash quotes the next character *)
let%test _ =
  check
    (G.E (word_of "a*"))
    (G.E (G.OtherExpr (("glob", tok "a*"), [ G.E (str "a*") ]) |> G.e))
  && differ (G.E (word_of "@(a|b)")) (G.E (word_of "'@(a|b)'"))
  && differ (G.E (word_of "~")) (G.E (word_of "'~'"))
  && check (G.E (word_of "a\\*")) (G.E (str "a*"))
  && check (G.E (word_of "a\\*")) (G.E (word_of "'a*'"))

(* an ANSI-C string keeps an escaped NUL *)
let%test _ = check (G.E (word_of {|$'a\0b'|})) (G.E (str "a\000b"))

(* a statement of redirections alone is the call of its redirections *)
let%test _ =
  check (program "> f")
    (G.Ss
       [
         expr_stmt
           (call "redirect" [ G.ArgKwdOptional ((">", tok ">"), str "f") ]);
       ])

(* prefix assignments 'a+=b' and 'a[i]=b' are keyword arguments 'a+' and
   'a' of value (i, b) *)
let%test _ =
  check (program "a+=b c")
    (G.Ss
       [
         expr_stmt
           (call "cmd"
              [ G.Arg (str "c"); G.ArgKwdOptional (("a+", tok "a"), str "b") ]);
       ])
  && differ (program "a[1]=b c") (program "a=b c")

(* a here-document: the body is the value of '<<', whatever the
   delimiter *)
let%test _ =
  check
    (program "cat <<EOF\nhi\nEOF\n")
    (G.Ss
       [
         G.s
           (G.OtherStmtWithStmt
              ( G.OSWS_Redirection,
                [
                  G.E
                    (call "redirect"
                       [ G.ArgKwdOptional (("<<", tok "<<"), str "hi\n") ]);
                ],
                expr_stmt (cmd [ "cat" ]) ));
       ])

(* 'for x;' iterates over the positional parameters, unlike 'for x in "$@"' *)
let%test _ =
  differ (program "for x; do :; done") (program {|for x in "$@"; do :; done|})

(* the '@' that 'for x;' iterates over has a token of the source at the
   name in a program, so that a metavariable bound to it has a range, and a
   fake token in a pattern *)
let%test _ =
  let at_positions (any : G.any) : int list =
    AST_generic_helpers.ii_of_any any
    |> List.filter_map (fun (t : Tok.t) ->
           match t with
           | Tok.OriginTok loc when String.equal loc.str "@" ->
               Some loc.pos.bytepos
           | _ -> None)
  in
  List.equal Int.equal (at_positions (program "for x; do :; done")) [ 4 ]
  && List_.null (at_positions (pattern "for x; do :; done"))

(* 'until' is not 'while' *)
let%test _ =
  differ (program "until a; do :; done") (program "while a; do :; done")

(* 'c &' and 'c &!' differ by the flag disown *)
let%test _ = differ (program "c &") (program "c &!")

(* 'function f' carries the keyword, which 'f()' does not; '$x' and '${x}'
   are equated *)
let%test _ =
  differ (program "function f { :; }") (program "f() { :; }")
  && check (program "echo $x") (program "echo ${x}")

(* the text of the delimiter of a here-document does not matter *)
let%test _ = check (program "cat <<A\nhi\nA\n") (program "cat <<B\nhi\nB\n")

(* a tilde word is a tilde expansion also as the value of an assignment,
   whose text is a Str, a glob is not a glob there *)
let%test _ =
  check (program "x=~/a")
    (G.Ss
       [
         expr_stmt
           (G.Assign
              ( id "x",
                tok "=",
                G.OtherExpr
                  (("tilde", tok "~/a"), [ G.Str (fb ("~/a", tok "~/a")) ])
                |> G.e )
           |> G.e);
       ])
  && check (program "x=*") (program "x='*'")

(* the forms of the rows of the specification are kept apart from their
   neighbours *)
let%test _ =
  differ (program "! a") (program "a")
  && differ (program "a &") (program "a")
  && differ (program "a && b") (program "a || b")
  && differ (program "a+=b") (program "a=b")
  && differ (program "declare -r a=b") (program "declare a=b")
  && differ (program "let a=1") (program "a=1")
  && differ (program "echo `a`") (program "echo $(a)")
  && differ (program "echo ${ a; }") (program "echo $(a)")
  && differ (program "echo ${| a; }") (program "echo ${ a; }")
  && differ (program "cat <(a)") (program "cat >(a)")
  && differ
       (program "select x in a; do :; done")
       (program "for x in a; do :; done")
  && differ (program "((a))") (program "[[ a ]]")
  && differ (program "time -p a") (program "time a")
  && differ (program "time a") (program "a")
  && differ (program "coproc a") (program "a")
  && differ (program "echo ${#x}") (program "echo $x")
  && differ (program {|echo $"a"|}) (program {|echo "a"|})
  && differ (program "cat <<< a") (program "cat <<A\na\nA\n")
  && differ (program "cat 3<<A\na\nA\n") (program "cat <<A\na\nA\n")
  && differ (program "alias a=(b)") (program "a=(b)")
  && differ (program "eval a=(b)") (program "alias a=(b)")

(* a brace expansion is its own form in the words of a command and of an
   array, and a literal in quotes and in the value of a scalar
   assignment *)
let%test _ =
  differ (program "echo {a,b}") (program "echo '{a,b}'")
  && differ (program "a=({a,b})") (program "a=('{a,b}')")
  && differ (program "echo {1..3}") (program "echo {1,3}")
  && check (program "x={a,b}") (program "x='{a,b}'")
  && check (program "echo {a}") (program "echo '{a}'")

(* the construct of the hidden function of a construct is the construct *)
let%test _ =
  List.for_all
    (fun (c : AST_generic_helpers.shell_construct) ->
      match AST_generic_helpers.shell_construct_of_callee (hidden_of c) with
      | Some c' ->
          String.equal
            (AST_generic_helpers.shell_callee_id c')
            (AST_generic_helpers.shell_callee_id c)
      | None -> false)
    AST_generic_helpers.shell_constructs

(* in double quotes a backslash quotes '$', '`', '"', '\' and newline only,
   in the body of a here-document '$', '`', '\' and newline, and nothing
   when the delimiter is quoted *)
let%test _ =
  check (program {|echo "a\$b"|}) (program {|echo 'a$b'|})
  && check (program {|echo "a\$b"|}) (program {|echo a\$b|})
  && check (program {|echo "a\\b"|}) (program {|echo 'a\b'|})
  && check (program {|echo "a\\b"|}) (program {|echo a\\b|})
  && check (program {|echo "a\b"|}) (program {|echo 'a\b'|})
  && check (program {|echo "a\"b"|}) (program {|echo 'a"b'|})
  && check (program "cat <<E\na\\$b\nE\n") (program "cat <<'E'\na$b\nE\n")
  && check (program "cat <<E\na\\\"b\nE\n") (program "cat <<'E'\na\\\"b\nE\n")
  && differ (program "cat <<'E'\na\\$b\nE\n") (program "cat <<'E'\na$b\nE\n")

(* the descriptor and the operator of the key of a redirection are those it
   was made of *)
let%test _ =
  let operators : AST_generic_helpers.shell_redirection_operator list =
    [
      Rdr_out;
      Rdr_append;
      Rdr_in;
      Rdr_in_out;
      Rdr_dup_in;
      Rdr_dup_out;
      Rdr_clobber;
      Rdr_append_clobber;
      Rdr_heredoc;
      Rdr_heredoc_tabs;
      Rdr_herestring;
      Rdr_all;
      Rdr_all_clobber;
      Rdr_append_all;
      Rdr_append_all_clobber;
    ]
  in
  List.for_all
    (fun (descriptor : string option) ->
      List.for_all
        (fun (op : AST_generic_helpers.shell_redirection_operator) ->
          match
            AST_generic_helpers.shell_redirection_of_key
              (AST_generic_helpers.shell_redirection_key descriptor op)
          with
          | Some (descriptor', op') ->
              Option.equal String.equal descriptor descriptor'
              && String.equal
                   (AST_generic_helpers.shell_redirection_key None op')
                   (AST_generic_helpers.shell_redirection_key None op)
          | None -> false)
        operators)
    [ None; Some "2"; Some "10"; Some "{fd}" ]

(* The first positional parameter of the call of the command [text] *)
let first_parameter (text : string) : string option =
  match program text with
  | G.Ss [ { s = G.ExprStmt ({ e = G.Call (callee, (_, args, _)); _ }, _); _ } ]
    -> (
      match AST_generic_helpers.call_of_shell_command callee args with
      | Some
          ( _,
            [
              G.Arg
                {
                  e =
                    G.Container
                      (G.List, (_, { e = G.L (G.String (_, (s, _), _)); _ } :: _, _));
                  _;
                };
            ] ) ->
          Some s
      | _ -> None)
  | _ -> None

(* A sequence with a bound that starts with a zero pads its terms to the
   length of the longer bound *)
let%test _ =
  Option.equal String.equal (first_parameter "f {01..100}") (Some "001")

let%test _ = Option.equal String.equal (first_parameter "f {1..100}") (Some "1")
