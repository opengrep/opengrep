(* Tests of the strictness Lenient of Bash_parser: the syntax that
   upstream rejects and Lenient accepts, which Upstream still rejects, and
   the readings in another way. The recovery is tested in
   Unit_bash_parser_recovery. *)

open AST_bash
open Unit_bash_helpers

let lenient (src : string) : stmt list = stmts Lenient src
let upstream_rejects (src : string) : bool = rejects Upstream src
let cmd (src : string) : command = cmd Lenient src
let arg_parts (src : string) : word_part list = arg_parts Lenient src
let param_exp (src : string) : param_exp = param_exp Lenient src
let stmts_tree (src : string) : string = stmts_tree Lenient src
let cmd_tree (src : string) : string = cmd_tree Lenient src
let parts_tree (src : string) : string = parts_tree Lenient src
let param_exp_tree (src : string) : string = param_exp_tree Lenient src

(* Each input is rejected by Upstream, and the node is checked with
   Lenient. *)
let accepted (src : string) (check : string -> bool) : bool =
  upstream_rejects src && check src

(* [src] is rejected by Upstream, and [tree src] is [expected] with
   Lenient. *)
let accepted_as (tree : string -> string) (src : string) (expected : string) :
    bool =
  upstream_rejects src && printed_is ~input:src (tree src) expected

(* Constructs of the other variants *)
let%test "echo $((# 1))" =
  accepted_as parts_tree "echo $((# 1))"
    "(ArithmExp { unsigned = true; x = (Some (Word { parts = [(Lit \"1\")] })) \
     })"

let%test "((# 1))" =
  accepted_as cmd_tree "((# 1))"
    "(ArithmCmd { unsigned = true; x = (Some (Word { parts = [(Lit \"1\")] })) \
     })"

let%test "echo =(x)" =
  accepted_as parts_tree "echo =(x)"
    "(ProcSubst { op = CmdInTemp; stmts = [{ cmd = (Some (CallExpr { args = [{ \
     parts = [(Lit \"x\")] }] })) } ] })"

let%test "echo ${(f)a}" =
  accepted_as param_exp_tree "echo ${(f)a}"
    "{ dollar = (Some ()); rbrace = (Some ()); flags = (Some \"f\"); param = \
     (Some \"a\") }"

let%test "accepted \"echo ${%a}\" (fun src -> (param_exp src).width)" =
  accepted "echo ${%a}" (fun src -> (param_exp src).width)

let%test "echo ${+a}" =
  accepted "echo ${+a}" (fun src -> (param_exp src).is_set)

let%test "echo ${a[1][2]}" =
  all_cases
    (fun ((src, expected) : string * string) ->
      accepted_as param_exp_tree src expected)
    [
      ( "echo ${a[1][2]}",
        "{ dollar = (Some ()); rbrace = (Some ()); param = (Some \"a\"); index \
         = (Some (Word { parts = [(Lit \"1\")] })); subscripts = [(Word { \
         parts = [(Lit \"2\")] })] }" );
      ( "echo ${${a}}",
        "{ dollar = (Some ()); rbrace = (Some ()); nested_param = (Some \
         (ParamExp { dollar = (Some ()); rbrace = (Some ()); param = (Some \
         \"a\") })) }" );
      ( "echo ${#$(echo x)}",
        "{ dollar = (Some ()); rbrace = (Some ()); length = true; nested_param \
         = (Some (CmdSubst { stmts = [{ cmd = (Some (CallExpr { args = [{ \
         parts = [(Lit \"echo\")] }; { parts = [(Lit \"x\")] }] })) } ] })) }"
      );
      ( "echo ${\"$(echo x)\"}",
        "{ dollar = (Some ()); rbrace = (Some ()); nested_param = (Some \
         (DblQuoted { parts = [(CmdSubst { stmts = [{ cmd = (Some (CallExpr { \
         args = [{ parts = [(Lit \"echo\")] }; { parts = [(Lit \"x\")] }] })) \
         } ] }) ] })) }" );
      ( "echo ${a:#b}",
        "{ dollar = (Some ()); rbrace = (Some ()); param = (Some \"a\"); exp = \
         (Some { op = MatchEmpty; word = (Some { parts = [(Lit \"b\")] }) }) }"
      );
      ( "echo ${a@#}",
        "{ dollar = (Some ()); rbrace = (Some ()); param = (Some \"a\"); exp = \
         (Some { op = OtherParamOps; word = (Some { parts = [(Lit \"#\")] }) \
         }) }" );
    ]

let%test "echo x >>| f" =
  accepted_as stmts_tree "echo x >>| f"
    "{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"echo\")] }; { parts = \
     [(Lit \"x\")] } ] })); redirs = [{ op = AppClob; word = { parts = [(Lit \
     \"f\")] } } ] }"

let%test "() { echo; }" =
  all_cases
    (fun ((src, expected) : string * string) ->
      accepted_as cmd_tree src expected)
    [
      ( "() { echo; }",
        "(FuncDecl { parens = true; body = { cmd = (Some (Block { stmts = [{ \
         semicolon = (Some ()); cmd = (Some (CallExpr { args = [{ parts = \
         [(Lit \"echo\")] }] })) } ] })) } })" );
      ( "function { echo; }",
        "(FuncDecl { rsrv_word = true; body = { cmd = (Some (Block { stmts = \
         [{ semicolon = (Some ()); cmd = (Some (CallExpr { args = [{ parts = \
         [(Lit \"echo\")] }] })) } ] })) } })" );
      ( "function a b { :; }",
        "(FuncDecl { rsrv_word = true; names = [\"a\"; \"b\"]; body = { cmd = \
         (Some (Block { stmts = [{ semicolon = (Some ()); cmd = (Some \
         (CallExpr { args = [{ parts = [(Lit \":\")] }] })) } ] })) } })" );
    ]

let%test "{ a; } always { b; }" =
  accepted "{ a; } always { b; }" (fun src ->
      match cmd src with
      | TryClause { always_pos; always = { stmts = [ _ ]; _ }; _ } ->
          String.equal (text always_pos) "always"
      | _ -> false)

let%test "for a b in c d; do :; done" =
  accepted_as cmd_tree "for a b in c d; do :; done"
    "(ForClause { do_pos = (Some ()); done_pos = (Some ()); loop = (WordIter { \
     names = [\"a\"; \"b\"]; in_pos = (Some ()); items = [{ parts = [(Lit \
     \"c\")] }; { parts = [(Lit \"d\")] }] }); do_ = [{ semicolon = (Some ()); \
     cmd = (Some (CallExpr { args = [{ parts = [(Lit \":\")] }] })) } ] })"

let%test "case x { a) b;; }" =
  accepted "case x { a) b;; }" (fun src ->
      match cmd src with
      | CaseClause { braces = true; items = [ _ ]; esac; _ } ->
          String.equal (text esac) "}"
      | _ -> false)

let%test "echo $((f(1, 2)))" =
  accepted_as parts_tree "echo $((f(1, 2)))"
    "(ArithmExp { x = (Some (CallArithm { name = \"f\"; args = [(Word { parts \
     = [(Lit \"1\")] }); (Word { parts = [(Lit \"2\")] })] })) })"

let%test "echo $((1.5 + .5))" =
  accepted_as parts_tree "echo $((1.5 + .5))"
    "(ArithmExp { x = (Some (BinaryArithm { op = Add; x = (Word { parts = \
     [(Lit \"1.5\")] }); y = (Word { parts = [(Lit \".5\")] }) })) })"

(* Syntax that bash accepts and upstream rejects *)
let%test "! ! a" =
  accepted "! ! a" (fun src ->
      match lenient src with
      | [
       {
         negated = true;
         repeated_negations = [ bang ];
         cmd = Some (CallExpr _);
         _;
       };
      ] ->
          String.equal (text bang) "!"
      | _ -> false)

let%test "! ! ! a" =
  all_cases
    (fun ((src, expected) : string * string) ->
      accepted_as stmts_tree src expected)
    [
      ( "! ! ! a",
        "{ negated = true; repeated_negations = [(); ()]; cmd = (Some \
         (CallExpr { args = [{ parts = [(Lit \"a\")] }] })) }" );
      ("!", "{ negated = true }");
      ( "! ; a",
        "{ semicolon = (Some ()); negated = true }\n\
         { cmd = (Some (CallExpr { args = [{ parts = [(Lit \"a\")] }] })) }" );
    ]

let%test "echo $((1 = 2))" =
  all_cases
    (fun ((src, expected) : string * string) ->
      accepted_as parts_tree src expected)
    [
      ( "echo $((1 = 2))",
        "(ArithmExp { x = (Some (BinaryArithm { op = Assgn; x = (Word { parts \
         = [(Lit \"1\")] }); y = (Word { parts = [(Lit \"2\")] }) })) })" );
      ( "echo $((1++))",
        "(ArithmExp { x = (Some (UnaryArithm { op = Inc; post = true; x = \
         (Word { parts = [(Lit \"1\")] }) })) })" );
      ( "echo $((a ? b))",
        "(ArithmExp { x = (Some (BinaryArithm { op = TernQuest; x = (Word { \
         parts = [(Lit \"a\")] }); y = (Word { parts = [(Lit \"b\")] }) })) })"
      );
    ]

let%test "declare 1a=b" =
  accepted_as cmd_tree "declare 1a=b"
    "(DeclClause { variant = \"declare\"; args = [{ naked = true; value = \
     (Some { parts = [(Lit \"1a=b\")] }) } ] })"

let%test "echo ${1a}" =
  accepted_as param_exp_tree "echo ${1a}"
    "{ dollar = (Some ()); rbrace = (Some ()); param = (Some \"1a\") }"

let%test "echo ${@[1]}" =
  accepted "echo ${@[1]}" (fun src -> Option.is_some (param_exp src).index)

let%test "echo ${#a:-b}" =
  all_cases
    (fun ((src, expected) : string * string) ->
      accepted_as param_exp_tree src expected)
    [
      ( "echo ${#a:-b}",
        "{ dollar = (Some ()); rbrace = (Some ()); length = true; param = \
         (Some \"a\"); exp = (Some { op = DefaultUnsetOrNull; word = (Some { \
         parts = [(Lit \"b\")] }) }) }" );
      ( "echo ${a@X}",
        "{ dollar = (Some ()); rbrace = (Some ()); param = (Some \"a\"); exp = \
         (Some { op = OtherParamOps; word = (Some { parts = [(Lit \"X\")] }) \
         }) }" );
      ( "echo ${a@$b}",
        "{ dollar = (Some ()); rbrace = (Some ()); param = (Some \"a\"); exp = \
         (Some { op = OtherParamOps; word = (Some { parts = [(ParamExp { \
         dollar = (Some ()); short = true; param = (Some \"b\") }) ] }) }) }" );
    ]

let%test "a[0]=1 cmd" =
  accepted_as cmd_tree "a[0]=1 cmd"
    "(CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \"a\"); index = \
     (Some (Word { parts = [(Lit \"0\")] })); value = (Some { parts = [(Lit \
     \"1\")] }) } ]; args = [{ parts = [(Lit \"cmd\")] }] })"

let%test "a[0]=(x y)" =
  accepted_as cmd_tree "a[0]=(x y)"
    "(CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \"a\"); index = \
     (Some (Word { parts = [(Lit \"0\")] })); array = (Some { elems = [{ value \
     = (Some { parts = [(Lit \"x\")] }) }; { value = (Some { parts = [(Lit \
     \"y\")] }) } ] }) } ] })"

let%test "cat <<$(x)\nfoo\n$(x)\n" =
  accepted_as stmts_tree "cat <<$(x)\nfoo\n$(x)\n"
    "{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"cat\")] }] })); \
     redirs = [{ close_pos = (Some ()); op = Hdoc; word = { parts = [(CmdSubst \
     { stmts = [{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"x\")] }] \
     })) } ] }) ] }; hdoc = (Some { parts = [(Lit \"foo\\n\")] }) } ] }"

let%test "accepted_as cmd_tree \"let\" \"(LetClause { })\"" =
  accepted_as cmd_tree "let" "(LetClause { })"

(* Arithmetic *)
let%test "echo $(())" =
  accepted "echo $(())" (fun src ->
      match arg_parts src with
      | [ ArithmExp { x = None; right; _ } ] -> String.equal (text right) "))"
      | _ -> false)

let%test "(( ))" = accepted_as cmd_tree "(( ))" "(ArithmCmd { })"

(* Arithmetic which bash only evaluates at run time is the word of its
   source text. *)
let raw_arithm (expected : string) (x : arithm_expr option) : bool =
  match x with
  | Some (Word { parts = [ Lit (value, t) ] }) ->
      String.equal value expected && String.equal (text t) expected
  | _ -> false

let%test "echo $((a b))" =
  accepted "echo $((a b))" (fun src ->
      match arg_parts src with
      | [ ArithmExp { x; right; _ } ] ->
          raw_arithm "a b" x && String.equal (text right) "))"
      | _ -> false)

let%test "echo $((a : (b) ))" =
  accepted "echo $((a : (b) ))" (fun src ->
      match arg_parts src with
      | [ ArithmExp { x; _ } ] -> raw_arithm "a : (b) " x
      | _ -> false)

let%test "echo $[a b] c" =
  accepted "echo $[a b] c" (fun src ->
      match cmd src with
      | CallExpr
          {
            args = [ _; { parts = [ ArithmExp { x; bracket = true; _ } ] }; _ ];
            _;
          } ->
          raw_arithm "a b" x
      | _ -> false)

let%test "((a b)); c" =
  accepted "((a b)); c" (fun src ->
      match lenient src with
      | [ { cmd = Some (ArithmCmd { x; _ }); _ }; _ ] -> raw_arithm "a b" x
      | _ -> false)

(* Like bash, $(( and (( which do not close with )) are a command
   substitution of a subshell, and nested subshells. *)
let%test "echo $((echo a); echo b)" =
  accepted_as parts_tree "echo $((echo a); echo b)"
    "(CmdSubst { stmts = [{ semicolon = (Some ()); cmd = (Some (Subshell { \
     stmts = [{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"echo\")] }; \
     { parts = [(Lit \"a\")] }] })) } ] })) }; { cmd = (Some (CallExpr { args \
     = [{ parts = [(Lit \"echo\")] }; { parts = [(Lit \"b\")] }] })) } ] })"

let%test "((echo a); echo b)" =
  accepted_as cmd_tree "((echo a); echo b)"
    "(Subshell { stmts = [{ semicolon = (Some ()); cmd = (Some (Subshell { \
     stmts = [{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"echo\")] }; \
     { parts = [(Lit \"a\")] }] })) } ] })) }; { cmd = (Some (CallExpr { args \
     = [{ parts = [(Lit \"echo\")] }; { parts = [(Lit \"b\")] }] })) } ] })"

let%test "((echo a) | cat)" =
  accepted_as cmd_tree "((echo a) | cat)"
    "(Subshell { stmts = [{ cmd = (Some (BinaryCmd { op = Pipe; x = { cmd = \
     (Some (Subshell { stmts = [{ cmd = (Some (CallExpr { args = [{ parts = \
     [(Lit \"echo\")] }; { parts = [(Lit \"a\")] } ] })) } ] })) }; y = { cmd \
     = (Some (CallExpr { args = [{ parts = [(Lit \"cat\")] }] })) } })) } ] })"

(* In a command substitution, [case] and [esac] are reserved words in
   command position only, as [parse_comsub] reads them: an argument [case]
   opens nothing, and [$((] which holds it closes with [))]. The controls:
   a case statement, after [;], with [(a)] and [|], in a function body,
   with [esac] as an argument and with case operators. *)
let%test "case as an argument in a command substitution in $((" =
  all_cases
    (fun (src : string) ->
      match arg_parts src with
      | [ ArithmExp _ ]
      | [ DblQuoted { parts = [ ArithmExp _ ]; _ } ] ->
          true
      | _ -> false)
    [
      "echo $(( $(echo case) + 1 ))";
      "echo $(( $(grep -c case f) ))";
      "echo \"$(( $(echo case) ))\"";
      "echo $(( ${x:-$(echo case)} ))";
      "echo $(( $(printf '%s' case) ))";
      "echo $(( $(case a in a) echo 1;; esac) + 1 ))";
      "echo $(( $(x; case a in a) echo 1;; esac) + 1 ))";
      "echo $(( $(case a in (a) echo 1;; b|c) x;; esac) + 1 ))";
      "echo $(( $(f() { case a in a) x;; esac; }) + 1 ))";
      "echo $(( $(case a in a) echo esac;; esac) + 1 ))";
      "echo $(( $(case a\nin\na) x;;&\nb) y;&\nesac) + 1 ))";
    ]
  &&
  match cmd "(( $(echo case) + 1 ))" with
  | ArithmCmd _ -> true
  | _ -> false

(* A subscript holds a command substitution whose [)] or [\]] closes
   nothing of the subscript, as bash reads it: [myarray[$(echo ])]=def] is
   an assignment. The control: a subscript which no [=] follows is a
   word. *)
let%test "an assignment whose subscript holds a command substitution" =
  (match lenient "myarray[$(echo ])]=def" with
    | [
     {
       cmd =
         Some
           (CallExpr
              {
                assigns = [ { name = Some ("myarray", _); index = Some _; _ } ];
                _;
              });
       _;
     };
    ] ->
        true
    | _ -> false)
  &&
  match lenient "a[$(echo x)] b" with
  | [ { cmd = Some (CallExpr { assigns = []; args = [ _; _ ]; _ }); _ } ] ->
      true
  | _ -> false

(* The subscript of a word [NAME[...]] holds its expansions, as bash reads
   it: [a[$(echo ])] x] and [a[${x:-]}] y] are commands of two words. The
   control: in [$[ ]], [${] nests nothing, so that [$[ a b ${x:-]] is
   arithmetic of the text [ a b ${x:-]. *)
let%test "the expansions in the subscript of a word" =
  all_cases
    (fun (src : string) ->
      match lenient src with
      | [ { cmd = Some (CallExpr { assigns = []; args = [ _; _ ]; _ }); _ } ] ->
          true
      | _ -> false)
    [ "a[$(echo ])] x"; "a[${x:-]}] y" ]
  &&
  match args Lenient "echo $[ a b ${x:-]} c ]" with
  | [
   _;
   {
     parts =
       ArithmExp { x = Some (Word { parts = [ Lit (" a b ${x:-", _) ] }); _ }
       :: _;
   };
   _;
   _;
  ] ->
      true
  | _ -> false

(* Bash reads the matched [[...]] of a word in a command substitution, also
   across a [)]: [a[)]] and [a[ x ]] are words, also after a heredoc body
   and after [coproc]. The control: a here-string has no body, so that the
   [)] on the next line closes the substitution in the subscript. *)
let%test "subscripts in command substitutions" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers_to src expected 0)
    [
      ("echo $(a[)] b)", [ "echo $(a[)] b)" ]);
      ("echo $(a[)])", [ "echo $(a[)])" ]);
      ("echo $(y=1 a[)] b)", [ "echo $(a[)] b)" ]);
      ("echo $(case y in a) ;; esac; a[)] b)", [ "echo $(case ;a[)] b)" ]);
      ("echo $(cat <<E\n)\nE\na[ x ] b)", [ "echo $(cat <<)\n;a[ x ] b)" ]);
      ("echo $(coproc case y in a) ;; esac; a[ x ] b)", [ "echo $(?;a[ x ] b)" ]);
    ]
  &&
  match lenient "a[$(cat <<<E\n)]=1\nE" with
  | [
   { cmd = Some (CallExpr { assigns = [ { name = Some ("a", _); _ } ]; _ }); _ };
   { cmd = Some (CallExpr { assigns = []; args = [ _ ]; _ }); _ };
  ] ->
      true
  | _ -> false

(* A subscript holds process substitutions, as bash reads it. *)
let%test "process substitutions in a subscript" =
  all_cases (parses_cleanly Lenient)
    [ "a[<(echo ])]=1"; "declare a[<(case ] in\nesac)]=x" ]

(* An array element [[...]=v] is an index exactly when [=] follows its
   [\]]: [[x]+=v], whose append the tree does not represent, and a glob are
   words, and so is an index which does not parse, as [[]=v]. *)
let%test "the elements of an array which start with [" =
  all_cases
    (fun ((src, index) : string * bool) ->
      match lenient src with
      | [
       {
         cmd =
           Some
             (CallExpr
                { assigns = [ { array = Some { elems = [ elem ]; _ }; _ } ]; _ });
         _;
       };
      ] ->
          Bool.equal (Option.is_some elem.index) index
      | _ -> false)
    [
      ("a=([x]=v)", true);
      ("a=([$(echo ])]=v)", true);
      ("a=([x]+=v)", false);
      ("a=([^_]*.txt)", false);
      ("a=([]=v)", false);
    ]

(* A reading which failed inside a heredoc body, which ends at the end of the
   body, is not the reading of the same text after the body: the statement
   after the body is read as it is alone (the control). *)
let%test "a failure inside a heredoc body and the text after it" =
  all_cases
    (fun ((body, stmt) : string * string) ->
      let last (src : string) : string =
        compact show_stmt
          (List.nth (lenient src) (List.length (lenient src) - 1))
      in
      String.equal (last ("cat <<EOF\n" ^ body ^ "\nEOF\n" ^ stmt)) (last stmt))
    [
      ("$(", "eval a=(${})\n"); ("$(", "echo ${x[)]}\n"); ("`", "echo ${x[)]}\n");
    ]

(* Subscripts which do not parse as arithmetic are words, as bash reads the
   subscripts of associative arrays. *)
let%test "echo \"${a[$x:$y]}\"" =
  accepted_as parts_tree "echo \"${a[$x:$y]}\""
    "(DblQuoted { parts = [(ParamExp { dollar = (Some ()); rbrace = (Some ()); \
     param = (Some \"a\"); index = (Some (Word { parts = [(ParamExp { dollar = \
     (Some ()); short = true; param = (Some \"x\") }); (Lit \":\"); (ParamExp \
     { dollar = (Some ()); short = true; param = (Some \"y\") }) ] })) }) ] })"

let%test "echo ${a[foo bar]}" =
  accepted_as param_exp_tree "echo ${a[foo bar]}"
    "{ dollar = (Some ()); rbrace = (Some ()); param = (Some \"a\"); index = \
     (Some (Word { parts = [(Lit \"foo bar\")] })) }"

let%test "declare -A a=([8.6]=x [a:b]=y)" =
  accepted_as cmd_tree "declare -A a=([8.6]=x [a:b]=y)"
    "(DeclClause { variant = \"declare\"; args = [{ naked = true; value = \
     (Some { parts = [(Lit \"-A\")] }) }; { eq_pos = (Some ()); name = (Some \
     \"a\"); array = (Some { elems = [{ index = (Some (Word { parts = [(Lit \
     \"8.6\")] })); value = (Some { parts = [(Lit \"x\")] }) }; { index = \
     (Some (Word { parts = [(Lit \"a:b\")] })); value = (Some { parts = [(Lit \
     \"y\")] }) } ] }) } ] })"

let%test "a[x*]=1" =
  accepted_as cmd_tree "a[x*]=1"
    "(CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \"a\"); index = \
     (Some (Word { parts = [(Lit \"x*\")] })); value = (Some { parts = [(Lit \
     \"1\")] }) } ] })"

(* An array element which starts with [ and is not an index is a word. *)
let%test "foo=([^_]*.txt b)" =
  accepted "foo=([^_]*.txt b)" (fun src ->
      match cmd src with
      | CallExpr
          {
            assigns =
              [
                {
                  array =
                    Some
                      {
                        elems =
                          [
                            {
                              index = None;
                              value = Some { parts = [ Lit ("[^_]*.txt", t) ] };
                            };
                            _;
                          ];
                        _;
                      };
                  _;
                };
              ];
            _;
          } ->
          String.equal (text t) "[^_]*.txt"
      | _ -> false)

(* A parameter expansion which does not parse is a literal of its source
   text. *)
let%test "echo ${a!} b" =
  accepted_as cmd_tree "echo ${a!} b"
    "(CallExpr { args = [{ parts = [(Lit \"echo\")] }; { parts = [(Lit \
     \"${a!}\")] }; { parts = [(Lit \"b\")] }] })"

let%test "echo \"${\"a\"}\"" =
  accepted_as parts_tree "echo \"${\"a\"}\""
    "(DblQuoted { parts = [(Lit \"${\\\"a\\\"}\")] })"

(* Function names *)
let func_name (src : string) (expected : string) : bool =
  match cmd src with
  | FuncDecl { name = Some (value, t); body = { cmd = Some (Block _); _ }; _ }
    ->
      String.equal value expected && String.equal (text t) expected
  | _ -> false

let%test "function foo[x] { :; }" =
  accepted "function foo[x] { :; }" (fun src -> func_name src "foo[x]")

let%test "bar[x]() { :; }" =
  accepted "bar[x]() { :; }" (fun src -> func_name src "bar[x]")

let%test "\"foo\"() { :; }" =
  accepted "\"foo\"() { :; }" (fun src ->
      match cmd src with
      | FuncDecl { name = Some ("foo", t); _ } ->
          String.equal (text t) "\"foo\""
      | _ -> false)

let%test "$a() { :; }" =
  accepted_as cmd_tree "$a() { :; }"
    "(FuncDecl { parens = true; name = (Some \"$a\"); body = { cmd = (Some \
     (Block { stmts = [{ semicolon = (Some ()); cmd = (Some (CallExpr { args = \
     [{ parts = [(Lit \":\")] }] })) } ] })) } })"

(* A word like a[b] which is not an assignment is a command. *)
let%test "a[b] c" =
  accepted_as cmd_tree "a[b] c"
    "(CallExpr { args = [{ parts = [(Lit \"a[\"); (Lit \"b\"); (Lit \"]\")] }; \
     { parts = [(Lit \"c\")] }] })"

(* Invalid UTF-8 *)
let%test "echo a\x80b \xc3" =
  accepted "echo a\x80b \xc3" (fun src ->
      match cmd src with
      | CallExpr
          {
            args =
              [
                _;
                { parts = [ Lit ("a\x80b", t) ] };
                { parts = [ Lit ("\xc3", _) ] };
              ];
            _;
          } ->
          String.equal (text t) "a\x80b"
      | _ -> false)

let%test "echo \"\xff$x\" '\xfe'" =
  accepted_as cmd_tree "echo \"\xff$x\" '\xfe'"
    "(CallExpr { args = [{ parts = [(Lit \"echo\")] }; { parts = [(DblQuoted { \
     parts = [(Lit \"\\255\"); (ParamExp { dollar = (Some ()); short = true; \
     param = (Some \"x\") }) ] }) ] }; { parts = [(SglQuoted { value = \
     \"\\254\" }) ] } ] })"

(* What bash parses only when it runs it *)
let%test "echo `echo &&` b" =
  accepted_as cmd_tree "echo `echo &&` b"
    "(CallExpr { args = [{ parts = [(Lit \"echo\")] }; { parts = [(Lit \"`echo \
     &&`\")] }; { parts = [(Lit \"b\")] }] })"

let%test "cat <<EOF\n$(()a\nEOF\necho b\n" =
  accepted_as stmts_tree "cat <<EOF\n$(()a\nEOF\necho b\n"
    "{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"cat\")] }] })); \
     redirs = [{ close_pos = (Some ()); op = Hdoc; word = { parts = [(Lit \
     \"EOF\")] }; hdoc = (Some { parts = [(Lit \"$(()a\\n\")] }) } ] }\n\
     { cmd = (Some (CallExpr { args = [{ parts = [(Lit \"echo\")] }; { parts = \
     [(Lit \"b\")] } ] })) }"

(* The body of a heredoc is read at the newline after the statements of
   its line. *)
let%test "heredocs before other statements of their line" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers_to src expected 0)
    [
      ( "cat <<EOF; foo\nbody\nEOF\necho c\n",
        [ "cat <<body\n"; "foo"; "echo c" ] );
      ( "foo <<X ; echo c\nxbody\nX\necho d\n",
        [ "foo <<xbody\n"; "echo c"; "echo d" ] );
    ]

(* The same constructs, nested a few times, still parse. *)
let%test "nested constructs which parse" =
  match parse Lenient ("echo " ^ repeated 3 "$((" ^ "1" ^ repeated 3 "))") with
  | { errors = []; _ } -> true
  | _ -> false

(* The fallbacks in a heredoc body do not read past its end. *)
let%test "cat <<EOF\n${a b\nEOF\necho }\necho c\n" =
  recovers_to "cat <<EOF\n${a b\nEOF\necho }\necho c\n"
    [ "cat <<${a b\n"; "echo }"; "echo c" ]
    0

let%test "cat <<EOF\n$((a b\nEOF\necho x\necho c\n" =
  recovers_to "cat <<EOF\n$((a b\nEOF\necho x\necho c\n"
    [ "cat <<$((a b\n"; "echo x"; "echo c" ]
    0

(* In a heredoc body, a command substitution which does not parse is a
   literal, and the others stay commands. *)
let%test "cat <<EOF\n$(rm x)\n$(if)\nEOF\necho c\n" =
  recovers_to "cat <<EOF\n$(rm x)\n$(if)\nEOF\necho c\n"
    [ "cat <<$(rm x)\n$(if)\n"; "echo c" ]
    0

let%test "cat <<EOF\n$(rm x)\n$(if)\nEOF\n" =
  match parse Lenient "cat <<EOF\n$(rm x)\n$(if)\nEOF\n" with
  | {
   file =
     {
       stmts =
         [ { redirs = [ { hdoc = Some { parts = CmdSubst _ :: _ }; _ } ]; _ } ];
     };
   _;
  } ->
      true
  | _ -> false

let%test "echo \"$(if)\"" = upstream_rejects "echo \"$(if)\""

(* A backquote which does not parse inside another attempt is a
   literal, and the rest stays nodes. *)
let%test "echo ${x:-`if` $(rm y)}" =
  match cmd "echo ${x:-`if` $(rm y)}" with
  | CallExpr
      {
        args =
          [
            _;
            {
              parts =
                [ ParamExp { exp = Some { word = Some { parts }; _ }; _ } ];
            };
          ];
        _;
      } ->
      List.exists
        (fun (p : word_part) ->
          match p with
          | CmdSubst _ -> true
          | _ -> false)
        parts
      && List.exists
           (fun (p : word_part) ->
             match p with
             | Lit ("`if`", _) -> true
             | _ -> false)
           parts
  | _ -> false

(* The closing brace of a literal expansion is found after a command
   substitution. *)
let%test "echo ${x b $(echo })}\necho c\n" =
  recovers_to "echo ${x b $(echo })}\necho c\n"
    [ "echo ${x b $(echo })}"; "echo c" ]
    0

(* The value of a literal fallback is read as rune reads it. *)
let%test "echo ${a\\\nb c}" =
  match cmd "echo ${a\\\nb c}" with
  | CallExpr { args = [ _; { parts = [ Lit (value, t) ] } ]; _ } ->
      String.equal value "${ab c}" && String.equal (text t) "${a\\\nb c}"
  | _ -> false

(* Arithmetic which does not parse is a word whose expansions stay
   nodes. *)
let has_cmd_subst (x : arithm_expr option) : bool =
  match x with
  | Some (Word { parts }) ->
      List.exists
        (fun (p : word_part) ->
          match p with
          | CmdSubst _ -> true
          | _ -> false)
        parts
  | _ -> false

let%test "echo $(( $(rm x) a b ))" =
  match arg_parts "echo $(( $(rm x) a b ))" with
  | [ ArithmExp { x; _ } ] -> has_cmd_subst x
  | _ -> false

let%test "(( $(rm x) a b ))" =
  match cmd "(( $(rm x) a b ))" with
  | ArithmCmd { x; _ } -> has_cmd_subst x
  | _ -> false

let%test "echo $[ $(rm x) a ]" =
  match arg_parts "echo $[ $(rm x) a ]" with
  | [ ArithmExp { x; bracket = true; _ } ] -> has_cmd_subst x
  | _ -> false

(* The arithmetic which parses is unchanged. *)
let%test "echo $(( $(rm x) + 1 ))" =
  tree_is parts_tree "echo $(( $(rm x) + 1 ))"
    "(ArithmExp { x = (Some (BinaryArithm { op = Add; x = (Word { parts = \
     [(CmdSubst { stmts = [{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \
     \"rm\")] }; { parts = [(Lit \"x\")] }] })) } ] }) ] }); y = (Word { parts \
     = [(Lit \"1\")] }) })) })"

(* The header of a C-style for and the arguments of let which do not
   parse are words. *)
let%test "for ((i 0;;)); do :; done" =
  accepted_as cmd_tree "for ((i 0;;)); do :; done"
    "(ForClause { do_pos = (Some ()); done_pos = (Some ()); loop = (CStyleLoop \
     { init = (Some (Word { parts = [(Lit \"i 0\")] })) }); do_ = [{ semicolon \
     = (Some ()); cmd = (Some (CallExpr { args = [{ parts = [(Lit \":\")] }] \
     })) } ] })"

let%test "for ((i=0;i<;i++)); do :; done" =
  accepted_as cmd_tree "for ((i=0;i<;i++)); do :; done"
    "(ForClause { do_pos = (Some ()); done_pos = (Some ()); loop = (CStyleLoop \
     { init = (Some (Word { parts = [(Lit \"i=0\")] })); cond = (Some (Word { \
     parts = [(Lit \"i<\")] })); post = (Some (Word { parts = [(Lit \"i++\")] \
     })) }); do_ = [{ semicolon = (Some ()); cmd = (Some (CallExpr { args = [{ \
     parts = [(Lit \":\")] }] })) } ] })"

let%test "let a+" =
  List.for_all
    (fun (src : string) ->
      accepted src (fun src ->
          match cmd src with
          | LetClause { exprs = Word _ :: _; _ } -> true
          | _ -> false))
    [
      "let a+";
      "let a b+";
      "let a+ b";
      "let + a";
      "let a ++";
      "let --$a";
      "let a+~";
      "let a:b";
    ]

(* The subshells of [((] across a gap between segments. *)
let%test "(\n#c\n(echo a); echo b)" =
  let text = "(\n#c\n(echo a); echo b)" in
  let src =
    Bash_source.make ~file:(Fpath.v "test.sh") ~text
      ~converters:(Pos.full_converters_str text)
      ~segments:
        [| { start = 0; end_ = 1 }; { start = 5; end_ = String.length text } |]
  in
  match Bash_parser.parse ~strictness:Lenient ~input_kind:Program src with
  | {
   errors = [];
   file =
     {
       stmts =
         [
           {
             cmd =
               Some
                 (Subshell { stmts = [ { cmd = Some (Subshell _); _ }; _ ]; _ });
             _;
           };
         ];
     };
   _;
  } ->
      true
  | _ -> false

(* The body of [function NAME] can be any compound command. *)
let func_body (src : string) : bool =
  accepted src (fun src ->
      match cmd src with
      | FuncDecl
          { name = Some ("f", _); body = { cmd = Some (CallExpr _); _ }; _ } ->
          false
      | FuncDecl { name = Some ("f", _); body = { cmd = Some _; _ }; _ } -> true
      | _ -> false)

let%test "function f if true; then :; fi" =
  List.for_all func_body
    [
      "function f if true; then :; fi";
      "function f [[ a ]]";
      "function f for x; do :; done";
      "function f while :; do :; done";
      "function f until :; do :; done";
      "function f case x in esac";
      "function f select x; do :; done";
      "function f ( : )";
    ]

let%test "function f() ( : )" =
  tree_is cmd_tree "function f() ( : )"
    "(FuncDecl { rsrv_word = true; parens = true; name = (Some \"f\"); body = \
     { cmd = (Some (Subshell { stmts = [{ cmd = (Some (CallExpr { args = [{ \
     parts = [(Lit \":\")] }] })) } ] })) } })"

(* Function names and loop variables which are words. *)
let%test "function \"f\" { :; }" =
  accepted_as cmd_tree "function \"f\" { :; }"
    "(FuncDecl { rsrv_word = true; name = (Some \"f\"); body = { cmd = (Some \
     (Block { stmts = [{ semicolon = (Some ()); cmd = (Some (CallExpr { args = \
     [{ parts = [(Lit \":\")] }] })) } ] })) } })"

let%test "function $f { :; }" =
  accepted_as cmd_tree "function $f { :; }"
    "(FuncDecl { rsrv_word = true; name = (Some \"$f\"); body = { cmd = (Some \
     (Block { stmts = [{ semicolon = (Some ()); cmd = (Some (CallExpr { args = \
     [{ parts = [(Lit \":\")] }] })) } ] })) } })"

let%test "for 'i' in 1 2 3; do echo $i; done" =
  List.for_all
    (fun ((src, name) : string * string) ->
      accepted src (fun src ->
          match cmd src with
          | ForClause { loop = WordIter { name = Some (n, _); _ }; _ } ->
              String.equal n name
          | _ -> false))
    [
      ("for 'i' in 1 2 3; do echo $i; done", "i");
      ("select 'i' in 1 2 3; do echo $i; done", "i");
      ("for $i in a; do :; done", "$i");
    ]

(* After a redirect, a reserved word is the name of a command. *)
let%test ">f { foo }" =
  List.for_all
    (fun ((src, name) : string * string) ->
      accepted src (fun src ->
          match lenient src with
          | [
           {
             redirs = [ _ ];
             cmd = Some (CallExpr { args = { parts = [ Lit (n, _) ] } :: _; _ });
             _;
           };
          ] ->
              String.equal n name
          | _ -> false))
    [
      (">f { foo }", "{");
      (">f while", "while");
      (">f if", "if");
      (">f case", "case");
      (">f for", "for");
      (">f [[ a ]]", "[[");
      (">f time rm", "time");
      (">f coproc rm x", "coproc");
      (">f function f", "function");
    ]

(* As in bash, the [}] after [>f { echo;] closes nothing. *)
let%test ">f { echo; }" =
  match parse Lenient ">f { echo; }" with
  | {
   errors = [ _ ];
   file =
     {
       stmts =
         [ { redirs = [ _ ]; cmd = Some (CallExpr { args = [ _; _ ]; _ }); _ } ];
     };
   _;
  } ->
      true
  | _ -> false

(* Without a redirect, the reserved words open compound commands. *)
let%test "{ foo; } >f" =
  tree_is stmts_tree "{ foo; } >f"
    "{ cmd = (Some (Block { stmts = [{ semicolon = (Some ()); cmd = (Some \
     (CallExpr { args = [{ parts = [(Lit \"foo\")] }] })) } ] })); redirs = [{ \
     op = RdrOut; word = { parts = [(Lit \"f\")] } } ] }"

(* Upstream has no repeated negation. *)
let%test "Upstream has no repeated negation" =
  match parse Upstream "! a" with
  | { file = { stmts = [ { negated = true; repeated_negations = []; _ } ] }; _ }
    ->
      true
  | _ -> false

(* [time !], arrays with [=], declarations of words like [foo[]]. *)
let%test "time ! foo" =
  List.for_all
    (fun (src : string) ->
      accepted src (fun src ->
          let rec negated_inner (s : stmt) : bool =
            match s.cmd with
            | Some (TimeClause { stmt = Some inner; _ }) ->
                inner.negated || negated_inner inner
            | _ -> false
          in
          List.exists negated_inner (lenient src)))
    [ "time ! foo"; "time -p ! foo"; "! time ! foo" ]

let elements (src : string) : string list =
  match cmd src with
  | CallExpr { assigns = [ { array = Some { elems; _ }; _ } ]; _ } ->
      List.map
        (fun (e : array_elem) ->
          match e.value with
          | Some { parts = [ Lit (v, _) ] } -> v
          | _ -> "?")
        elems
  | _ -> []

let%test "array elements which start with =" =
  all_cases
    (fun ((src, expected) : string * string list) ->
      accepted src (fun src -> List.equal String.equal (elements src) expected))
    [
      ("a=(=x b)", [ "=x"; "b" ]);
      ("a=(==)", [ "==" ]);
      ("a=(=)", [ "=" ]);
      ("a=([x]==)", [ "=" ]);
    ]

let%test "declare foo[]" =
  List.for_all
    (fun (src : string) ->
      accepted src (fun src ->
          match cmd src with
          | DeclClause { args = [ { naked = true; value = Some _; _ } ]; _ } ->
              true
          | _ -> false))
    [ "declare foo[]"; "declare foo[*]]"; "local a[]=1" ]

(* Inputs of mutations which bash accepts. *)
let%test "Inputs of mutations which bash accepts" =
  List.for_all
    (fun (src : string) ->
      match parse Lenient src with
      | { errors = []; _ } -> true
      | _ ->
          Printf.eprintf "rejected: %S\n" src;
          false)
    [
      "${$${foo}";
      "echo ${\"$${needbraces\"}";
      "echo $((f(1 ))2)";
      "echo $(() )";
      "echo $((f(1,))())";
      "let =`echo 3`";
      "let =a$( echo3)";
      "let a=(1++2) b=3+4";
      "let a=(1 + 2) b=3+";
      "let ++i  /dev/null";
      "let +++i >/ dev/null";
      "R[\n-[ a\n]]";
      ">f function foo}{ a;";
    ]

(* A heredoc in a command substitution ends at its stop word followed by
   ')', as in bash. *)
let%test "echo $(cat <<EOF\nfoo\nEOF)" =
  match lenient "echo $(cat <<EOF\nfoo\nEOF)" with
  | [
   {
     cmd =
       Some
         (CallExpr
            {
              args =
                [
                  _;
                  {
                    parts =
                      [
                        CmdSubst
                          {
                            stmts = [ { redirs = [ { hdoc = Some w; _ } ]; _ } ];
                            _;
                          };
                      ];
                  };
                ];
              _;
            });
     _;
   };
  ] -> (
      match w.parts with
      | [ Lit ("foo\n", _) ] -> true
      | _ -> false)
  | _ -> false

(* The token of the literal of a heredoc body ends at the start of the line
   which ends the body, quoted or not, after [<<-] and in a command
   substitution; the token of the value of a single-quoted string ends
   before the null byte which [rune] drops. The control: an expansion in
   the body. *)
let%test "the token of a heredoc body and of a quoted value" =
  all_cases
    (fun ((src, expected) : string * string) ->
      let rec last_lit (stmts : stmt list) : tok option =
        List.find_map
          (fun (s : stmt) ->
            match s with
            | { redirs = [ { hdoc = Some { parts }; _ } ]; _ } -> (
                match List.rev parts with
                | Lit (_, t) :: _ -> Some t
                | _ -> None)
            | {
             cmd =
               Some
                 (CallExpr
                    {
                      assigns =
                        [ { value = Some { parts = [ CmdSubst c ] }; _ } ];
                      _;
                    });
             _;
            } ->
                last_lit c.stmts
            | {
             cmd =
               Some
                 (CallExpr
                    {
                      args =
                        [ _; { parts = [ SglQuoted { value = _, t; _ } ] } ];
                      _;
                    });
             _;
            } ->
                Some t
            | _ -> None)
          stmts
      in
      match last_lit (lenient src) with
      | Some t -> printed_is ~input:src (text t) expected
      | None -> false)
    [
      ("cat <<EOF\na\nb\nEOF\n", "a\nb\n");
      ("cat <<-EOF\n\ta\n\tEOF\n", "\ta\n\t");
      ("cat <<'EOF'\na\nb\nEOF\n", "a\nb\n");
      ("cat <<-'EOF'\n\ta\n\tEOF\n", "\ta\n\t");
      ("x=$(cat <<EOF\na\nEOF)\n", "a\n");
      ("x=$(cat <<'EOF'\na\nEOF)\n", "a\n");
      ("cat <<$x\na\n$x\n", "a\n");
      ("cat <<EOF\na $y\nb\nEOF\n", "\nb\n");
      ("echo '8.\000'", "8.");
      ("echo '8.'", "8.");
    ]

(* A [<<-] body in a command substitution which the end of the input ends
   is read to the end, with its leading tabs, as bash reads it. *)
let%test "a <<- body in a command substitution which does not end" =
  all_cases
    (fun (src : string) ->
      match parse Lenient src with
      | (_ : Bash_parser.parsed) -> true)
    [ "x=$(cat <<-E\nfoo\n"; "x=$(cat <<-E\n\tfoo\n"; "x=$(cat <<-E\n" ]

(* A line [E\\] holds an escaped backslash: it is not joined with the next
   line, and ends no body, as in bash. The control: [E\] is joined. *)
let%test "an escaped backslash at the end of a heredoc line" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers_to src expected 0)
    [
      ("x=$(cat <<E\nE\\\\\n)\necho inbody\nE\n)\n", [ "" ]);
      ("x=$(cat <<E\nEx\\\\\n)\necho inbody\nE\n)\n", [ "" ]);
      ("x=$(cat <<E\nE\\\n)\necho after\n", [ ""; "echo after" ]);
    ]

(* The body of a heredoc inside another body ends with the other body, at
   a line which is not its own stop line: it is not closed there. *)
let%test "a heredoc inside a body which ends at the end of the other body" =
  match lenient "x=$(cat <<A\n$(cat <<B\nfoo\nA)\n" with
  | [
   {
     cmd =
       Some
         (CallExpr
            {
              assigns =
                [
                  {
                    value =
                      Some
                        {
                          parts =
                            [
                              CmdSubst
                                {
                                  stmts =
                                    [
                                      {
                                        redirs =
                                          [ { close_pos = Some _; hdoc; _ } ];
                                        _;
                                      };
                                    ];
                                  _;
                                };
                            ];
                        };
                    _;
                  };
                ];
              _;
            });
     _;
   };
  ] -> (
      (* the inner substitution, which does not close in the body, is a
         literal of its text *)
      match hdoc with
      | Some { parts = [ Lit ("$(cat <<B\nfoo\n", _) ] } -> true
      | _ -> false)
  | _ -> false

(* The constructs of a heredoc body end where the body ends: a [$(] which
   does not close there is a part of the text of the body, which the lines
   after the body do not continue, as in bash. *)
let%test "a construct of a heredoc body does not read past the body" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("echo $(cat <<E\n$(\nE\n)\n", [ "echo $(cat <<$(\n)" ], 0);
      ("cat <<E\n$(\nE\necho )\n", [ "cat <<$(\n" ], 1);
      ("cat <<E\nx=${\nfoo\nE\necho b\n", [ "cat <<x=${\nfoo\n"; "echo b" ], 0);
    ]
  (* an exception to the tree of Upstream, which reads one substitution
     across the line [E] *)
  && recovers_to "cat <<E\n`a\nE\ncat <<F\nb`\nF\n"
       [ "cat <<`a\n"; "cat <<b`\n" ]
       0
  && Int.equal
       (List.length (stmts Upstream "cat <<E\n`a\nE\ncat <<F\nb`\nF\n"))
       1

(* As in bash 5.3, a body ends at a line of its stop word and a [)] in a
   command or a process substitution, also in a subshell inside one, also
   when the delimiter holds an expansion; not in a subshell outside one, nor
   in backquotes. *)
let%test "the stop) rule in command and process substitutions" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("(cat <<E\nE)\nE\n)\n", [ "?" ], 0);
      ("echo $( (cat <<E\nhi\nE)\n)\n", [ "echo $(?)" ], 0);
      ("cat <(cat <<E\nhi\nE)\n", [ "cat ?" ], 0);
      ("echo `cat <<E\nhi\nE)`\n", [ "echo $(cat <<hi\nE))" ], 0);
      ("echo $(cat <<E$x\nE$x)\necho b\n", [ "echo $(cat)"; "echo b" ], 0);
    ]
  && not (List.is_empty (parse Lenient "(cat <<E\nhi\nE)\n").errors)

(* A backslash before a carriage return and a newline escapes no newline
   in a heredoc body, as bash reads the lines with the carriage return. The
   control: without the carriage return, the line [E] is joined with the
   empty line after it, and ends the body. *)
let%test "a backslash before a carriage return in a heredoc body" =
  recovers_to "cat <<E\nE\\\r\n\nE\necho after\n"
    [ "cat <<E\n"; "echo after" ]
    0
  && recovers_to "cat <<E\nE\\\n\nE\necho after\n"
       [ "cat"; "E"; "echo after" ]
       0

(* Stop words after escaped backslashes and escaped newlines, in two
   command substitutions. *)
let%test "stop words after escaped backslashes and newlines" =
  parses_cleanly Lenient
    "if x=$(cat <<EOF\n\
     E\\\\\n\
     \tE\n\
     EOF\\\n\n\
     ); then x=$(cat <<-E\n\
     E\\\n\
     E\\\\\n\
     E\\\n\
     E); fi"

(* A heredoc line is joined with the lines after its escaped newlines
   before it is compared with the stop word, as bash reads it, also in a
   command substitution and after the leading tabs of [<<-]. The control:
   a joined line which holds more than the stop word. *)
let%test "a stop word after an escaped newline" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers_to src expected 0)
    [
      ("x=$(cat <<E\n\\\nE)\necho \"x=[$x]\"\n", [ ""; "echo ?" ]);
      ("x=$(cat <<E\nx\n\\\nE)\n", [ "" ]);
      ("x=$(cat <<E\nx\nE\\\n)\n", [ "" ]);
      ("cat <<E\n\\\nE\necho after\nE\n", [ "cat"; "echo after"; "E" ]);
      ("cat <<E\nE\\\n\necho after\nE\n", [ "cat"; "echo after"; "E" ]);
      ("cat <<-E\n\t\\\n\tE\necho after\nE\n", [ "cat"; "echo after"; "E" ]);
      ("cat <<E\na\\\nE\necho after\nE\n", [ "cat <<aE\necho after\n" ]);
    ]

(* In a heredoc line, a backslash escapes the byte after it, as bash reads
   the line: the newline after three backslashes is escaped, and the line
   is joined with the next one; the control: after two, it is not. *)
let%test "a stop word after a run of backslashes" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers_to src expected 0)
    [
      ( "cat <<E\n\\\\\\\nE\nE\necho after\n",
        [ "cat <<\\\\\\\nE\n"; "echo after" ] );
      ("cat <<E\n\\\\\nE\necho after\n", [ "cat <<\\\\\n"; "echo after" ]);
    ]

let%test "upstream_rejects \"echo $(cat <<EOF\\nfoo\\nEOF)\"" =
  upstream_rejects "echo $(cat <<EOF\nfoo\nEOF)"

(* In backquotes, [\\] is a backslash which escapes no closing backquote,
   and a quote holds no closing backquote, as bash finds the end first. *)
let%test "backslashes and quotes in backquotes" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("echo `\\\\`; echo `x`\n", [ "echo $(\\)"; "echo $(x)" ], 0);
      ("echo `\\\\\\\\`\n", [ "echo $(\\\\)" ], 0);
      ("echo `a\\`b\\`` c\n", [ "echo $(a $(b)) c" ], 0);
    ]

let%test "echo \"`echo '`'`x`\"" =
  parses_cleanly Lenient "echo \"`echo '`'`x`\""

let%test "echo `\\\\`; echo `x`" =
  match parse Upstream "echo `\\\\`; echo `x`" with
  | { errors = _ :: _; _ } -> true
  | _ -> false

(* Inside [$[ ]], the expansions nest nothing. *)
let%test "echo $[ ${x]}" = parses_cleanly Lenient "echo $[ ${x]}"

(* A heredoc delimiter which holds an expansion ends the body at its text. *)
let%test "cat <<`bar`\nx\n`bar`\necho b\n" =
  recovers_to "cat <<`bar`\nx\n`bar`\necho b\n" [ "cat <<x\n"; "echo b" ] 0

let%test "cat <<$(bar)\nx $y\n$(bar)\necho b\n" =
  recovers_to "cat <<$(bar)\nx $y\n$(bar)\necho b\n"
    [ "cat <<x ?\n"; "echo b" ]
    0

(* Whether the text of a node of [src] holds [needle]. *)
let mentions (src : string) (needle : string) : bool =
  let shown = show_file (parse Lenient src).file in
  let n = String.length needle in
  let rec from (i : int) : bool =
    i + n <= String.length shown
    && (String.equal (String.sub shown i n) needle || from (i + 1))
  in
  from 0

(* A construct which failed to parse inside an attempt, without the
   recovery from errors, is read again where the recovery runs. *)
let%test "a construct read again where the recovery runs" =
  let src =
    "x=$(\n\
    \ echo one\n\
    \ b[y]=$(\n\
    \ echo two\n\
    \ fi\n\
    \ echo three\n\
    \ )\n\
    \ echo four\n\
     )\n\
     echo after\n"
  in
  List.for_all (mentions src)
    [ "\"two\""; "\"three\""; "\"four\""; "\"after\"" ]

let%test "x=$(\n echo one\n b[y]=$(\n echo two\n )\n echo four\n)\n" =
  let src = "x=$(\n echo one\n b[y]=$(\n echo two\n )\n echo four\n)\n" in
  List.for_all (mentions src) [ "\"two\""; "\"four\"" ]

(* After the name of [function], a word which is not a literal starts the
   body, as Upstream reads it. *)
let%test "function let- -$a" =
  List.for_all
    (fun (src : string) ->
      match (parse Upstream src, parse Lenient src) with
      | { errors = []; file = up; _ }, { errors = []; file = len; _ } ->
          String.equal (show_file up) (show_file len)
      | _ -> false)
    [ "function let- -$a"; "function declare 0=${o}" ]

(* The body ends before [||], which continues the list of the definition,
   where Upstream reads [... ] || die "x"] as the body. *)
let%test "function [ \"_$OUTPUT\" = \"_$E\" ] || die \"x\"" =
  match lenient "function [ \"_$OUTPUT\" = \"_$E\" ] || die \"x\"" with
  | [
   {
     cmd =
       Some
         (BinaryCmd
           {
             op = OrStmt;
             x =
               {
                 cmd =
                   Some
                     (FuncDecl
                       {
                         name = Some ("[", _);
                         body = { cmd = Some (CallExpr { args; _ }); _ };
                         _;
                       });
                 _;
               };
             y = { cmd = Some (CallExpr _); _ };
             _;
           });
     _;
   };
  ] ->
      Int.equal (List.length args) 4
  | _ -> false

(* As in bash, the body of a function is one command with its redirects:
   an operator after it continues the list or the pipeline of the
   definition, where Upstream reads the rest as the body. *)
let%test "f() { g; } && h" =
  List.for_all
    (fun ((src, op, body_redirs) : string * Bash_token.bin_cmd_operator * int) ->
      match lenient src with
      | [
       {
         cmd =
           Some
             (BinaryCmd
               {
                 op = outer;
                 x =
                   {
                     cmd =
                       Some
                         (FuncDecl
                           {
                             body =
                               { cmd = Some (Block _ | Subshell _); redirs; _ };
                             _;
                           });
                     _;
                   };
                 y = { cmd = Some (CallExpr _); _ };
                 _;
               });
         _;
       };
      ] ->
          Bash_token.equal_bin_cmd_operator outer op
          && Int.equal (List.length redirs) body_redirs
      | _ -> false)
    [
      ("f() { g; } && h", AndStmt, 0);
      ("f() { g; } || h", OrStmt, 0);
      ("f() { g; } | h", Pipe, 0);
      ("f() ( g ) && h", AndStmt, 0);
      ("function f { g; } && h", AndStmt, 0);
      ("function f() { g; } || h", OrStmt, 0);
      (* the redirect after the body is part of the body *)
      ("f() { g; } >out | h", Pipe, 1);
    ]

let%test "true && f() { g; } && h" =
  match lenient "true && f() { g; } && h" with
  | [
   {
     cmd =
       Some
         (BinaryCmd
           {
             op = AndStmt;
             x =
               {
                 cmd =
                   Some
                     (BinaryCmd
                       {
                         op = AndStmt;
                         y =
                           {
                             cmd =
                               Some
                                 (FuncDecl
                                   { body = { cmd = Some (Block _); _ }; _ });
                             _;
                           };
                         _;
                       });
                 _;
               };
             y = { cmd = Some (CallExpr _); _ };
             _;
           });
     _;
   };
  ] ->
      true
  | _ -> false

(* Upstream reads the rest of the list as the body *)
let%test "Upstream: f() { g; } && h" =
  match stmts Upstream "f() { g; } && h" with
  | [ { cmd = Some (FuncDecl { body = { cmd = Some (BinaryCmd _); _ }; _ }); _ } ]
    ->
      true
  | _ -> false

let%test "a quoted name after function" =
  accepted_as cmd_tree "function \"f\" { :; }"
    "(FuncDecl { rsrv_word = true; name = (Some \"f\"); body = { cmd = (Some \
     (Block { stmts = [{ semicolon = (Some ()); cmd = (Some (CallExpr { args = \
     [{ parts = [(Lit \":\")] }] })) } ] })) } })"

let%test "echo $(( a ')' $(rm x) ))" =
  List.for_all
    (fun (src : string) ->
      match arg_parts src with
      | [ ArithmExp { x; _ } ] -> has_cmd_subst x
      | _ -> false)
    [
      "echo $(( a ')' $(rm x) ))";
      "echo $(( a \")\" $(c) ))";
      "echo $[ a ']' $(c) ]";
    ]

let%test "(( a ')' $(c) ))" =
  match cmd "(( a ')' $(c) ))" with
  | ArithmCmd { x; _ } -> has_cmd_subst x
  | _ -> false

let%test "echo ${a[$(c) ']']}" =
  match param_exp "echo ${a[$(c) ']']}" with
  | { index = Some x; _ } -> has_cmd_subst (Some x)
  | _ -> false

let%test "for (( a \";\" $(c); ; )); do :; done" =
  List.for_all
    (fun (src : string) ->
      match cmd src with
      | ForClause { loop = CStyleLoop { init = Some (Word { parts }); _ }; _ }
        ->
          List.length parts > 1
      | _ -> false)
    [
      "for (( a \";\" $(c); ; )); do :; done";
      "for (( a ';' x; ; )); do :; done";
      "for (( a \"b;c\" x; ;)); do :; done";
    ]

(* Inside [$[ ]], an expansion nests nothing: the content which is not a
   word there is a literal. *)
let%test "an expansion which nests nothing in $[ ]" =
  tree_is parts_tree "echo $[ ${x]}"
    "(ArithmExp { bracket = true; x = (Some (Word { parts = [(Lit \" ${x\")] \
     })) }) (Lit \"}\")"

(* Quotes nest in a parameter expansion, also in double quotes and in a
   heredoc body. *)
let%test "echo \"${a b '}' c}\"" =
  tree_is parts_tree "echo \"${a b '}' c}\""
    "(DblQuoted { parts = [(Lit \"${a b '}' c}\")] })"

let%test "cat <<EOF\n${a b '}' $(c) }\nEOF\n" =
  tree_is stmts_tree "cat <<EOF\n${a b '}' $(c) }\nEOF\n"
    "{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"cat\")] }] })); \
     redirs = [{ close_pos = (Some ()); op = Hdoc; word = { parts = [(Lit \
     \"EOF\")] }; hdoc = (Some { parts = [(Lit \"${a b '}' $(c) }\"); (Lit \
     \"\\n\")] }) } ] }"

(* The [))] of arithmetic may be separated by an escaped newline, and
   bash removes escaped newlines inside operators. *)
let%test "echo $(( a b $(c) )\\\n)" =
  List.for_all
    (fun (src : string) ->
      match arg_parts src with
      | [ ArithmExp _ ] -> true
      | _ -> false)
    [
      "echo $(( a b $(c) )\\\n)";
      "echo $\\\n(( a b $(c) ))";
      "echo $(\\\n( 1 + 2 ))";
    ]

let%test "a=1 &\\\n& echo b" =
  match parse Lenient "a=1 &\\\n& echo b" with
  | { errors = []; file = { stmts = [ { cmd = Some (BinaryCmd _); _ } ] }; _ }
    ->
      true
  | _ -> false

(* The control: a command substitution of a subshell. *)
let%test "echo $( (a) )" =
  tree_is parts_tree "echo $( (a) )"
    "(CmdSubst { stmts = [{ cmd = (Some (Subshell { stmts = [{ cmd = (Some \
     (CallExpr { args = [{ parts = [(Lit \"a\")] }] })) } ] })) } ] })"

let%test "the )) of arithmetic separated by a gap" =
  List.for_all
    (fun (parts : string list) ->
      match
        Bash_parser.parse ~strictness:Lenient ~input_kind:Program
          (gap_source parts)
      with
      | {
       errors = [];
       file =
         {
           stmts =
             [
               {
                 cmd =
                   Some
                     (CallExpr
                        {
                          args =
                            [ _; { parts = [ ArithmExp { right; x; _ } ] } ];
                          _;
                        });
                 _;
               };
             ];
         };
       _;
      } ->
          String.equal (text right) "))" && has_cmd_subst x
      | {
       errors = [];
       file = { stmts = [ { cmd = Some (ArithmCmd { right; x; _ }); _ } ] };
       _;
      } ->
          String.equal (text right) "))" && has_cmd_subst x
      | _ -> false)
    [ [ "echo $((a b $(c) )"; ")" ]; [ "((a b $(c) )"; ")" ] ]

(* Exceptions to the tree of Upstream, where Lenient follows bash. *)
let%test "echo `echo 1 '` 2 `echo 3 '`" =
  let src = "echo `echo 1 '` 2 `echo 3 '`" in
  (match parse Upstream src with
    | {
     errors = [];
     file = { stmts = [ { cmd = Some (CallExpr { args = [ _; _ ]; _ }); _ } ] };
     _;
    } ->
        true
    | _ -> false)
  &&
  match cmd src with
  | CallExpr
      {
        args =
          [
            _;
            {
              parts =
                [ Lit ("`echo 1 '`", _); Lit (" 2 ", _); Lit ("`echo 3 '`", _) ];
            };
          ];
        _;
      } ->
      true
  | CallExpr
      {
        args =
          [
            _;
            { parts = [ Lit ("`echo 1 '`", _) ] };
            { parts = [ Lit ("2", _) ] };
            { parts = [ Lit ("`echo 3 '`", _) ] };
          ];
        _;
      } ->
      true
  | _ -> false

let%test "echo $(\\\n( 1 + 2 ))" =
  let src = "echo $(\\\n( 1 + 2 ))" in
  (match parse Upstream src with
    | {
     errors = [];
     file =
       {
         stmts =
           [
             {
               cmd =
                 Some (CallExpr { args = [ _; { parts = [ CmdSubst _ ] } ]; _ });
               _;
             };
           ];
       };
     _;
    } ->
        true
    | _ -> false)
  &&
  match arg_parts src with
  | [ ArithmExp { x = Some (BinaryArithm _); _ } ] -> true
  | _ -> false

(* The token after the arguments of let is read as a shell token. *)
let%test "The token after the arguments of let is read as a shell token" =
  List.for_all
    (fun (src : string) ->
      match parse Lenient src with
      | {
       errors = [];
       file =
         {
           stmts =
             [
               {
                 cmd =
                   Some (BinaryCmd { y = { cmd = Some (CallExpr _); _ }; _ });
                 _;
               };
             ];
         };
       _;
      } ->
          true
      | _ -> false)
    [ "let a=1 |& cat"; "let a=1 | cat"; "let a=1 && cat" ]

let%test "let a=1 >&2" =
  List.for_all
    (fun (src : string) ->
      match parse Lenient src with
      | {
       errors = [];
       file = { stmts = [ { cmd = Some (LetClause _); redirs = [ _ ]; _ } ] };
       _;
      } ->
          true
      | _ -> false)
    [
      "let a=1 >&2";
      "let a=1 <&3";
      "let a=1 >|f";
      "let a=1 <<<x";
      "let \"a = 1\" <>f";
    ]

let%test "let a=1 <(x)" =
  tree_is cmd_tree "let a=1 <(x)"
    "(LetClause { exprs = [(Word { parts = [(Lit \"a=1\")] }); (Word { parts = \
     [(ProcSubst { op = CmdIn; stmts = [{ cmd = (Some (CallExpr { args = [{ \
     parts = [(Lit \"x\")] }] })) } ] }) ] }) ] })"

(* A heredoc whose unquoted delimiter holds an expansion ends at the line
   of the text of the delimiter, and its body keeps its expansions. *)
let body_parts (src : string) : word_part list =
  match lenient src with
  | { redirs = [ { hdoc = Some { parts }; _ } ]; _ } :: _ -> parts
  | _ -> []

let%test "the expansions of a heredoc body whose delimiter holds an expansion" =
  List.for_all
    (fun (src : string) ->
      List.exists
        (fun (p : word_part) ->
          match p with
          | CmdSubst
              {
                stmts =
                  [
                    {
                      cmd =
                        Some
                          (CallExpr
                             { args = [ { parts = [ Lit ("c", _) ] } ]; _ });
                      _;
                    };
                  ];
                _;
              } ->
              true
          | _ -> false)
        (body_parts src)
      && Int.equal (List.length (lenient src)) 2)
    [
      "cat <<$x\na $(c) b\n$x\necho after\n";
      "cat <<a$(b)\nx $(c)\na$(b)\necho after\n";
      "cat <<-$x\n\ta $(c)\n\t$x\necho after\n";
    ]

(* A line after an escaped newline does not end the body. *)
let%test "cat <<$x\na\\\n$x\nb\n$x\necho after\n" =
  Int.equal (List.length (lenient "cat <<$x\na\\\n$x\nb\n$x\necho after\n")) 2

(* The control: a literal delimiter. *)
let%test "cat <<EOF\na $(c) b\nEOF\n" =
  match body_parts "cat <<EOF\na $(c) b\nEOF\n" with
  | [ Lit ("a ", _); CmdSubst _; Lit (" b\n", _) ] -> true
  | _ -> false

(* The recovery reads the tokens of a failed statement with the lexer and
   its words with the parser: the groups inside expansions close where the
   parse closes them. *)
let%test "the tokens of a failed statement are read by the lexer" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("echo ${x//(/y} )\necho b\necho c\n", [ "echo b"; "echo c" ], 1);
      ("echo ${a[(]} )\necho b\n", [ "echo b" ], 1);
      ("echo $[ ( ] )\necho b\n", [ "echo b" ], 1);
      ("echo ${x//(/y}\necho b\n", [ "echo ?"; "echo b" ], 0);
    ]

(* A delimiter in [$'...'] has the value of its escapes, as in bash. *)
let%test "cat <<$'E\\'F'\nbody\nE'F\necho after\n" =
  recovers_to "cat <<$'E\\'F'\nbody\nE'F\necho after\n"
    [ "cat <<body\n"; "echo after" ]
    0

(* The values of [\c] escapes, as bash 5.3 expands them. *)
let%test "the control characters of \\c escapes" =
  all_cases
    (fun ((raw, expected) : string * string) ->
      String.equal (Bash_lenient.ansi_c_value raw) expected
      ||
      (Printf.eprintf "%S: %S\n" raw (Bash_lenient.ansi_c_value raw);
       false))
    [
      ({|\c?|}, "\x7f");
      ({|\c1|}, "\x11");
      ({|\ca|}, "\x01");
      ({|\cA|}, "\x01");
      ({|\c[|}, "\x1b");
      ({|\c~|}, "\x1e");
      ({|\c\\|}, "\x1c");
      ({|\c\x|}, "\x1cx");
      ("\\c\xc3\xa9", "\x03\xa9");
      ({|a\c|}, {|a\c|});
    ]

(* The arguments of let are words, where [<], [>], [|], [&] are operators,
   as in bash: [let a=1<<2] has a heredoc. *)
let%test "shell operators in the arguments of let" =
  recovers_to "let a=1<<2\necho b\n2\necho c\n" [ "? <<echo b\n"; "echo c" ] 0

let%test "let a=1>2" =
  tree_is stmts_tree "let a=1>2"
    "{ cmd = (Some (LetClause { exprs = [(Word { parts = [(Lit \"a=1\")] })] \
     })); redirs = [{ op = RdrOut; word = { parts = [(Lit \"2\")] } } ] }"

(* The controls: operators in quotes and in expansions are arithmetic. *)
let%test "The controls: operators in quotes and in expansions are arithmetic" =
  List.for_all
    (fun (src : string) ->
      match (parse Upstream src, parse Lenient src) with
      | { errors = []; file = up; _ }, { errors = []; file = len; _ } ->
          String.equal (show_file up) (show_file len)
      | _ -> false)
    [ "let a=$((1<2))"; "let \"a=1<2\""; "let a=1+2 b=3"; "let 'a = 1 | 2'" ]

(* A valid file with deep nesting does not change how later constructs are
   read. *)
let%test "$((echo " =
  let nested =
    repeated 20 "$((echo " ^ String.make 20_000 'x' ^ repeated 20 ") )"
  in
  match
    parse Lenient
      ("x=" ^ nested ^ "\necho $((1+2))\necho ${a:-b}\necho ${a[1]}\n")
  with
  | {
   errors = [];
   file =
     {
       stmts =
         [
           _;
           {
             cmd =
               Some
                 (CallExpr
                    {
                      args =
                        [
                          _;
                          {
                            parts =
                              [ ArithmExp { x = Some (BinaryArithm _); _ } ];
                          };
                        ];
                      _;
                    });
             _;
           };
           _;
           _;
         ];
     };
   _;
  } ->
      true
  | _ -> false

(* As in bash, [a=(1)x] assigns the word [(1)x], and an assignment after
   coproc starts a simple command. *)
let%test "a=(1)x" =
  accepted_as cmd_tree "a=(1)x"
    "(CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \"a\"); value = \
     (Some { parts = [(Lit \"(1)\"); (Lit \"x\")] }) } ] })"

let%test "coproc a=(1)x" =
  accepted_as cmd_tree "coproc a=(1)x"
    "(CoprocClause { stmt = { cmd = (Some (CallExpr { assigns = [{ eq_pos = \
     (Some ()); name = (Some \"a\"); value = (Some { parts = [(Lit \"(1)\"); \
     (Lit \"x\")] }) } ] })) } })"

let%test "coproc a=1 cat" =
  tree_is cmd_tree "coproc a=1 cat"
    "(CoprocClause { stmt = { cmd = (Some (CallExpr { assigns = [{ eq_pos = \
     (Some ()); name = (Some \"a\"); value = (Some { parts = [(Lit \"1\")] }) \
     } ]; args = [{ parts = [(Lit \"cat\")] }] })) } })"

(* The controls: an array, and a coproc with a name. *)
let%test "a=(1) x" =
  tree_is cmd_tree "a=(1) x"
    "(CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \"a\"); array = \
     (Some { elems = [{ value = (Some { parts = [(Lit \"1\")] }) } ] }) } ]; \
     args = [{ parts = [(Lit \"x\")] }] })"

let%test "coproc foo { a; }" =
  tree_is cmd_tree "coproc foo { a; }"
    "(CoprocClause { name = (Some { parts = [(Lit \"foo\")] }); stmt = { cmd = \
     (Some (Block { stmts = [{ semicolon = (Some ()); cmd = (Some (CallExpr { \
     args = [{ parts = [(Lit \"a\")] }] })) } ] })) } })"

(* Bash reads [<((...))] and the command substitution of [$((] which is not
   arithmetic as text without comments, which it parses when it runs it. *)
let%test "<(( and $(( which do not parse are literals" =
  List.for_all
    (fun (src : string) ->
      match parse Lenient src with
      | { errors = []; _ } -> true
      | _ ->
          Printf.eprintf "rejected: %S\n" src;
          false)
    [
      "<((#))";
      "cat <((#((\"\"))))";
      "echo $(((()) #)&)";
      "echo $(() #)''";
      "<()$((#)\"\"())";
    ]

(* A process substitution nests in a parameter expansion, with the
   patterns of its case. *)
let%test "echo ${x b $(case x in txt)b};(1)esac)}" =
  tree_is parts_tree "echo ${x b $(case x in txt)b};(1)esac)}"
    "(Lit \"${x b $(case x in txt)b};(1)esac)}\")"

let%test "echo ${x b >(y)}" =
  tree_is parts_tree "echo ${x b >(y)}" "(Lit \"${x b >(y)}\")"

(* The control: a process substitution which parses. *)
let%test "echo <((a))" =
  tree_is parts_tree "echo <((a))"
    "(ProcSubst { op = CmdIn; stmts = [{ cmd = (Some (Subshell { stmts = [{ \
     cmd = (Some (CallExpr { args = [{ parts = [(Lit \"a\")] }] })) } ] })) } \
     ] })"

(* The line which ends a heredoc whose delimiter holds an expansion is read
   across a gap between segments. *)
let%test "cat <<$x\nbody\n$" =
  match
    Bash_parser.parse ~strictness:Lenient ~input_kind:Program
      (gap_source [ "cat <<$x\nbody\n$"; "x\necho after\n" ])
  with
  | {
   errors = [];
   file =
     {
       stmts =
         [
           {
             redirs = [ { hdoc = Some { parts = [ Lit ("body\n", _) ] }; _ } ];
             _;
           };
           _;
         ];
     };
   _;
  } ->
      true
  | _ -> false

(* Inputs which bash accepts: redirects among the arguments of a
   declaration, select after coproc, a word [NAME[...]] in command
   position, [$[] and [${] in the content of [((]. *)
let%test "redirects among the arguments of a declaration" =
  List.for_all
    (fun (src : string) ->
      match parse Lenient src with
      | { errors = []; _ } -> true
      | _ ->
          Printf.eprintf "rejected: %S\n" src;
          false)
    [
      "readonly<3 -";
      "local<a \"\"";
      "declare a >f b";
      "coproc select x in a; do :; done";
      "a[)]";
      "foo[ x ]";
      "(($[))";
      "echo $((${a:-))}1";
    ]

let%test "foo[ x ] y" =
  tree_is cmd_tree "foo[ x ] y"
    "(CallExpr { args = [{ parts = [(Lit \"foo[\"); (Lit \" x \"); (Lit \
     \"]\")] }; { parts = [(Lit \"y\")] }] })"

let%test "declare a >f b" =
  tree_is stmts_tree "declare a >f b"
    "{ cmd = (Some (DeclClause { variant = \"declare\"; args = [{ naked = \
     true; name = (Some \"a\") }; { naked = true; name = (Some \"b\") } ] })); \
     redirs = [{ op = RdrOut; word = { parts = [(Lit \"f\")] } } ] }"

(* The expansions of the subscript remain nodes. *)
let%test "a[$(c) )] y" =
  tree_is cmd_tree "a[$(c) )] y"
    "(CallExpr { args = [{ parts = [(Lit \"a[\"); (CmdSubst { stmts = [{ cmd = \
     (Some (CallExpr { args = [{ parts = [(Lit \"c\")] }] })) } ] }); (Lit \" \
     )\"); (Lit \"]\")] }; { parts = [(Lit \"y\")] }] })"

(* The control: an assignment to an element. *)
let%test "a[x]=1" =
  tree_is cmd_tree "a[x]=1"
    "(CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \"a\"); index = \
     (Some (Word { parts = [(Lit \"x\")] })); value = (Some { parts = [(Lit \
     \"1\")] }) } ] })"

(* A declaration argument [NAME[...]] extends to the matching [']'], and
   [a=(1 2)y] in a declaration assigns a word, as in bash. *)
let%test "(typeset a[)<])" =
  List.for_all
    (fun (src : string) -> parses_cleanly Lenient src)
    [ "(typeset a[)<])"; "typeset a[<<]" ]

let%test "declare a=(1 2)y" =
  tree_is cmd_tree "declare a=(1 2)y"
    "(DeclClause { variant = \"declare\"; args = [{ eq_pos = (Some ()); name = \
     (Some \"a\"); value = (Some { parts = [(Lit \"(1 2)\"); (Lit \"y\")] }) } \
     ] })"

(* A heredoc whose delimiter holds an expansion and whose body starts with
   an escaped newline or a null byte does not raise. *)
let%test "cat <<$x\n\\\n" =
  List.for_all
    (fun (src : string) ->
      List.for_all
        (fun (input_kind : AST_bash.input_kind) ->
          match
            Bash_parser.parse ~strictness:Lenient ~input_kind (source src)
          with
          | (_ : Bash_parser.parsed) -> true
          | exception Invalid_argument _ -> false)
        [ Program; Pattern ])
    [ "cat <<$x\n\\\n"; "declare<<$x\nlet\\\n\000"; "cat <<$x\nbody\n$x\n" ]

(* The end of the input is the end of the program, which text may
   follow. *)
let%test "cat <<$x\nbody\n" =
  let close_pos (src : Bash_source.t) : bool =
    match Bash_parser.parse ~strictness:Lenient ~input_kind:Program src with
    | { file = { stmts = [ { redirs = [ { close_pos; _ } ]; _ } ] }; _ } ->
        Option.is_some close_pos
    | _ -> false
  in
  let text = "cat <<$x\nbody\n" in
  let alone = source text in
  let followed =
    let full = text ^ "RUN more\n" in
    Bash_source.make ~file:(Fpath.v "test.sh") ~text:full
      ~converters:(Pos.full_converters_str full)
      ~segments:[| { start = 0; end_ = String.length text } |]
  in
  Bool.equal (close_pos alone) (close_pos followed)

(* An escaped newline across a gap between segments is removed from a
   name. *)
let%test "response\\" =
  match
    Bash_parser.parse ~strictness:Upstream ~input_kind:Program
      (gap_source [ "response\\"; "\n=\"x\"" ])
  with
  | {
   errors = [];
   file =
     {
       stmts =
         [
           {
             cmd =
               Some (CallExpr { assigns = [ { name = Some (_, t); _ } ]; _ });
             _;
           };
         ];
     };
   _;
  } ->
      String.equal (text t) "response"
  | _ -> false

(* The control: nested parentheses which close. *)
let%test "echo $(( (1 + (2)) * 3 ))" =
  tree_is parts_tree "echo $(( (1 + (2)) * 3 ))"
    "(ArithmExp { x = (Some (BinaryArithm { op = Mul; x = (ParenArithm { x = \
     (BinaryArithm { op = Add; x = (Word { parts = [(Lit \"1\")] }); y = \
     (ParenArithm { x = (Word { parts = [(Lit \"2\")] }) }) }) }); y = (Word { \
     parts = [(Lit \"3\")] }) })) })"

let%test "echo $(( (a b) (c) ))" =
  tree_is parts_tree "echo $(( (a b) (c) ))"
    "(ArithmExp { x = (Some (Word { parts = [(Lit \" (a b) (c) \")] })) })"

(* The controls: subscripts which close and do not parse as arithmetic. *)
let%test "a[x y]=1" =
  List.for_all
    (fun (src : string) -> parses_cleanly Lenient src)
    [ "a[x y]=1"; "echo ${a[x y]}"; "a=([x y]=1)"; "declare a[x y]=1" ]

(* The control: [((] which closes with [))] is arithmetic, or subshells. *)
let%test "(( a b ))" =
  match (cmd "(( a b ))", cmd "((a) )") with
  | ArithmCmd _, Subshell { stmts = [ { cmd = Some (Subshell _); _ } ]; _ } ->
      true
  | _ -> false

(* The recovery continues past a newline after an operator which needs a
   command, as bash does. *)
let%test "the recovery continues past a newline after an operator" =
  all_cases
    (fun ((src, expected, errors) : string * string list * int) ->
      recovers_to src expected errors)
    [
      ("a ) &&\n  b\necho c\n", [ " && b"; "echo c" ], 1);
      ("a |\nb )\necho c\n", [ "a && "; "echo c" ], 1);
      ("a ) ||\n b\necho c\n", [ " && b"; "echo c" ], 1);
    ]

(* After an assignment, a word [NAME[...]] which is not an assignment is
   the name of the command. *)
let%test "a word NAME[...] after an assignment" =
  List.for_all
    (fun (src : string) ->
      match cmd src with
      | CallExpr { assigns = [ _ ]; args = { parts = Lit ("a[", _) :: _ } :: _ }
        ->
          true
      | _ -> false)
    [ "x=1 a[x]"; "x=1 a[ b ] env"; "x=1 a[)] env"; "x=1 >f a[x]"; "x=1 a[x]y" ]

(* The control: an assignment to an element after an assignment. *)
let%test "x=1 a[x]=2 cmd" =
  tree_is cmd_tree "x=1 a[x]=2 cmd"
    "(CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \"x\"); value = \
     (Some { parts = [(Lit \"1\")] }) }; { eq_pos = (Some ()); name = (Some \
     \"a\"); index = (Some (Word { parts = [(Lit \"x\")] })); value = (Some { \
     parts = [(Lit \"2\")] }) } ]; args = [{ parts = [(Lit \"cmd\")] }] })"

(* The control: a heredoc with a word. *)
let%test "cat <<E ;echo b\nbody\nE\necho d\n" =
  recovers_to "cat <<E ;echo b\nbody\nE\necho d\n"
    [ "cat <<body\n"; "echo b"; "echo d" ]
    0

(* A process substitution in the word of a parameter expansion, which bash
   runs: in a pattern, and outside double quotes in any word but that of
   [@]. *)
let proc_substs (src : string) : int =
  let rec count_in_word (w : word) : int =
    List.fold_left
      (fun (n : int) (p : word_part) -> n + count_in_part p)
      0 w.parts
  and count_in_part (p : word_part) : int =
    match p with
    | ProcSubst _ -> 1
    | DblQuoted q ->
        List.fold_left
          (fun (n : int) (p : word_part) -> n + count_in_part p)
          0 q.parts
    | ParamExp { exp = Some { word = Some w; _ }; _ } -> count_in_word w
    | ParamExp { repl = Some { orig; with_; _ }; _ } ->
        let count (w : word option) : int =
          Option.fold ~none:0 ~some:count_in_word w
        in
        count orig + count with_
    | _ -> 0
  in
  List.fold_left
    (fun (n : int) (p : word_part) -> n + count_in_part p)
    0 (arg_parts src)

let%test "process substitutions in the words of expansions" =
  List.for_all
    (fun ((src, n) : string * int) ->
      Int.equal (proc_substs src) n
      ||
      (Printf.eprintf "%S: %d process substitutions\n" src (proc_substs src);
       false))
    [
      ("echo ${x%<(rm -rf a)}", 1);
      ("echo ${x#<(a)}", 1);
      ("echo ${x/b/<(a)}", 1);
      ("echo ${x/<(a)/b}", 1);
      ("echo ${x:-<(a)}", 1);
      ("echo ${x:+>(a)}", 1);
      ("echo \"${x%<(rm a)}\"", 1);
      ("echo \"${x/b/<(a)}\"", 1);
      ("echo ${x%<({ x; })}", 1);
      ("echo ${x:-<(echo })}", 1);
      (* the controls *)
      ("echo \"${x:-<(a)}\"", 0);
      ("echo \"${x:+<(a)}\"", 0);
      ("echo ${x:-a<b}", 0);
    ]

(* Backquotes which do not close are read with the recovery, which closes
   them at the end of the input: their commands stay inside. *)
let%test "echo `\nrm -rf x\n)\necho d\n" =
  match parse Lenient "echo `\nrm -rf x\n)\necho d\n" with
  | {
   file =
     {
       stmts =
         [
           {
             cmd =
               Some
                 (CallExpr
                    {
                      args =
                        [ _; { parts = [ CmdSubst { backquotes = true; _ } ] } ];
                      _;
                    });
             _;
           };
         ];
     };
   errors;
   _;
  } ->
      Int.equal (List.length errors) 2
  | _ -> false

(* The control: backquotes which close and do not parse are a literal. *)
let%test "echo `if`" = tree_is parts_tree "echo `if`" "(Lit \"`if`\")"

(* When [$((] is not arithmetic, bash reads the substitution as text: the
   heredocs opened in it which it leaves pending have no body. *)
let%test "echo \"[$((cat <<E) )]\" &&\necho X\nE\necho Y\n" =
  recovers_to "echo \"[$((cat <<E) )]\" &&\necho X\nE\necho Y\n"
    [ "echo ? && echo X"; "E"; "echo Y" ]
    0

(* The control: a heredoc in a command substitution reads the lines after
   it. *)
let%test "echo $(cat <<E)\nbody\nE\necho Y\n" =
  recovers_to "echo $(cat <<E)\nbody\nE\necho Y\n"
    [ "echo $(cat <<body\n)"; "echo Y" ]
    0

let%test "the error of a nesting deeper than the limit" =
  match
    parse Lenient ("echo " ^ repeated 9_990 "$(" ^ "a" ^ repeated 9_990 ")")
  with
  | { errors = [ Parse_error { text; _ } ]; file = { stmts = [] }; _ } ->
      String.equal text "nesting is deeper than 10000 levels"
  | _ -> false

(* The control: a deep nesting under the limit parses. *)
let%test "a deep nesting under the limit" =
  match
    parse Lenient ("echo " ^ repeated 2_000 "$(" ^ "a" ^ repeated 2_000 ")")
  with
  | { errors = []; _ } -> true
  | _ -> false

(* A token ends before the carriage return of a carriage return and a
   newline, and before a null byte, which the lexer drops; with Lenient, a
   literal too. *)
let%test "if a; then\r\n b\r\nfi\r\n" =
  List.for_all
    (fun (strictness : Bash_parser_state.strictness) ->
      match parse strictness "if a; then\r\n b\r\nfi\r\n" with
      | {
       errors = [];
       file =
         {
           stmts =
             [
               { cmd = Some (IfClause { then_pos = Some t; fi_pos = f; _ }); _ };
             ];
         };
       _;
      } ->
          String.equal (text t) "then" && String.equal (text f) "fi"
      | _ -> false)
    [ Upstream; Lenient ]

let%test "echo \"a\"\000b" =
  match arg_parts "echo \"a\"\000b" with
  | DblQuoted { right; _ } :: _ -> String.equal (text right) "\""
  | _ -> false

let%test "a literal ends before a dropped carriage return or null byte" =
  List.for_all
    (fun (src : string) ->
      match lenient src with
      | [
       {
         cmd = Some (CallExpr { args = [ _; { parts = [ Lit (_, t) ] } ]; _ });
         _;
       };
      ] ->
          String.equal (text t) "foo"
      | _ -> false)
    [ "echo foo\r\n"; "echo foo\000\n" ]

(* With Upstream, a literal ends where upstream's [ValueEnd] does, after
   the carriage return. *)
let%test "echo foo\r\n" =
  match parse Upstream "echo foo\r\n" with
  | {
   file =
     {
       stmts =
         [
           {
             cmd =
               Some (CallExpr { args = [ _; { parts = [ Lit (_, t) ] } ]; _ });
             _;
           };
         ];
     };
   _;
  } ->
      String.equal (text t) "foo\r"
  | _ -> false

(* The error of a construct which does not close is at the token which
   opens it, with the text that upstream reports without the recovery. *)
let%test "the error of a construct which does not close" =
  List.for_all
    (fun ((src, pos, expected) : string * int * string) ->
      match parse Lenient src with
      | {
       errors = [ Parse_error { pos = p; text; _ } ];
       file = { stmts = _ :: _ };
       _;
      } ->
          (Int.equal p pos && String.equal text expected)
          ||
          (Printf.eprintf "%S: %d %s\n" src p text;
           false)
      | _ -> false)
    [
      ("foo() {\neval c\n", 6, "reached EOF without matching `{` with `}`");
      ("if a; then\n b\n", 0, "`if` statement must end with `fi`");
      ("x=$(\n a\n", 2, "reached EOF without matching `$(` with `)`");
      ("( a\nb\n", 0, "reached EOF without matching `(` with `)`");
      ("echo \"a\n", 5, "reached EOF without closing quote `\"`");
    ]

(* In a group, [$((] which closes with [))] is arithmetic, read without
   comments. *)
let%test "${\"$((#))\"}" =
  List.for_all
    (fun (src : string) -> parses_cleanly Lenient src)
    [ "${\"$((#))\"}"; "echo ${x b $((#))}" ]

(* The control: a command substitution in a group keeps its comments. *)
let%test "echo ${x b $( (a) #)\n)}" =
  tree_is parts_tree "echo ${x b $( (a) #)\n)}" "(Lit \"${x b $( (a) #)\\n)}\")"

(* The context of a heredoc body is restored after a nested heredoc: the
   [stop)] rule of a command substitution does not leak to the outer
   body. *)
let%test "nested heredoc context" =
  recovers_to "cat <<A\n$(cat <<B\nx\nB\n)\nA)\nA\necho after\n"
    [ "cat <<$(cat <<x\n)\nA)\n"; "echo after" ]
    0

(* The end of a heredoc body follows the [stop)] rule in a command
   substitution, also where the parser finds it. *)
let%test "stop) in a command substitution" =
  recovers_to "echo $(cat <<EOF\n${a b\nEOF)\necho }\necho c\n"
    [ "echo $(cat <<${a b\n)"; "echo }"; "echo c" ]
    0

(* A backquote which closes backquotes ends a statement that the recovery
   skips, also when the quote state is not that of backquotes. *)
let%test "a failed word before an escaped backquote terminates" =
  all_cases
    (fun (src : string) ->
      Int.equal (List.length (parse Lenient src).file.stmts) 1)
    [ "`(@(\\`"; "`(${\\`" ]

(* After the subscript of an assignment, only a literal holds the [=]: a
   word after [a[=1]] is a command name, as bash runs it. *)
let%test "a[=1] followed by a word which is not a literal" =
  all_cases
    (fun (src : string) ->
      match cmd src with
      | CallExpr { assigns = []; args = [ _ ] } -> true
      | _ -> false)
    [ "a[=1]$x"; "a[=x]\"y\""; "a[=x]`y`"; "a[=x]'y'"; "a[=x]$\\\ny" ]

(* The control: a literal [=] after the subscript assigns. *)
let%test "a[=1]=$x" =
  match cmd "a[=1]=$x" with
  | CallExpr { assigns = [ { value = Some _; _ } ]; args = [] } -> true
  | _ -> false

(* Random short inputs of the bytes which nest, quote, escape or are
   removed, in segments separated by gaps: each parse, in both
   strictnesses and input kinds, returns, without an exception. *)
let fuzz_pieces : string array =
  [|
    "`";
    "\\";
    "\\`";
    "\\\n";
    "\000";
    "\r\n";
    "(";
    ")";
    "{";
    "}";
    "[";
    "]";
    "$";
    "$(";
    "${";
    "$((";
    "$[";
    "@(";
    "<(";
    "\"";
    "'";
    " ";
    "\n";
    ";";
    "&";
    "|";
    "<";
    ">";
    "<<";
    "<<-";
    "\t";
    "<<E\n";
    "$(cat <<E\n";
    "x=$(cat <<-E\n";
    "E";
    "E)";
    "=";
    "+=";
    "a";
    "x";
    "#";
    ":";
    "-";
    "%";
    "EOF";
    "case";
    " in ";
    "esac";
    "[[";
    "]]";
  |]

let fuzz_input (rng : Random.State.t) : string list =
  List.init
    (1 + Random.State.int rng 3)
    (fun (_ : int) ->
      String.concat ""
        (List.init (Random.State.int rng 7) (fun (_ : int) ->
             fuzz_pieces.(Random.State.int rng (Array.length fuzz_pieces)))))

let%test "random inputs parse without an exception" =
  let rng = Random.State.make [| 3 |] in
  all_cases
    (fun (parts : string list) ->
      List.for_all
        (fun ((strictness, input_kind) :
               Bash_parser_state.strictness * input_kind) ->
          match
            Bash_parser.parse ~strictness ~input_kind (gap_source parts)
          with
          | (_ : Bash_parser.parsed) -> true
          | exception exn ->
              Printf.eprintf "%S: %s\n"
                (String.concat "#c\n" parts)
                (Printexc.to_string exn);
              false)
        [
          (Upstream, Program);
          (Lenient, Program);
          (Upstream, Pattern);
          (Lenient, Pattern);
        ])
    (List.init 20_000 (fun (_ : int) -> fuzz_input rng))

(* An escaped newline inside an operator is removed, as bash removes it
   before it reads the operator. *)
let%test "an escaped newline inside the operator of an expansion" =
  all_cases
    (fun ((src, op) : string * Bash_token.par_exp_operator) ->
      match param_exp src with
      | { exp = Some { op = got; _ }; slice = None; _ } ->
          Bash_token.equal_par_exp_operator got op
      | _ -> false)
    [
      ("echo ${x:\\\n-yy}", DefaultUnsetOrNull);
      ("echo ${x%\\\n%c}", RemLargeSuffix);
      ("echo ${x,\\\n,}", LowerAll);
      (* the controls: operators of one rune before a newline *)
      ("echo ${x%\\\nc}", RemSmallSuffix);
      ("echo ${x,\\\nc}", LowerFirst);
    ]

let%test "an escaped newline inside an arithmetic operator" =
  all_cases
    (fun ((src, op) : string * Bash_token.bin_arit_operator) ->
      match arg_parts src with
      | [ ArithmExp { x = Some (BinaryArithm { op = got; _ }); _ } ] ->
          Bash_token.equal_bin_arit_operator got op
      | _ -> false)
    [
      ("echo $((1<\\\n<2))", Shl);
      ("echo $((2*\\\n*3))", Pow);
      (* the control *)
      ("echo $((1<\\\n2))", Lss);
    ]

let%test "((a +\\\n= 1))" =
  match cmd "((a +\\\n= 1))" with
  | ArithmCmd { x = Some (BinaryArithm { op = AddAssgn; _ }); _ } -> true
  | _ -> false

let%test "an escaped newline inside ;;&" =
  match cmd "case x in a);;\\\n& b) ;; esac" with
  | CaseClause
      {
        items = [ Case_item { op = Resume; _ }; Case_item { op = Break; _ } ];
        _;
      } ->
      true
  | _ -> false

let%test "an escaped newline inside @(" =
  match arg_parts "echo @\\\n(a)" with
  | [ ExtGlob { op = GlobOne; _ } ] -> true
  | _ -> false

(* [((] which does not close is two subshells, at the first and the second
   parenthesis, also before a backslash removed for backquotes. *)
let%test "the subshells of (( which does not close" =
  all_cases
    (fun ((src, expected) : string * int list) ->
      let rec lparens (s : stmt) : int list =
        match s.cmd with
        | Some (Subshell { lparen; stmts; _ }) ->
            Tok.bytepos_of_tok lparen :: List.concat_map lparens stmts
        | Some (CallExpr { args; _ }) ->
            List.concat_map
              (fun (w : word) ->
                List.concat_map
                  (fun (p : word_part) ->
                    match p with
                    | CmdSubst c -> List.concat_map lparens c.stmts
                    | _ -> [])
                  w.parts)
              args
        | _ -> []
      in
      let got = List.concat_map lparens (parse Lenient src).file.stmts in
      List.equal Int.equal got expected
      ||
      (Printf.eprintf "%S: %s\n" src
         (String.concat " " (List.map string_of_int got));
       false))
    [ ("echo `((\\`", [ 6; 7 ]); ("(( a\n", [ 0; 1 ]) ]

(* The pattern of an extended glob starts at its first byte, past the
   escaped newlines and gaps after the parenthesis. *)
let%test "the pattern of an extended glob" =
  all_cases
    (fun ((src, strictness) : Bash_source.t * Bash_parser_state.strictness) ->
      match
        (Bash_parser.parse ~strictness ~input_kind:Program src).file.stmts
      with
      | [
       {
         cmd =
           Some
             (CallExpr
                {
                  args = [ _; { parts = [ ExtGlob { pattern = "a", t; _ } ] } ];
                  _;
                });
         _;
       };
      ] ->
          String.equal (text t) "a"
      | _ -> false)
    [
      (source "echo @(\\\na)", Upstream);
      (source "echo @(\\\na)", Lenient);
      (gap_source [ "echo @"; "(a)" ], Lenient);
      (* the control *)
      (source "echo @(a)", Upstream);
    ]

(* In a command substitution, a heredoc body ends at a line which starts
   with the stop word and holds a [)], as bash 5.3 reads it; the rest of
   the line after the stop word is shell input. *)
let%test "a stop word line with a )" =
  all_cases
    (fun ((src, expected) : string * string list) -> recovers_to src expected 0)
    [
      ( "echo $(cat <<EOF\nhi\nEOF);\necho b\n",
        [ "echo $(cat <<hi\n)"; "echo b" ] );
      ( "echo $(cat <<EOF\nhi\nEOF) ; echo b\n",
        [ "echo $(cat <<hi\n)"; "echo b" ] );
      ("echo \"$(cat <<EOF\nhi\nEOF)\"; echo b\n", [ "echo ?"; "echo b" ]);
      ( "echo $(cat <<EOF\nhi\nEOF )\necho b\n",
        [ "echo $(cat <<hi\n)"; "echo b" ] );
      ( "echo $(cat <<EOF\nhi\nEOF x)\necho b\n",
        [ "echo $(cat <<hi\n;x)"; "echo b" ] );
      ( "echo $(cat <<EOF\nhi\nEOF)x\necho b\n",
        [ "echo $(cat <<hi\n)x"; "echo b" ] );
      ("cat <(cat <<EOF\nhi\nEOF) -\n", [ "cat ? -" ]);
      ( "echo $(cat <<\"EOF\"\nhi\nE\000OF)\necho b\n",
        [ "echo $(cat <<hi\n)"; "echo b" ] );
      ( "echo $(cat <<EOF\nhi $y\nEOF) $(echo z)\necho b\n",
        [ "echo $(cat <<hi ?\n) $(echo z)"; "echo b" ] );
      (* the controls: a stop word line without [)] is a line of the body,
         and outside a command substitution, so is a line with [)] *)
      ( "echo $(cat <<EOF\nhi\nEOF x\nEOF\n)\necho b\n",
        [ "echo $(cat <<hi\nEOF x\n)"; "echo b" ] );
      ("cat <<EOF\nhi\nEOF)\nEOF\necho b\n", [ "cat <<hi\nEOF)\n"; "echo b" ]);
    ]

(* The control: the error of a glob which does not close. *)
let%test "the error of @( which does not close" =
  match (parse Lenient "echo @(a\n").errors with
  | [ Parse_error { pos = 5; text; _ } ] ->
      String.equal text "reached EOF without matching `@(` with `)`"
  | _ -> false

(* The pattern of an extended glob ends where bash's [parse_matched_pair]
   ends it: quotes, backquotes and escaped bytes nest in it, and [${] does
   not, as bash rejects [@(${y-)})]. *)
let%test "quotes and backquotes in the pattern of an extended glob" =
  all_cases
    (fun ((src, expected) : string * string) ->
      upstream_rejects src
      && parses_cleanly Lenient src
      &&
      match arg_parts src with
      | [ ExtGlob { pattern = pattern, _; _ } ] -> String.equal pattern expected
      | _ -> false)
    [
      ("echo @(\")\")", "\")\"");
      ("echo @(')')", "')'");
      ("echo @(\\))", "\\)");
      ("echo @(`echo )`)", "`echo )`");
      ("echo @(a|`echo )`)", "a|`echo )`");
      ("echo @($(echo \")\"))", "$(echo \")\")");
    ]
  && all_cases (parses_cleanly Lenient)
       [ "local a[1]=@(`echo )`)"; "case $v in @(`echo )`)) :;; esac" ]
  && not (parses_cleanly Lenient "x=@(${y-)})")

(* Inside the parentheses of a regular expression, a blank after an
   expansion is a part of the expression, as bash reads it. *)
let%test "a blank after an expansion inside a regular expression" =
  all_cases
    (fun ((src, expected) : string * string) ->
      upstream_rejects src
      &&
      match cmd src with
      | TestClause { x = BinaryTest { op = TsReMatch; y = Word w; _ }; _ } ->
          printed_is ~input:src
            (String.concat ""
               (List.map
                  (fun (p : word_part) ->
                    match p with
                    | Lit (v, _) -> v
                    | _ -> "$")
                  w.parts))
            expected
      | _ -> false)
    [
      ("[[ a =~ (${x} ) ]]", "($ )");
      ("[[ a =~ ^(\\ ${x[*]/%/.*|\\\\} )$ ]]", "^(\\ $ )$");
      ("[[ x =~ ($a\nb) ]]", "($\nb)");
      ("[[ x =~ ( $a (b $c) d $e ) ]]", "( $ (b $) d $ )");
      ("[[ x =~ ( ($a b) ($c d) ) ]]", "( ($ b) ($ d) )");
    ]

(* When no parenthesis closes them, a blank ends the expression, as
   upstream reads it. *)
let%test "[[ a =~ ^(${x} ]]" =
  List.is_empty (parse Lenient "[[ a =~ ^(${x} ]]\necho b\n").errors

(* The control: outside parentheses a blank ends the expression. *)
let%test "[[ a =~ ${x} ]]" =
  match cmd "[[ a =~ ${x} ]]" with
  | TestClause
      {
        x =
          BinaryTest { op = TsReMatch; y = Word { parts = [ ParamExp _ ] }; _ };
        _;
      } ->
      true
  | _ -> false

(* After the command word [eval] or [alias], bash reads the compound
   assignments of the arguments, as after an assignment builtin: the
   command is a declaration whose variant is the command word. *)
let%test "compound assignments after eval and alias" =
  all_cases
    (fun ((src, variant, arrays) : string * string * int) ->
      upstream_rejects src
      &&
      match lenient src with
      | [ { cmd = Some (DeclClause { variant = v, _; args; _ }); _ } ] ->
          String.equal v variant
          && Int.equal arrays
               (List.length
                  (List.filter
                     (fun (a : assign) -> Option.is_some a.array)
                     args))
      | _ -> false)
    [
      ("eval a=( b )", "eval", 1);
      ("eval foo=() bar=()", "eval", 2);
      ("eval a+=(b) c", "eval", 1);
      ("eval x a=(b)", "eval", 1);
      ("x=1 eval a=(b)", "eval", 1);
      ("alias a=(b)", "alias", 1);
    ]

(* The controls: another command word, a quoted or escaped [eval], and
   [eval] without a compound assignment, which stays a call. *)
let%test "compound assignments after other command words" =
  all_cases
    (fun (src : string) -> not (List.is_empty (parse Lenient src).errors))
    [ "echo a=(b)"; "x eval a=(b)"; "command eval a=(b)"; "\\eval a=(b)" ]
  &&
  match cmd "eval \"$x\" a=b" with
  | CallExpr { args = [ _; _; _ ]; _ } -> true
  | _ -> false

(* An empty pattern list is an extended glob, as bash reads it with
   extglob, also inside a test. *)
let%test "an extended glob of an empty pattern list" =
  all_cases
    (fun (src : string) ->
      upstream_rejects src
      &&
      match arg_parts src with
      | ExtGlob { pattern = "", _; _ } :: _ -> true
      | _ -> false)
    [ "echo +()c"; "echo @()" ]
  &&
  match cmd "[[ x == @() ]]" with
  | TestClause { x = BinaryTest { y = Word { parts = [ ExtGlob _ ] }; _ }; _ }
    ->
      true
  | _ -> false

(* A command name which ends with an empty pattern list and is followed by
   a body is the name of a function, as bash reads it without extglob;
   without a body, it is a command. *)
let%test "a function whose name ends with an empty glob" =
  all_cases
    (fun ((src, name) : string * string) ->
      match lenient src with
      | [ { cmd = Some (FuncDecl { name = Some (n, t); _ }); _ } ] ->
          String.equal n name && String.equal (text t) name
      | _ -> false)
    [ ("f@() { :; }", "f@"); ("@() { :; }", "@"); ("f@() ( : )", "f@") ]
  &&
  match cmd "@()" with
  | CallExpr { args = [ { parts = [ ExtGlob _ ] } ]; _ } -> true
  | _ -> false

(* [let] and the declaration builtins are names of functions before [()],
   as bash allows. *)
let%test "let() and declare() define functions" =
  all_cases
    (fun ((src, name) : string * string) ->
      upstream_rejects src
      &&
      match lenient src with
      | [ { cmd = Some (FuncDecl { name = Some (n, _); _ }); _ } ] ->
          String.equal n name
      | _ -> false)
    [
      ("let() { :; }", "let");
      ("let () { :; }", "let");
      ("declare() { :; }", "declare");
      ("local ( ) { :; }", "local");
      ("typeset() { :; }", "typeset");
    ]

(* The controls: the same words as commands. *)
let%test "let and declare as commands" =
  (match cmd "let (a)" with
    | LetClause _ -> true
    | _ -> false)
  &&
  match cmd "declare -a x" with
  | DeclClause _ -> true
  | _ -> false

(* The parentheses after a builtin which is the name of a function may be
   separated by escaped newlines and gaps. *)
let%test "escaped newlines and gaps around () after let" =
  all_cases
    (fun (src : Bash_source.t) ->
      match
        (Bash_parser.parse ~strictness:Lenient ~input_kind:Program src).file
          .stmts
      with
      | [ { cmd = Some (FuncDecl { name = Some ("let", _); _ }); _ } ] -> true
      | _ -> false)
    [
      source "let \\\n() { :; }";
      source "let (\\\n) { :; }";
      gap_source [ "let "; "() { :; }" ];
    ]

(* A heredoc line reads as the lexer reads it, without the null bytes that
   it drops, also where the parser finds the end of the body. *)
let%test "a null byte in the stop word of a heredoc" =
  recovers_to "cat <<EOF\n${a b\nE\000OF\necho }\necho c\n"
    [ "cat <<${a b\n"; "echo }"; "echo c" ]
    0

(* A heredoc line in a command substitution which is the stop word before a
   carriage return and a newline is the stop word alone. *)
let%test "a stop word before a carriage return" =
  recovers_to "echo $(cat <<EOF\r\nhi $x\r\nEOF\r\n)\r\necho b\r\n"
    [ "echo $(cat <<hi ?\n)"; "echo b" ]
    0

(* An escaped newline inside the operator of a process substitution in an
   expansion is removed. *)
let%test "an escaped newline inside <( in an expansion" =
  match param_exp "echo ${x/<\\\n(a)/b}" with
  | { repl = Some { orig = Some { parts = [ ProcSubst _ ] }; _ }; _ } -> true
  | _ -> false

(* A [)] in quotes closes no parenthesis of a regular expression, as in
   bash's [parse_matched_pair]: the blank ends the expression. The control:
   a [)] after an escaped backslash closes it. *)
let%test "the parentheses of a regular expression follow the quotes" =
  (match cmd "[[ a =~ (${x} \\\\) ]]" with
    | TestClause { x = BinaryTest { op = TsReMatch; _ }; _ } -> true
    | _ -> false)
  && not (List.is_empty (parse Lenient "[[ a =~ (${x} \")\" ]]").errors)

(* A reading in another way of a statement restores its redirects: each
   redirect is read once. *)
let%test "the redirects of eval and of a glob function are read once" =
  all_cases
    (fun (src : string) ->
      match lenient src with
      | [ { redirs = [ { op = RdrOut; _ } ]; _ } ] -> true
      | _ -> false)
    [ ">o eval a=(b)"; "x=1 eval >o a=(b) c"; ">o f@() { :; }" ]

(* The error of the arguments of [eval] read as those of a declaration is
   the one of that reading. *)
let%test "eval a=(b) $(" =
  match parse Lenient "eval a=(b) $(" with
  | {
   errors = [ Parse_error { pos = 11; _ } ];
   file = { stmts = [ { cmd = Some (DeclClause _); _ } ] };
   _;
  } ->
      true
  | _ -> false

(* An escaped newline whose carriage return and newline a gap separates is
   removed inside an operator, as without the gap (the controls). *)
let%test "an escaped carriage return and newline across a gap" =
  all_cases
    (fun ((parts, check) : string list * (word_part list -> bool)) ->
      match
        (Bash_parser.parse ~strictness:Lenient ~input_kind:Program
           (gap_source parts))
          .file
          .stmts
      with
      | [ { cmd = Some (CallExpr { args = [ _; w ]; _ }); _ } ] -> check w.parts
      | _ -> false)
    [
      ( [ "echo @\\\r"; "\n(a)" ],
        fun (parts : word_part list) ->
          match parts with
          | [ ExtGlob _ ] -> true
          | _ -> false );
      ( [ "echo @\\\r\n(a)" ],
        fun (parts : word_part list) ->
          match parts with
          | [ ExtGlob _ ] -> true
          | _ -> false );
      ( [ "echo $((1+2)\\\r"; "\n)" ],
        fun (parts : word_part list) ->
          match parts with
          | [ ArithmExp _ ] -> true
          | _ -> false );
      ( [ "echo $((1+2)\\\r\n)" ],
        fun (parts : word_part list) ->
          match parts with
          | [ ArithmExp _ ] -> true
          | _ -> false );
    ]

(* The compound assignments after [eval] and the empty pattern lists
   across gaps between segments. *)
let%test "eval and empty globs across gaps" =
  all_cases
    (fun ((parts, check) : string list * (stmt list -> bool)) ->
      check
        (Bash_parser.parse ~strictness:Lenient ~input_kind:Program
           (gap_source parts))
          .file
          .stmts)
    [
      ( [ "eval a="; "(b)" ],
        fun (l : stmt list) ->
          match l with
          | [ { cmd = Some (DeclClause _); _ } ] -> true
          | _ -> false );
      ( [ "echo @"; "()" ],
        fun (l : stmt list) ->
          match l with
          | [
           {
             cmd =
               Some (CallExpr { args = [ _; { parts = [ ExtGlob _ ] } ]; _ });
             _;
           };
          ] ->
              true
          | _ -> false );
    ]

(* Assignments after removed bytes *)

(* With Lenient, which places the name and the value from the source (see
   the test of the positions of an assignment after removed bytes). *)
let assign_is (src : string) (name : string) (name_text : string)
    (value : string) : bool =
  match Unit_bash_helpers.stmts Lenient src with
  | [ { cmd = Some (CallExpr { assigns = [ a ]; _ }); _ } ] -> (
      match a with
      | { name = Some n; value = Some { parts = [ Lit v ] }; _ } ->
          lit_is n name name_text && lit_is v value value
      | _ -> false)
  | _ -> false

let%test "fo\\\no=bar" = assign_is "fo\\\no=bar" "foo" "fo\\\no" "bar"
let%test "a=\\\nbar" = assign_is "a=\\\nbar" "a" "a" "bar"
let%test "a\\\n+=bar" = assign_is "a\\\n+=bar" "a" "a" "bar"
let%test "a+\\\n=bar" = assign_is "a+\\\n=bar" "a" "a" "bar"

let%test "a[1]+\\\n=\\\nbar" =
  match lenient "a[1]+\\\n=\\\nbar" with
  | [
   {
     cmd =
       Some
         (CallExpr
            {
              assigns =
                [ { append = true; value = Some { parts = [ Lit v ] }; _ } ];
              _;
            });
     _;
   };
  ] ->
      lit_is v "bar" "bar"
  | _ -> false
