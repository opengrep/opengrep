(* Tests of Bash_parser: inputs of upstream's filetests_test.go and
   parser_test.go, with selected parts of the tree, and the errors that
   upstream reports for bash. *)

open AST_bash
open Unit_bash_helpers

let parse (src : string) : (file, Bash_parser_state.error) result =
  result (parse Upstream src)

let stmts (src : string) : stmt list = stmts Upstream src
let cmd (src : string) : command = cmd Upstream src

let call (src : string) : call_expr =
  match cmd src with
  | CallExpr ce -> ce
  | _ -> failwith ("not a call: " ^ src)

let lit_word (w : word) : string option =
  match w.parts with
  | [ Lit (value, _) ] -> Some value
  | _ -> None

let args (ce : call_expr) : string option list = List.map lit_word ce.args
let parts (src : string) : word_part list = arg_parts Upstream src

let part (src : string) : word_part =
  match parts src with
  | [ p ] -> p
  | _ -> failwith ("not one part: " ^ src)

let param_exp (src : string) : param_exp = param_exp Upstream src
let param_name (pe : param_exp) : string option = Option.map fst pe.param

(* The printed trees of the statements, the command, the call, the parts
   of the argument, its single part and its parameter expansion of [src]
   (see [compact]). *)
let stmts_tree (src : string) : string = stmts_tree Upstream src
let cmd_tree (src : string) : string = cmd_tree Upstream src
let call_tree (src : string) : string = compact show_call_expr (call src)
let parts_tree (src : string) : string = parts_tree Upstream src
let part_tree (src : string) : string = compact show_word_part (part src)
let param_exp_tree (src : string) : string = param_exp_tree Upstream src

(* The error of [src], as upstream reports it: the offset and the text of
   a parse error. *)
let parse_error (src : string) (pos : int) (expected : string) : bool =
  (match parse src with
    | Error (Parse_error { pos = p; text; _ }) ->
        Int.equal p pos && String.equal text expected
    | _ -> false)
  ||
  (Printf.eprintf "%S: not the error %d %S\n" src pos expected;
   false)

let lang_error (src : string) (pos : int) (expected : string)
    (langs : Bash_parser_state.lang_variant list) : bool =
  match parse src with
  | Error (Lang_error { pos = p; feature; langs = l }) ->
      Int.equal p pos
      && String.equal feature expected
      && List.equal Bash_parser_state.equal_lang_variant l langs
  | _ -> false

let strings_equal (a : string option list) (b : string list) : bool =
  List.equal (Option.equal String.equal) a (List.map Option.some b)

(* Simple commands *)

let%test "echo foo bar" =
  strings_equal (args (call "echo foo bar")) [ "echo"; "foo"; "bar" ]

let%test "foo \\\nbar" =
  strings_equal (args (call "foo \\\nbar")) [ "foo"; "bar" ]

let%test "a=1 b+=2 cmd" =
  let ce = call "a=1 b+=2 cmd" in
  match ce.assigns with
  | [
   { name = Some ("a", _); value = Some v1; append = false; _ };
   { name = Some ("b", _); value = Some v2; append = true; _ };
  ] ->
      Option.equal String.equal (lit_word v1) (Some "1")
      && Option.equal String.equal (lit_word v2) (Some "2")
      && strings_equal (args ce) [ "cmd" ]
  | _ -> false

let%test "a=b c=d" =
  let ce = call "a=b c=d" in
  Int.equal (List.length ce.assigns) 2 && List.is_empty ce.args

let%test "a[1]=x" =
  match (call "a[1]=x").assigns with
  | [ { name = Some ("a", _); index = Some _; value = Some v; _ } ] ->
      Option.equal String.equal (lit_word v) (Some "x")
  | _ -> false

let%test "a=(1 2 [3]=x)" =
  match (call "a=(1 2 [3]=x)").assigns with
  | [ { array = Some { elems = [ e1; _; e3 ]; lparen; rparen }; _ } ] ->
      Option.is_none e1.index && Option.is_some e3.index
      && String.equal (text lparen) "("
      && String.equal (text rparen) ")"
  | _ -> false

(* Statements and binary commands *)

let%test "foo & bar;" =
  match stmts "foo & bar;" with
  | [ s1; s2 ] ->
      s1.background && (not s2.background) && Option.is_some s2.semicolon
  | _ -> false

let%test "foo | bar && baz" =
  tree_is cmd_tree "foo | bar && baz"
    "(BinaryCmd { op = AndStmt; x = { cmd = (Some (BinaryCmd { op = Pipe; x = \
     { cmd = (Some (CallExpr { args = [{ parts = [(Lit \"foo\")] }] })) }; y = \
     { cmd = (Some (CallExpr { args = [{ parts = [(Lit \"bar\")] }] })) } })) \
     }; y = { cmd = (Some (CallExpr { args = [{ parts = [(Lit \"baz\")] }] })) \
     } })"

let%test "! foo | bar" =
  match stmts "! foo | bar" with
  | [ { negated = true; cmd = Some (BinaryCmd { x; _ }); _ } ] -> not x.negated
  | _ -> false

let%test "foo |& bar" =
  tree_is stmts_tree "foo |& bar"
    "{ cmd = (Some (BinaryCmd { op = PipeAll; x = { cmd = (Some (CallExpr { \
     args = [{ parts = [(Lit \"foo\")] }] })) }; y = { cmd = (Some (CallExpr { \
     args = [{ parts = [(Lit \"bar\")] }] })) } })) }"

(* Compound commands *)

let%test "{ foo; bar; }" =
  match cmd "{ foo; bar; }" with
  | Block { lbrace; rbrace; stmts = [ _; _ ] } ->
      String.equal (text lbrace) "{" && String.equal (text rbrace) "}"
  | _ -> false

let%test "(foo)" =
  match cmd "(foo)" with
  | Subshell { stmts = [ _ ]; rparen; _ } -> String.equal (text rparen) ")"
  | _ -> false

let%test "if a; then b; elif c; then d; else e; fi" =
  match cmd "if a; then b; elif c; then d; else e; fi" with
  | IfClause
      {
        then_pos = Some then_pos;
        fi_pos;
        else_ =
          Some
            {
              then_pos = Some _;
              fi_pos = fi_elif;
              else_ =
                Some
                  {
                    then_pos = None;
                    cond = [];
                    then_ = [ _ ];
                    fi_pos = fi_else;
                    _;
                  };
              _;
            };
        _;
      } ->
      String.equal (text then_pos) "then"
      && String.equal (text fi_pos) "fi"
      && String.equal (text fi_elif) "fi"
      && String.equal (text fi_else) "fi"
  | _ -> false

let%test "if a\nthen\nb\nfi" =
  tree_is cmd_tree "if a\nthen\nb\nfi"
    "(IfClause { then_pos = (Some ()); cond = [{ cmd = (Some (CallExpr { args \
     = [{ parts = [(Lit \"a\")] }] })) } ]; then_ = [{ cmd = (Some (CallExpr { \
     args = [{ parts = [(Lit \"b\")] }] })) } ] })"

let%test "while a; do b; done" =
  match cmd "while a; do b; done" with
  | WhileClause
      {
        until = false;
        do_pos = Some d;
        done_pos = Some e;
        cond = [ _ ];
        do_ = [ _ ];
        _;
      } ->
      String.equal (text d) "do" && String.equal (text e) "done"
  | _ -> false

let%test "until a; do b; done" =
  tree_is cmd_tree "until a; do b; done"
    "(WhileClause { do_pos = (Some ()); done_pos = (Some ()); until = true; \
     cond = [{ semicolon = (Some ()); cmd = (Some (CallExpr { args = [{ parts \
     = [(Lit \"a\")] }] })) } ]; do_ = [{ semicolon = (Some ()); cmd = (Some \
     (CallExpr { args = [{ parts = [(Lit \"b\")] }] })) } ] })"

let%test "for i in a b c; do echo $i; done" =
  match cmd "for i in a b c; do echo $i; done" with
  | ForClause
      {
        select = false;
        loop = WordIter { name = Some ("i", _); items; in_pos = Some _; _ };
        _;
      } ->
      Int.equal (List.length items) 3
  | _ -> false

let%test "for i; do :; done" =
  all_cases
    (fun ((src, expected) : string * string) -> tree_is cmd_tree src expected)
    [
      ( "for i; do :; done",
        "(ForClause { do_pos = (Some ()); done_pos = (Some ()); loop = \
         (WordIter { name = (Some \"i\") }); do_ = [{ semicolon = (Some ()); \
         cmd = (Some (CallExpr { args = [{ parts = [(Lit \":\")] }] })) } ] })"
      );
      ( "for i in a; { b; }",
        "(ForClause { do_pos = (Some ()); done_pos = (Some ()); braces = true; \
         loop = (WordIter { name = (Some \"i\"); in_pos = (Some ()); items = \
         [{ parts = [(Lit \"a\")] }] }); do_ = [{ semicolon = (Some ()); cmd = \
         (Some (CallExpr { args = [{ parts = [(Lit \"b\")] }] })) } ] })" );
      ( "for ((i=0; i<3; i++)); do :; done",
        "(ForClause { do_pos = (Some ()); done_pos = (Some ()); loop = \
         (CStyleLoop { init = (Some (BinaryArithm { op = Assgn; x = (Word { \
         parts = [(Lit \"i\")] }); y = (Word { parts = [(Lit \"0\")] }) })); \
         cond = (Some (BinaryArithm { op = Lss; x = (Word { parts = [(Lit \
         \"i\")] }); y = (Word { parts = [(Lit \"3\")] }) })); post = (Some \
         (UnaryArithm { op = Inc; post = true; x = (Word { parts = [(Lit \
         \"i\")] }) })) }); do_ = [{ semicolon = (Some ()); cmd = (Some \
         (CallExpr { args = [{ parts = [(Lit \":\")] }] })) } ] })" );
      ( "select x in a b; do :; done",
        "(ForClause { do_pos = (Some ()); done_pos = (Some ()); select = true; \
         loop = (WordIter { name = (Some \"x\"); in_pos = (Some ()); items = \
         [{ parts = [(Lit \"a\")] }; { parts = [(Lit \"b\")] }] }); do_ = [{ \
         semicolon = (Some ()); cmd = (Some (CallExpr { args = [{ parts = \
         [(Lit \":\")] }] })) } ] })" );
    ]

let%test "case $x in a|b) foo;; c) bar;& (d) baz;;& esac" =
  match cmd "case $x in a|b) foo;; c) bar;& (d) baz;;& esac" with
  | CaseClause
      { items = [ Case_item i1; Case_item i2; Case_item i3 ]; esac; in_; _ } ->
      Int.equal (List.length i1.patterns) 2
      && Bash_token.equal_case_operator i1.op Break
      && Bash_token.equal_case_operator i2.op Fallthrough
      && Bash_token.equal_case_operator i3.op Resume
      && Option.is_some i3.lparen && Option.is_none i1.lparen
      && String.equal (text esac) "esac"
      && String.equal (text in_) "in"
  | _ -> false

let%test "case x in\na) b\nesac" =
  all_cases
    (fun ((src, expected) : string * string) -> tree_is cmd_tree src expected)
    [
      ( "case x in\na) b\nesac",
        "(CaseClause { word = { parts = [(Lit \"x\")] }; items = [(Case_item { \
         op = Break; patterns = [{ parts = [(Lit \"a\")] }]; stmts = [{ cmd = \
         (Some (CallExpr { args = [{ parts = [(Lit \"b\")] }] })) } ] }) ] })"
      );
      ( "f() { echo; }",
        "(FuncDecl { parens = true; name = (Some \"f\"); body = { cmd = (Some \
         (Block { stmts = [{ semicolon = (Some ()); cmd = (Some (CallExpr { \
         args = [{ parts = [(Lit \"echo\")] }] })) } ] })) } })" );
      ( "function f { echo; }",
        "(FuncDecl { rsrv_word = true; name = (Some \"f\"); body = { cmd = \
         (Some (Block { stmts = [{ semicolon = (Some ()); cmd = (Some \
         (CallExpr { args = [{ parts = [(Lit \"echo\")] }] })) } ] })) } })" );
      ( "function f() (echo)",
        "(FuncDecl { rsrv_word = true; parens = true; name = (Some \"f\"); \
         body = { cmd = (Some (Subshell { stmts = [{ cmd = (Some (CallExpr { \
         args = [{ parts = [(Lit \"echo\")] }] })) } ] })) } })" );
      ( "((x + 1))",
        "(ArithmCmd { x = (Some (BinaryArithm { op = Add; x = (Word { parts = \
         [(Lit \"x\")] }); y = (Word { parts = [(Lit \"1\")] }) })) })" );
    ]

let%test "[[ -f a && b == c ]]" =
  match cmd "[[ -f a && b == c ]]" with
  | TestClause
      {
        x =
          BinaryTest
            {
              op = AndTest;
              x = UnaryTest { op = TsRegFile; _ };
              y = BinaryTest { op = TsMatch; _ };
              _;
            };
        right;
        _;
      } ->
      String.equal (text right) "]]"
  | _ -> false

let%test "[[ ! (a =~ b.*) ]]" =
  all_cases
    (fun ((src, expected) : string * string) -> tree_is cmd_tree src expected)
    [
      ( "[[ ! (a =~ b.*) ]]",
        "(TestClause { x = (UnaryTest { op = TsNot; x = (ParenTest { x = \
         (BinaryTest { op = TsReMatch; x = (Word { parts = [(Lit \"a\")] }); y \
         = (Word { parts = [(Lit \"b.*\")] }) }) }) }) })" );
      ( "declare -r a=1 b",
        "(DeclClause { variant = \"declare\"; args = [{ naked = true; value = \
         (Some { parts = [(Lit \"-r\")] }) }; { eq_pos = (Some ()); name = \
         (Some \"a\"); value = (Some { parts = [(Lit \"1\")] }) }; { naked = \
         true; name = (Some \"b\") } ] })" );
      ( "a=1 local x",
        "(DeclClause { variant = \"local\"; args = [{ naked = true; name = \
         (Some \"x\") } ]; assigns = [{ eq_pos = (Some ()); name = (Some \
         \"a\"); value = (Some { parts = [(Lit \"1\")] }) } ] })" );
      ( "let a=1 b++",
        "(LetClause { exprs = [(BinaryArithm { op = Assgn; x = (Word { parts = \
         [(Lit \"a\")] }); y = (Word { parts = [(Lit \"1\")] }) }); \
         (UnaryArithm { op = Inc; post = true; x = (Word { parts = [(Lit \
         \"b\")] }) }) ] })" );
      ( "time -p foo",
        "(TimeClause { posix_format = true; stmt = (Some { cmd = (Some \
         (CallExpr { args = [{ parts = [(Lit \"foo\")] }] })) }) })" );
      ("time", "(TimeClause { })");
    ]

let%test "coproc foo bar" =
  match cmd "coproc foo bar" with
  | CoprocClause { name = None; stmt = { cmd = Some (CallExpr ce); _ }; _ } ->
      strings_equal (args ce) [ "foo"; "bar" ]
  | _ -> false

let%test "coproc NAME { foo; }" =
  match cmd "coproc NAME { foo; }" with
  | CoprocClause { name = Some name; stmt = { cmd = Some (Block _); _ }; _ } ->
      Option.equal String.equal (lit_word name) (Some "NAME")
  | _ -> false

let%test "coproc foo" =
  match cmd "coproc foo" with
  | CoprocClause { name = None; stmt = { cmd = Some (CallExpr ce); _ }; _ } ->
      strings_equal (args ce) [ "foo" ]
  | _ -> false

(* The end of the name and the start of the value of an assignment whose
   literal holds removed bytes: with Upstream, the offsets in the value
   added to the start of the literal, as upstream computes them; with
   Lenient, the bytes of the source. The controls: no removed bytes. *)
let%test "the positions of an assignment after removed bytes" =
  let positions (strictness : Bash_parser_state.strictness) (src : string) :
      int * int =
    match Unit_bash_helpers.stmts strictness src with
    | [
        {
          cmd =
            Some
              (CallExpr
                 {
                   assigns = [ { name = Some (_, name); value = Some w; _ } ];
                   _;
                 });
          _;
        };
      ]
    | [
        {
          cmd =
            Some
              (DeclClause
                 { args = [ { name = Some (_, name); value = Some w; _ } ]; _ });
          _;
        };
      ] ->
        ( Tok.bytepos_of_tok name + String.length (text name),
          Tok.bytepos_of_tok (AST_bash_loc.word_pos w) )
    | _ -> failwith ("not one assignment: " ^ src)
  in
  all_cases
    (fun ((src, upstream, lenient) : string * (int * int) * (int * int)) ->
      offsets_equal (positions Upstream src) upstream
      && offsets_equal (positions Lenient src) lenient)
    [
      ("a=\\\nb", (1, 2), (1, 4));
      ("a\\\n=b", (1, 2), (1, 4));
      ("a+\\\n=b", (1, 3), (1, 5));
      ("a+\\\r\n=b", (1, 3), (1, 6));
      ("a\000+=b", (1, 3), (1, 4));
      ("export A\000B=true", (9, 10), (10, 11));
      ("a=b", (1, 2), (1, 2));
      ("a+=b", (1, 3), (1, 3));
      (* an element: upstream adds one to the position for [+] and for
         [=] *)
      ("a[i]\\\n=b", (1, 7), (1, 7));
      ("a[i]+\\\n=b", (1, 6), (1, 8));
      ("a[i]+=b", (1, 6), (1, 6));
    ]

(* Words and expansions *)

let%test "echo 'a'\"b $c\"$'d'" =
  match parts "echo 'a'\"b $c\"$'d'" with
  | [
   SglQuoted { value = "a", value_tok; dollar = false; right; _ };
   DblQuoted { parts = [ _; ParamExp _ ]; _ };
   SglQuoted { value = "d", d_tok; dollar = true; _ };
  ] ->
      String.equal (text right) "'"
      && String.equal (text value_tok) "a"
      && Int.equal (Tok.bytepos_of_tok value_tok) 6
      && String.equal (text d_tok) "d"
  | _ -> false

let%test "echo $(foo)`bar`$((1+2))$[3]" =
  match parts "echo $(foo)`bar`$((1+2))$[3]" with
  | [
   CmdSubst { backquotes = false; stmts = [ _ ]; _ };
   CmdSubst { backquotes = true; stmts = [ _ ]; left; right; _ };
   ArithmExp { bracket = false; _ };
   ArithmExp { bracket = true; _ };
  ] ->
      String.equal (text left) "`" && String.equal (text right) "`"
  | _ -> false

let%test "echo ${ foo; }" =
  tree_is part_tree "echo ${ foo; }"
    "(CmdSubst { stmts = [{ semicolon = (Some ()); cmd = (Some (CallExpr { \
     args = [{ parts = [(Lit \"foo\")] }] })) } ]; temp_file = true })"

let%test "echo <(foo) >(bar)" =
  match (call "echo <(foo) >(bar)").args with
  | [
   _;
   { parts = [ ProcSubst { op = CmdIn; _ } ] };
   { parts = [ ProcSubst { op = CmdOut; _ } ] };
  ] ->
      true
  | _ -> false

let%test "echo @(a|b)" =
  tree_is part_tree "echo @(a|b)"
    "(ExtGlob { op = GlobOne; pattern = \"a|b\" })"

let%test "echo $foo" =
  let pe = param_exp "echo $foo" in
  pe.short && Option.equal String.equal (param_name pe) (Some "foo")

let%test "echo ${a:-b}" =
  let pe = param_exp "echo ${a:-b}" in
  match pe.exp with
  | Some { op = DefaultUnsetOrNull; word = Some w } -> (
      Option.equal String.equal (lit_word w) (Some "b")
      &&
      match pe.rbrace with
      | Some t -> String.equal (text t) "}"
      | None -> false)
  | _ -> false

let%test "echo ${#a}" = (param_exp "echo ${#a}").length
let%test "echo ${!a}" = (param_exp "echo ${!a}").excl

let%test "echo ${#-x}" =
  let pe = param_exp "echo ${#-x}" in
  (not pe.length) && Option.equal String.equal (param_name pe) (Some "#")

let%test "echo ${a/b/c}" =
  match (param_exp "echo ${a/b/c}").repl with
  | Some { all = false; orig = Some _; with_ = Some _ } -> true
  | _ -> false

let%test "echo ${a//b}" =
  match (param_exp "echo ${a//b}").repl with
  | Some { all = true; orig = Some _; with_ = None } -> true
  | _ -> false

let%test "echo ${a:1:2}" =
  match (param_exp "echo ${a:1:2}").slice with
  | Some { offset = Some _; length = Some _ } -> true
  | _ -> false

let%test "echo ${a[@]}" = Option.is_some (param_exp "echo ${a[@]}").index

let%test "echo ${a^^}" =
  match (param_exp "echo ${a^^}").exp with
  | Some { op = UpperAll; word = None } -> true
  | _ -> false

let%test "echo ${!pre*}" =
  match (param_exp "echo ${!pre*}").names with
  | Some NamesPrefix -> true
  | _ -> false

let%test "echo ${!a*b}" =
  match (param_exp "echo ${!a*b}").exp with
  | Some { op = Star; word = Some _ } -> true
  | _ -> false

let%test "echo foo$" =
  tree_is parts_tree "echo foo$" "(Lit \"foo\") (Lit \"$\")"

(* Redirects and heredocs *)

let%test "foo >a 2>&1 <b" =
  match stmts "foo >a 2>&1 <b" with
  | [ { redirs = [ r1; r2; r3 ]; _ } ] ->
      Bash_token.equal_redir_operator r1.op RdrOut
      && Bash_token.equal_redir_operator r2.op DplOut
      && Option.equal String.equal (Option.map fst r2.n) (Some "2")
      && Bash_token.equal_redir_operator r3.op RdrIn
  | _ -> false

let%test "foo &>log" =
  tree_is stmts_tree "foo &>log"
    "{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"foo\")] }] })); \
     redirs = [{ op = RdrAll; word = { parts = [(Lit \"log\")] } } ] }"

let%test "cat <<<foo" =
  tree_is stmts_tree "cat <<<foo"
    "{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"cat\")] }] })); \
     redirs = [{ op = WordHdoc; word = { parts = [(Lit \"foo\")] } } ] }"

let%test "cat <<EOF\nhello\nEOF\n" =
  match stmts "cat <<EOF\nhello\nEOF\n" with
  | [ { redirs = [ { op = Hdoc; hdoc = Some w; close_pos = Some c; _ } ]; _ } ]
    ->
      Option.equal String.equal (lit_word w) (Some "hello\n")
      && String.equal (text c) "EOF"
  | _ -> false

let%test "cat <<'EOF'\nx $y\nEOF\n" =
  match stmts "cat <<'EOF'\nx $y\nEOF\n" with
  | [ { redirs = [ { hdoc = Some w; _ } ]; _ } ] ->
      Option.equal String.equal (lit_word w) (Some "x $y\n")
  | _ -> false

let%test "cat <<A <<B\na\nA\nb\nB\n" =
  match stmts "cat <<A <<B\na\nA\nb\nB\n" with
  | [ { redirs = [ { hdoc = Some a; _ }; { hdoc = Some b; _ } ]; _ } ] ->
      Option.equal String.equal (lit_word a) (Some "a\n")
      && Option.equal String.equal (lit_word b) (Some "b\n")
  | _ -> false

let%test "x=$(cat <<EOF\na\nEOF\n)\ny" =
  tree_is stmts_tree "x=$(cat <<EOF\na\nEOF\n)\ny"
    "{ cmd = (Some (CallExpr { assigns = [{ eq_pos = (Some ()); name = (Some \
     \"x\"); value = (Some { parts = [(CmdSubst { stmts = [{ cmd = (Some \
     (CallExpr { args = [{ parts = [(Lit \"cat\")] }] })); redirs = [{ \
     close_pos = (Some ()); op = Hdoc; word = { parts = [(Lit \"EOF\")] }; \
     hdoc = (Some { parts = [(Lit \"a\\n\")] }) } ] } ] }) ] }) } ] })) }\n\
     { cmd = (Some (CallExpr { args = [{ parts = [(Lit \"y\")] }] })) }"

let%test "cat <<EOF" =
  tree_is stmts_tree "cat <<EOF"
    "{ cmd = (Some (CallExpr { args = [{ parts = [(Lit \"cat\")] }] })); \
     redirs = [{ op = Hdoc; word = { parts = [(Lit \"EOF\")] } } ] }"

(* Errors *)

let%test "Errors" =
  all_cases
    (fun ((src, pos, text) : string * int * string) -> parse_error src pos text)
    [
      ("!", 0, "`!` cannot form a statement alone");
      ("! ! foo", 0, "cannot negate a command multiple times");
      ("}", 0, "`}` can only be used to close a block");
      ("foo | }", 6, "`}` can only be used to close a block");
      ("then", 0, "`then` can only be used in an `if`");
      ("fi", 0, "`fi` can only be used to end an `if`");
      ("done", 0, "`done` can only be used to end a loop");
      ("esac", 0, "`esac` can only be used to end a `case`");
      ("]]", 0, "`]]` can only be used to close a test");
      ("if foo", 0, "`if <cond>` must be followed by `then`");
      ("if foo; then bar", 0, "`if` statement must end with `fi`");
      ("if; then bar; fi", 0, "`if` must be followed by a statement list");
      ("while foo", 0, "`while <cond>` must be followed by `do`");
      ("for", 0, "`for` must be followed by a literal");
    ]

let%test "for i" =
  parse_error "for i" 0
    "`for foo` must be followed by `in`, `do`, `;`, or a newline"

let%test "for i in a b" =
  all_cases
    (fun ((src, pos, text) : string * int * string) -> parse_error src pos text)
    [
      ("for i in a b", 0, "`for foo [in words]` must be followed by `do`");
      ("case", 0, "`case` must be followed by a word");
      ("case x", 0, "`case x` must be followed by `in`");
      ("case x in a) b", 0, "`case` statement must end with `esac`");
      ("echo \"foo", 5, "reached EOF without closing quote `\"`");
      ("echo 'foo", 5, "reached EOF without closing quote `'`");
      ("echo `foo", 5, "reached EOF without closing quote \"`\"");
      ("echo $(foo", 5, "reached EOF without matching `$(` with `)`");
      ("echo ${foo", 5, "reached EOF without matching `${` with `}`");
      ("(foo", 0, "reached EOF without matching `(` with `)`");
      ("{ foo", 0, "reached EOF without matching `{` with `}`");
      ("foo &&", 4, "`&&` must be followed by a statement");
      ("foo |", 4, "`|` must be followed by a statement");
      ("[[ a", 0, "reached EOF without matching `[[` with `]]`");
      ("[[ a ==", 5, "`==` must be followed by a word");
      ("[[ ]]", 0, "`[[` must be followed by an expression");
      ("let", 0, "`let` must be followed by an expression");
      ("function", 0, "`function` must be followed by a name");
      ("foo(", 0, "`foo(` must be followed by `)`");
      ("a[b]", 0, "`a[b]` must be followed by `=`");
      ("a=(b", 2, "reached EOF without matching `(` with `)`");
      ("a=((b))", 2, "`((` can only be used to open an arithmetic cmd");
    ]

let%test "echo ${#foo-x}" =
  parse_error "echo ${#foo-x}" 11
    "cannot combine multiple parameter expansion operators"

let%test "${1a}" =
  all_cases
    (fun ((src, pos, text) : string * int * string) -> parse_error src pos text)
    [
      ("${1a}", 2, "invalid parameter name");
      ("echo ${foo[@]x}", 13, "`foo` cannot be followed by a word");
      ("coproc", 0, "coproc clause requires a command");
      ("a[0]=1 foo", 0, "inline variables cannot be arrays");
      ("echo >", 5, "`>` must be followed by a word");
      ("foo;;", 3, "`;;` can only be used in a case clause");
      (";", 0, "`;` can only immediately follow a statement");
      ("&", 0, "`&` can only immediately follow a statement");
      ("${a@X}", 4, "invalid @ expansion operator `X`");
    ]

let%test "${ { foo; }bar; }" =
  parse_error "${ { foo; }bar; }" 11
    "statements must be separated by &, ; or a newline"

let%test "{ foo; } always" =
  lang_error "{ foo; } always" 9 "`always` blocks" [ LangZsh ]

let%test "$((#1))" =
  lang_error "$((#1))" 0 "unsigned expressions" [ LangMirBSDKorn ]

let%test "((#1))" =
  lang_error "((#1))" 0 "unsigned expressions" [ LangMirBSDKorn ]

let%test "lang_error \"echo ${%foo}\" 5 \"`${%foo}`\" [ LangMirBSDKorn ]" =
  lang_error "echo ${%foo}" 5 "`${%foo}`" [ LangMirBSDKorn ]

let%test "echo ${+foo}" = lang_error "echo ${+foo}" 5 "`${+foo}`" [ LangZsh ]

let%test "echo ${a[1][2]}" =
  lang_error "echo ${a[1][2]}" 11 "multiple subscripts" [ LangZsh ]

let%test "${a@#}" =
  lang_error "${a@#}" 4 "this expansion operator" [ LangMirBSDKorn ]

let%test "echo =(foo)" =
  lang_error "echo =(foo)" 5 "`=(` process substitutions" [ LangZsh ]

let%test "echo foo >>| bar" =
  lang_error "echo foo >>| bar" 9 "`>>|` redirects" [ LangZsh ]

let%test "case x { a) ;; }" =
  lang_error "case x { a) ;; }" 0 "`case i {`" [ LangMirBSDKorn ]

let%test "for a b in c; do d; done" =
  lang_error "for a b in c; do d; done" 0 "multi-name for loops" [ LangZsh ]

(* The token of a backquote ends after it. *)
let%test "The token of a backquote ends after it" =
  match stmts "`x`" with
  | [
   {
     position;
     cmd = Some (CallExpr { args = [ { parts = [ CmdSubst c ] } ]; _ });
     _;
   };
  ] ->
      String.equal (text position) "`"
      && String.equal (text c.left) "`"
      && String.equal (text c.right) "`"
  | _ -> false

(* Many redirects and heredocs of one statement, which a quadratic
   accumulation would make slow. *)
let many : int = 20000

let%test "many redirects of one statement" =
  match stmts ("foo" ^ repeated many " >a") with
  | [ { redirs; _ } ] -> Int.equal (List.length redirs) many
  | _ -> false

let%test "many heredocs of one statement" =
  let src =
    "cat" ^ repeated many " <<E" ^ "\n"
    ^ String.concat ""
        (List.init many (fun (i : int) -> Printf.sprintf "%d\nE\n" i))
  in
  match stmts src with
  | [ { redirs; _ } ] ->
      Int.equal (List.length redirs) many
      && List.for_all2
           (fun (i : int) (r : redirect) ->
             match r.hdoc with
             | Some w ->
                 Option.equal String.equal (lit_word w)
                   (Some (Printf.sprintf "%d\n" i))
             | None -> false)
           (List.init many Fun.id) redirs
  | _ -> false

(* The heredocs of a command substitution inside the body of a heredoc
   which precedes another one on the same line. Bash 5.3 gives D the body
   "d\n" and B the body "b\n". *)
let%test "cat <<A <<B\n$(cat <<C <<D\nc\nC\nd\nD\n)\nA\nb\nB\n" =
  let body (r : redirect) : string option = Option.bind r.hdoc lit_word in
  match stmts "cat <<A <<B\n$(cat <<C <<D\nc\nC\nd\nD\n)\nA\nb\nB\n" with
  | [
   {
     redirs =
       [
         {
           hdoc =
             Some
               {
                 parts =
                   CmdSubst { stmts = [ { redirs = [ c; d ]; _ } ]; _ } :: _;
               };
           _;
         };
         b;
       ];
     _;
   };
  ] ->
      Option.equal String.equal (body c) (Some "c\n")
      && Option.equal String.equal (body d) (Some "d\n")
      && Option.equal String.equal (body b) (Some "b\n")
  | _ -> false

(* A literal after escaped newlines: its token covers the source bytes of
   its value, from the first one (see [lit_is]). *)
let%test "echo $\\\na" =
  match (param_exp "echo $\\\na").param with
  | Some l -> lit_is l "a" "a"
  | None -> false

let%test "echo ${\\\na}" =
  match (param_exp "echo ${\\\na}").param with
  | Some l -> lit_is l "a" "a"
  | None -> false

(* The token of the operator of an assignment. *)
let%test "a=1 b+=2 c[0]=3 d[1]+=4" =
  let assigns = (call "a=1 b+=2 c[0]=3 d[1]+=4").assigns in
  List.equal String.equal
    (List.map
       (fun (a : assign) ->
         match a.eq_pos with
         | Some t -> text t
         | None -> "")
       assigns)
    [ "="; "+="; "="; "+=" ]

let%test "declare a" =
  tree_is cmd_tree "declare a"
    "(DeclClause { variant = \"declare\"; args = [{ naked = true; name = (Some \
     \"a\") } ] })"

(* The token of the value of a single-quoted string covers the bytes
   between the quotes. *)
let%test "echo 'ab' $'c'" =
  match (call "echo 'ab' $'c'").args with
  | [
   _;
   { parts = [ SglQuoted { value = "ab", t; _ } ] };
   { parts = [ SglQuoted { value = "c", t2; _ } ] };
  ] ->
      String.equal (text t) "ab" && String.equal (text t2) "c"
  | _ -> false

(* An assignment with an empty name after removed bytes, which upstream
   accepts: the name is empty at the operator. *)
let%test "an empty name after removed bytes" =
  all_cases
    (fun (src : string) ->
      match cmd src with
      | CallExpr { assigns = [ { name = Some ("", t); append = true; _ } ]; _ }
        ->
          String.equal (text t) ""
      | _ -> false)
    [ "\\\n+=["; "\000+=[" ]

(* The control: a name before the operator. *)
let%test "a+=[" =
  match cmd "a+=[" with
  | CallExpr { assigns = [ { name = Some ("a", t); append = true; _ } ]; _ } ->
      String.equal (text t) "a"
  | _ -> false

(* A token which is not a literal ends before the backslashes removed for
   backquotes after it. *)
let%test "a token before a backslash removed for backquotes" =
  (match (call "`echo $(\\`b\\`)`").args with
    | [
     { parts = [ CmdSubst { stmts = [ { cmd = Some (CallExpr c); _ } ]; _ } ] };
    ] -> (
        match c.args with
        | [ _; { parts = [ CmdSubst { left; _ } ] } ] ->
            String.equal (text left) "$("
        | _ -> false)
    | _ -> false)
  &&
  match (call "`a &&\\`b\\``").args with
  | [
   { parts = [ CmdSubst { stmts = [ { cmd = Some (BinaryCmd b); _ } ]; _ } ] };
  ] ->
      String.equal (text b.op_pos) "&&"
  | _ -> false
