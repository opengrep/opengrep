(* The pattern constructs of opengrep, which only a pattern produces. *)

open AST_bash
open Unit_bash_helpers

type strictness = Bash_parser_state.strictness

let parse_pattern (strictness : strictness) (src : string) :
    (file, Bash_parser_state.error) result =
  result (parse ~input_kind:Pattern strictness src)

let parse_program (strictness : strictness) (src : string) :
    (file, Bash_parser_state.error) result =
  result (parse strictness src)

let cmd (strictness : strictness) (src : string) : command =
  cmd ~input_kind:Pattern strictness src

let args (strictness : strictness) (src : string) : word list =
  args ~input_kind:Pattern strictness src

let assigns (strictness : strictness) (src : string) : assign list =
  match cmd strictness src with
  | CallExpr { assigns; _ } -> assigns
  | DeclClause { args; _ } -> args
  | _ -> failwith ("not a call: " ^ src)

(* Whether [check] holds in both strictnesses: the converter parses a
   pattern with [Lenient], and [Upstream] reads the same constructs. *)
let in_both (check : strictness -> bool) : bool =
  check Upstream && check Lenient

let is_ellipsis (w : word) : bool =
  match w.parts with
  | [ Ellipsis t ] -> String.equal (text t) "..."
  | _ -> false

let is_metavar (name : string) (w : word) : bool =
  match w.parts with
  | [ Metavar (n, t) ] -> String.equal n name && String.equal (text t) name
  | _ -> false

let is_lit_name (name : string) (l : lit option) : bool =
  match l with
  | Some (n, t) -> String.equal n name && String.equal (text t) name
  | None -> false

(* Ellipses as whole words *)

let%test "... foo ..." =
  in_both (fun (strictness : strictness) ->
      match args strictness "... foo ..." with
      | [ w1; _; w3 ] -> is_ellipsis w1 && is_ellipsis w3
      | _ -> false)

let%test "ar=(...)" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "ar=(...)" with
      | CallExpr
          {
            assigns =
              [ { array = Some { elems = [ { value = Some w; _ } ]; _ }; _ } ];
            _;
          } ->
          is_ellipsis w
      | _ -> false)

let%test "a=..." =
  in_both (fun (strictness : strictness) ->
      match assigns strictness "a=..." with
      | [ { value = Some w; _ } ] -> is_ellipsis w
      | _ -> false)

let%test "a+=..." =
  in_both (fun (strictness : strictness) ->
      match assigns strictness "a+=..." with
      | [ { value = Some w; append = true; _ } ] -> is_ellipsis w
      | _ -> false)

let%test "case $X in ...) ...;; esac" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "case $X in ...) ...;; esac" with
      | CaseClause
          { items = [ Case_item { patterns = [ p ]; stmts = [ _ ]; _ } ]; _ } ->
          is_ellipsis p
      | _ -> false)

let%test "for x in ...; do echo; done" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "for x in ...; do echo; done" with
      | ForClause { loop = WordIter { items = [ w ]; _ }; _ } -> is_ellipsis w
      | _ -> false)

let%test "for ((...)); do echo; done" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "for ((...)); do echo; done" with
      | ForClause
          {
            loop =
              CStyleLoop { init = Some (Word w); cond = None; post = None; _ };
            _;
          } ->
          is_ellipsis w
      | _ -> false)

let%test "echo $((... + 1))" =
  in_both (fun (strictness : strictness) ->
      match args strictness "echo $((... + 1))" with
      | [
       _;
       {
         parts = [ ArithmExp { x = Some (BinaryArithm { x = Word w; _ }); _ } ];
       };
      ] ->
          is_ellipsis w
      | _ -> false)

(* Concatenations keep the literal "...", which the converter reads. *)
let%test "...${$VAR}..." =
  in_both (fun (strictness : strictness) ->
      match args strictness "...${$VAR}..." with
      | [ { parts = [ Lit ("...", _); ParamExp _; Lit ("...", _) ] } ] -> true
      | _ -> false)

(* Metavariables *)

let%test "foo $X 2" =
  in_both (fun (strictness : strictness) ->
      match args strictness "foo $X 2" with
      | [ _; w; _ ] -> is_metavar "$X" w
      | _ -> false)

let%test "\"$X\"" =
  in_both (fun (strictness : strictness) ->
      match args strictness "\"$X\"" with
      | [ { parts = [ DblQuoted { parts = [ Metavar ("$X", _) ]; _ } ] } ] ->
          true
      | _ -> false)

let%test "$CMD foo" =
  in_both (fun (strictness : strictness) ->
      match args strictness "$CMD foo" with
      | [ w; _ ] -> is_metavar "$CMD" w
      | _ -> false)

(* A name which is not a metavariable stays an expansion. *)
let%test "echo $x $Xa $1" =
  in_both (fun (strictness : strictness) ->
      match args strictness "echo $x $Xa $1" with
      | [
       _;
       { parts = [ ParamExp _ ] };
       { parts = [ ParamExp _ ] };
       { parts = [ ParamExp _ ] };
      ] ->
          true
      | _ -> false)

let%test "echo $...ARGS hello" =
  in_both (fun (strictness : strictness) ->
      match args strictness "echo $...ARGS hello" with
      | [ _; { parts = [ Named_ellipsis ("$...ARGS", t) ] }; _ ] ->
          String.equal (text t) "$...ARGS"
      | _ -> false)

let%test "\"$...X\"" =
  in_both (fun (strictness : strictness) ->
      match args strictness "\"$...X\"" with
      | [
       { parts = [ DblQuoted { parts = [ Named_ellipsis ("$...X", _) ]; _ } ] };
      ] ->
          true
      | _ -> false)

let%test "foo <... bar ...>" =
  in_both (fun (strictness : strictness) ->
      match args strictness "foo <... bar ...>" with
      | [ _; { parts = [ Deep_ellipsis (o, w, c) ] } ] -> (
          String.equal (text o) "<..."
          && String.equal (text c) "...>"
          &&
          match w.parts with
          | [ Lit ("bar", _) ] -> true
          | _ -> false)
      | _ -> false)

let%test "<... $X ...>" =
  in_both (fun (strictness : strictness) ->
      match args strictness "<... $X ...>" with
      | [ { parts = [ Deep_ellipsis (_, w, _) ] } ] -> is_metavar "$X" w
      | _ -> false)

(* ${$X} carries the metavariable as its parameter. *)
let%test "eval ${$V}" =
  in_both (fun (strictness : strictness) ->
      match args strictness "eval ${$V}" with
      | [ _; { parts = [ ParamExp { short = false; param; _ } ] } ] ->
          is_lit_name "$V" param
      | _ -> false)

(* Metavariables in name slots *)

let%test "$X=42" =
  in_both (fun (strictness : strictness) ->
      match assigns strictness "$X=42" with
      | [ { name; append = false; eq_pos = Some eq; value = Some _; _ } ] ->
          is_lit_name "$X" name && String.equal (text eq) "="
      | _ -> false)

let%test "$X+=42" =
  in_both (fun (strictness : strictness) ->
      match assigns strictness "$X+=42" with
      | [ { name; append = true; eq_pos = Some eq; _ } ] ->
          is_lit_name "$X" name && String.equal (text eq) "+="
      | _ -> false)

let%test "$X=" =
  in_both (fun (strictness : strictness) ->
      match assigns strictness "$X=" with
      | [ { name; value = None; array = None; _ } ] -> is_lit_name "$X" name
      | _ -> false)

let%test "a=1 $X=2 cmd" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "a=1 $X=2 cmd" with
      | CallExpr { assigns = [ _; { name; _ } ]; args = [ _ ] } ->
          is_lit_name "$X" name
      | _ -> false)

let%test "declare -r $VAR=..." =
  in_both (fun (strictness : strictness) ->
      match assigns strictness "declare -r $VAR=..." with
      | [ _; { name; value = Some w; _ } ] ->
          is_lit_name "$VAR" name && is_ellipsis w
      | _ -> false)

let%test "local $X=1" =
  in_both (fun (strictness : strictness) ->
      match assigns strictness "local $X=1" with
      | [ { name; _ } ] -> is_lit_name "$X" name
      | _ -> false)

let%test "function $F { echo; }" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "function $F { echo; }" with
      | FuncDecl { name; rsrv_word = true; parens = false; _ } ->
          is_lit_name "$F" name
      | _ -> false)

let%test "function $F() { ...; }" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "function $F() { ...; }" with
      | FuncDecl { name; parens = true; _ } -> is_lit_name "$F" name
      | _ -> false)

let%test "for $X in 1 2; do echo; done" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "for $X in 1 2; do echo; done" with
      | ForClause { loop = WordIter { name; _ }; _ } -> is_lit_name "$X" name
      | _ -> false)

let%test "select $X in 1 2; do echo; done" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "select $X in 1 2; do echo; done" with
      | ForClause { select = true; loop = WordIter { name; _ }; _ } ->
          is_lit_name "$X" name
      | _ -> false)

(* A program has none of these constructs. *)

let%test "echo ... $X" =
  in_both (fun (strictness : strictness) ->
      match parse_program strictness "echo ... $X" with
      | Ok
          {
            stmts =
              [
                {
                  cmd =
                    Some
                      (CallExpr
                         {
                           args =
                             [
                               _;
                               { parts = [ Lit ("...", _) ] };
                               { parts = [ ParamExp _ ] };
                             ];
                           _;
                         });
                  _;
                };
              ];
          } ->
          true
      | _ -> false)

let%test "foo <... bar ...> x" =
  in_both (fun (strictness : strictness) ->
      match parse_program strictness "foo <... bar ...> x" with
      | Ok
          {
            stmts =
              [ { redirs = [ { op = RdrIn; _ }; { op = RdrOut; _ } ]; _ } ];
          } ->
          true
      | _ -> false)

(* Upstream: Lenient accepts any word as the name of a function, as
   bash. *)
let%test "Upstream: Lenient accepts any word as the name of a function, as bash"
    =
  match parse_program Upstream "function $F { echo; }" with
  | Error _ -> true
  | Ok _ -> false

(* A metavariable in the slot of a name: the subscripted parameter, the
   operand of an assignment or of [++] in arithmetic, the name of a
   function. *)
let%test "echo ${$X[1]}" =
  List.for_all
    (fun (src : string) ->
      (match (parse_pattern Upstream src, parse_program Upstream src) with
        | Ok _, Error _ -> true
        | _ -> false)
      (* Lenient accepts the program, as bash checks the name at run
         time *)
      && Result.is_ok (parse_pattern Lenient src))
    [
      "echo ${$X[1]}";
      "(( $X = 1 ))";
      "let $X=1";
      "(( $X++ ))";
      "echo $(( $X++ ))";
    ]

let%test "$F() { a; }" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "$F() { a; }" with
      | FuncDecl { name = Some ("$F", _); _ } -> true
      | _ -> false)

(* The control: a special parameter or a literal operand stay errors with
   Upstream; Lenient accepts them, as bash checks them at run time. *)
let%test "echo ${$[1]}" =
  List.for_all
    (fun (src : string) -> Result.is_error (parse_pattern Upstream src))
    [ "echo ${$[1]}"; "(( 1 = 1 ))"; "(( 1++ ))" ]

(* A metavariable as the operand of a prefix [++] or [--]. *)
let%test "++$X and --$X" =
  in_both (fun (strictness : strictness) ->
      let operand (x : arithm_expr option) : bool =
        match x with
        | Some
            (UnaryArithm
               {
                 op = Inc | Dec;
                 post = false;
                 x = Word { parts = [ Metavar ("$X", _) ] };
                 _;
               }) ->
            true
        | _ -> false
      in
      (match cmd strictness "(( ++$X ))" with
        | ArithmCmd { x; _ } -> operand x
        | _ -> false)
      && (match cmd strictness "let --$X" with
        | LetClause { exprs = [ x ]; _ } -> operand (Some x)
        | _ -> false)
      &&
      match args strictness "echo $(( --$X ))" with
      | [ _; { parts = [ ArithmExp { x; _ } ] } ] -> operand x
      | _ -> false)

(* The control: a literal operand, and a program, where [$X] is no
   metavariable. *)
let%test "++i" =
  in_both (fun (strictness : strictness) ->
      match cmd strictness "(( ++i ))" with
      | ArithmCmd
          {
            x =
              Some
                (UnaryArithm
                   { op = Inc; x = Word { parts = [ Lit ("i", _) ] }; _ });
            _;
          } ->
          true
      | _ -> false)
  && Result.is_error (parse_program Upstream "(( ++$X ))")

(* A deep expression as an argument of a declaration. *)
let%test "declare <... $X ...>" =
  in_both (fun (strictness : strictness) ->
      all_cases
        (fun (src : string) ->
          match assigns strictness src with
          | [
              { naked = true; value = Some { parts = [ Deep_ellipsis _ ] }; _ };
            ]
          | [
              _;
              { naked = true; value = Some { parts = [ Deep_ellipsis _ ] }; _ };
            ] ->
              true
          | _ -> false)
        [ "declare <... $X ...>"; "local x <... a ...>"; "export <... a ...>" ])

(* The control: a redirect after a declaration. *)
let%test "declare x <f" =
  in_both (fun (strictness : strictness) ->
      match stmts ~input_kind:Pattern strictness "declare x <f" with
      | [
       {
         cmd = Some (DeclClause { args = [ _ ]; _ });
         redirs = [ { op = RdrIn; _ } ];
         _;
       };
      ] ->
          true
      | _ -> false)

(* A block whose statement is an ellipsis, with a metavariable as the name
   of the function in every form. *)
let%test "function forms with an ellipsis body" =
  in_both (fun (strictness : strictness) ->
      all_cases
        (fun (src : string) ->
          match cmd strictness src with
          | FuncDecl
              {
                name = Some ("$F", _);
                body =
                  {
                    cmd =
                      Some
                        (Block
                           {
                             stmts =
                               [
                                 {
                                   cmd = Some (CallExpr { args = [ w ]; _ });
                                   _;
                                 };
                               ];
                             _;
                           });
                    _;
                  };
                _;
              } ->
              is_ellipsis w
          | _ -> false)
        [ "$F() { ... }"; "function $F { ... }"; "function $F() { ... }" ])

(* An ellipsis in place of case items. *)
let%test "case $X in ... esac" =
  in_both (fun (strictness : strictness) ->
      all_cases
        (fun ((src, items) : string * int) ->
          match cmd strictness src with
          | CaseClause { items = got; _ } ->
              Int.equal (List.length got) items
              && List.exists
                   (fun (entry : case_entry) ->
                     match entry with
                     | Case_ellipsis _ -> true
                     | Case_item _ -> false)
                   got
          | _ -> false)
        [
          ("case $X in ... esac", 1);
          ("case $X in\n...\nesac", 1);
          ("case $X in a) b;; ... esac", 2);
          ("case $X in ... ;; esac", 1);
          ("case $X in a) b;; ...\nc) d;; esac", 3);
        ])

(* A case operator other than [;;] after an ellipsis in place of case
   items, which the entry would not keep, is an error. *)
let%test "case $X in ... ;& esac" =
  in_both (fun (strictness : strictness) ->
      List.for_all
        (fun (src : string) ->
          match parse_pattern strictness src with
          | Error (Parse_error { text; _ }) ->
              String.equal text
                "an ellipsis in place of case items can only be followed by \
                 `;;`"
          | _ -> false)
        [ "case $X in ... ;& esac"; "case $X in ... ;;& esac" ])

(* The controls: [...)] and [...|a)] are patterns, of an item which is no
   ellipsis, and [}] after a word which is not an ellipsis is an
   argument. *)
let%test "case $X in ...) foo;; esac" =
  in_both (fun (strictness : strictness) ->
      all_cases
        (fun ((src, n) : string * int) ->
          match cmd strictness src with
          | CaseClause
              { items = [ Case_item { stmts = [ _ ]; patterns; _ } ]; _ } ->
              Int.equal (List.length patterns) n
          | _ -> false)
        [
          ("case $X in ...) foo;; esac", 1);
          ("case $X in ... ) foo;; esac", 1);
          ("case $X in ...|a) foo ;; esac", 2);
        ]
      &&
      match args strictness "echo a }" with
      | [ _; _; _ ] -> true
      | _ -> false)

(* A [}] after a statement which is a single ellipsis, after assignments
   too, ends the statement and closes the block; the controls: in a
   program, which Lenient reads to the end, and after an argument which is
   not the ellipsis alone, the [}] is an argument. *)
let%test "the } after an ellipsis statement" =
  in_both (fun (strictness : strictness) ->
      all_cases
        (fun ((src, statements) : string * int) ->
          match cmd strictness src with
          | Block { stmts; _ } -> Int.equal (List.length stmts) statements
          | _ -> false)
        [ ("{ ... }", 1); ("{ foo; ... }", 2); ("{ a=1 ... }", 1) ]
      && (match parse Lenient "{ ... }" with
        | {
         file =
           {
             stmts =
               [
                 {
                   cmd =
                     Some
                       (Block
                          {
                            stmts =
                              [
                                {
                                  cmd = Some (CallExpr { args = [ _; _ ]; _ });
                                  _;
                                };
                              ];
                            _;
                          });
                   _;
                 };
               ];
           };
         _;
        } ->
            true
        | _ -> false)
      &&
      match args strictness "echo ... }" with
      | [ _; _; _ ] -> true
      | _ -> false)
