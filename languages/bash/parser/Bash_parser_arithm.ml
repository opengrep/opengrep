(* Port of mvdan/sh syntax/parser_arithm.go. See README.md in this
   directory. *)

open AST_bash
open Bash_parser_state
open Bash_parser_base

(* compact specifies whether we allow spaces between expressions.
   This is true for let *)
let rec arithm_expr (st : t) (compact : bool) : arithm_expr option =
  enter_node st;
  let x = arithm_expr_comma st compact in
  leave_node st;
  x

(* These function names are inspired by Bash's expr.c *)

and arithm_expr_comma (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_assign [ Comma ]

and arithm_expr_assign (st : t) (compact : bool) : arithm_expr option =
  (* Assign is different from the other binary operators because it's
     right-associative and needs to check that it's placed after a name *)
  let value = arithm_expr_ternary st compact in
  match Bash_token.bin_arit_operator_of_token st.tok with
  | Some
      (( AddAssgn | SubAssgn | MulAssgn | QuoAssgn | RemAssgn | AndAssgn
       | OrAssgn | XorAssgn | ShlAssgn | ShrAssgn | Assgn | AndBoolAssgn
       | OrBoolAssgn | XorBoolAssgn | PowAssgn ) as op) ->
      if compact && st.spaced then value
      else
        let x =
          match value with
          | Some x when is_arith_name x -> x
          (* Lenient: bash checks the left side of an assignment at run
             time. *)
          | Some x when lenient st -> x
          | Some _
          | None ->
              pos_err st st.pos
                (Printf.sprintf "%s must follow a name" (quoted_token st.tok))
        in
        let pos = st.pos and op_pos = cur_tok st and tok = st.tok in
        next_arith_op st compact;
        enter_node st;
        let y = arithm_expr_assign st compact in
        leave_node st;
        let y =
          match y with
          | Some y -> y
          | None -> follow_err_exp st pos (quoted_token tok)
        in
        Some (BinaryArithm { op_pos; op; x; y })
  | _ -> value

and arithm_expr_ternary (st : t) (compact : bool) : arithm_expr option =
  let value = arithm_expr_lor st compact in
  if (not (tok_is st Quest)) || (compact && st.spaced) then value
  else
    let value =
      match value with
      | Some value -> value
      | None ->
          cur_err st
            (Printf.sprintf "%s must follow an expression" (quoted_token st.tok))
    in
    let quest_pos = st.pos and quest_tok = cur_tok st in
    next_arith_op st compact;
    if tok_is st Colon then follow_err_exp st quest_pos (quoted_token Quest);
    let true_expr =
      match arithm_expr st compact with
      | Some true_expr -> true_expr
      | None -> follow_err_exp st quest_pos (quoted_token Quest)
    in
    if (not (tok_is st Colon)) && lenient st then
      (* Lenient: bash reports a missing ':' at run time; the '?' has the
         expression after it as its right operand. *)
      Some
        (BinaryArithm
           { op_pos = quest_tok; op = TernQuest; x = value; y = true_expr })
    else (
      if not (tok_is st Colon) then
        pos_err st quest_pos
          (Printf.sprintf "ternary operator missing %s after %s"
             (quoted_token Colon) (quoted_token Quest));
      let colon_pos = st.pos and colon_tok = cur_tok st in
      next_arith_op st compact;
      enter_node st;
      let false_expr = arithm_expr_ternary st compact in
      leave_node st;
      let false_expr =
        match false_expr with
        | Some false_expr -> false_expr
        | None -> follow_err_exp st colon_pos (quoted_token Colon)
      in
      Some
        (BinaryArithm
           {
             op_pos = quest_tok;
             op = TernQuest;
             x = value;
             y =
               BinaryArithm
                 {
                   op_pos = colon_tok;
                   op = TernColon;
                   x = true_expr;
                   y = false_expr;
                 };
           }))

and arithm_expr_lor (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_land [ OrArit; XorBool ]

and arithm_expr_land (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_bor [ AndArit ]

and arithm_expr_bor (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_bxor [ Or ]

and arithm_expr_bxor (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_band [ Xor ]

and arithm_expr_band (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_equality [ And ]

and arithm_expr_equality (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_comparison [ Eql; Neq ]

and arithm_expr_comparison (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_shift [ Lss; Gtr; Leq; Geq ]

and arithm_expr_shift (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_addition [ Shl; Shr ]

and arithm_expr_addition (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_multiplication [ Add; Sub ]

and arithm_expr_multiplication (st : t) (compact : bool) : arithm_expr option =
  arithm_expr_binary st compact arithm_expr_power [ Mul; Quo; Rem ]

and arithm_expr_power (st : t) (compact : bool) : arithm_expr option =
  (* Power is different from the other binary operators because it's
     right-associative *)
  let value = arithm_expr_unary st compact in
  if (not (tok_is st Power)) || (compact && st.spaced) then value
  else
    let value =
      match value with
      | Some value -> value
      | None ->
          cur_err st
            (Printf.sprintf "%s must follow an expression" (quoted_token st.tok))
    in
    let op = st.tok and pos = st.pos and op_pos = cur_tok st in
    next_arith_op st compact;
    enter_node st;
    let y = arithm_expr_power st compact in
    leave_node st;
    let y =
      match y with
      | Some y -> y
      | None -> follow_err_exp st pos (quoted_token op)
    in
    Some (BinaryArithm { op_pos; op = Pow; x = value; y })

and arithm_expr_unary (st : t) (compact : bool) : arithm_expr option =
  if not compact then ignore (got st Newl : bool);
  match Bash_token.un_arit_operator_of_token st.tok with
  | Some ((Not | BitNegation | Plus | Minus) as op) ->
      let pos = st.pos and op_pos = cur_tok st and tok = st.tok in
      next_arith_op st compact;
      enter_node st;
      let x = arithm_expr_unary st compact in
      leave_node st;
      let x =
        match x with
        | Some x -> x
        | None -> follow_err_exp st pos (quoted_token tok)
      in
      Some (UnaryArithm { op_pos; op; post = false; x })
  | _ -> arithm_expr_value st compact

and arithm_expr_value (st : t) (compact : bool) : arithm_expr option =
  match (st.tok, Bash_token.un_arit_operator_of_token st.tok) with
  | (AddAdd | SubSub), Some op -> (
      let pos = st.pos and op_pos = cur_tok st and tok = st.tok in
      ignore (next_arith st compact : bool);
      match Bash_pattern.metavar_name st with
      | Some _ -> (
          (* Pattern: a metavariable as the operand, [++$X]. *)
          match st.hooks.get_word st with
          | Some w ->
              Some (UnaryArithm { op_pos; op; post = false; x = Word w })
          | None -> follow_err st pos (quoted_token tok) "a literal")
      | None ->
          if not (tok_is st LitWord) then
            follow_err st pos (quoted_token tok) "a literal";
          let x = arithm_lit_word st compact (take_lit st) in
          Some (UnaryArithm { op_pos; op; post = false; x }))
  | LeftParen, _ ->
      let lparen_pos = st.pos and lparen = cur_tok st in
      next_arith_op st compact;
      let x = follow_arithm st LeftParen lparen_pos in
      let rparen = matched st lparen_pos LeftParen RightParen in
      (match (st.quote, st.tok) with
      | ParamExpArithm, LitWord ->
          (* Zsh subscripts never get here, so this only reports the error. *)
          (* Lenient: the error of zsh's subscript flags is not reported;
             the subscript is read again as a word if it does not parse. *)
          if not (lenient st) then
            reject_lang st lparen_pos [ LangZsh ] "subscript flags"
      | _ -> ());
      Some (arithm_postfix st compact (ParenArithm { lparen; rparen; x }))
  | LeftBrack, _ ->
      cur_err st
        (Printf.sprintf "%s must follow a name like a[i]" (quoted_token st.tok))
  | Colon, _ ->
      cur_err st
        (Printf.sprintf "ternary operator missing %s before %s"
           (quoted_token Quest) (quoted_token Colon))
  | LitWord, _ -> Some (arithm_lit_word st compact (take_lit st))
  | BckQuote, _
    when equal_quote_state st.quote ArithmExprLet && st.open_bquotes > 0 ->
      None
  | _ -> (
      match st.hooks.get_word st with
      | Some w -> Some (arithm_postfix st compact (Word w))
      | None -> None)

(* The case [_LitWord] of [arithmExprValue], once [getLit] has read the
   literal [l]. *)
and arithm_lit_word (st : t) (compact : bool) (l : lit) : arithm_expr =
  let value, _ = l in
  if tok_is st LeftParen && (not st.spaced) && valid_name value then
    arithm_postfix st compact (CallArithm (call_arithm st l))
  else if not (tok_is st LeftBrack) then
    arithm_postfix st compact
      (Word (word_one (Bash_pattern.whole_word_part st l)))
  else
    let index = st.hooks.either_index st in
    arithm_postfix st compact
      (Word
         (word_one
            (ParamExp
               {
                 (new_param_exp ~dollar:None ~short:true) with
                 param = Some l;
                 index = Some index;
               })))

(* The part of [arithmExprValue] after its switch, which every case but
   the prefix operators and the nil results reaches. *)
and arithm_postfix (st : t) (compact : bool) (x : arithm_expr) : arithm_expr =
  if compact && st.spaced then x
  else (
    if not compact then ignore (got st Newl : bool);
    match Bash_token.un_arit_operator_of_token st.tok with
    | Some ((Inc | Dec) as op) ->
        (* Lenient: bash checks the operand at run time. *)
        if (not (is_arith_name x)) && not (lenient st) then
          cur_err st
            (Printf.sprintf "%s must follow a name" (quoted_token st.tok));
        let op_pos = cur_tok st in
        ignore (next_arith st compact : bool);
        UnaryArithm { post = true; op_pos; op; x }
    | _ -> x)

(* callArithm parses a zsh math function call like atan(y, x),
   whose arguments are separated by commas. *)
and call_arithm (st : t) (name : lit) : call_arithm =
  (* Lenient: zsh's math function calls. *)
  if not (lenient st) then
    reject_lang st st.pos [ LangZsh ] "math function calls";
  let lparen_pos = st.pos and lparen = cur_tok st in
  enter_node st;
  ignore (next_arith st false : bool);
  let rec args_from (sep_tok : Bash_token.token) (sep_pos : pos)
      (rev_args : arithm_expr list) : arithm_expr list =
    if (not (tok_is st RightParen)) || not (List.is_empty rev_args) then (
      let arg =
        match arithm_expr_assign st false with
        | Some arg -> arg
        | None -> follow_err_exp st sep_pos (quoted_token sep_tok)
      in
      let rev_args = arg :: rev_args in
      if not (tok_is st Comma) then rev_args
      else
        let sep_tok = st.tok and sep_pos = st.pos in
        ignore (next_arith st false : bool);
        args_from sep_tok sep_pos rev_args)
    else rev_args
  in
  let args = List.rev (args_from LeftParen lparen_pos []) in
  leave_node st;
  let rparen = matched st lparen_pos LeftParen RightParen in
  { name; lparen; rparen; args }

(* nextArith consumes a token.
   It returns true if compact and the token was followed by spaces *)
and next_arith (st : t) (compact : bool) : bool =
  Bash_lexer.next st;
  if compact && st.spaced then true
  else (
    if not compact then ignore (got st Newl : bool);
    false)

and next_arith_op (st : t) (compact : bool) : unit =
  let pos = st.pos and tok = st.tok in
  if next_arith st compact then follow_err_exp st pos (quoted_token tok)

(* arithmExprBinary is used for all left-associative binary operators *)
and arithm_expr_binary (st : t) (compact : bool)
    (next_op : t -> bool -> arithm_expr option)
    (operators : Bash_token.bin_arit_operator list) : arithm_expr option =
  let open_nodes = st.open_nodes in
  let rec chain (value : arithm_expr option) : arithm_expr option =
    let found_op =
      List.find_opt
        (fun (op : Bash_token.bin_arit_operator) ->
          Bash_token.equal_token st.tok
            (Bash_token.token_of_bin_arit_operator op))
        operators
    in
    match found_op with
    | Some op when not (compact && st.spaced) ->
        let x =
          match value with
          | Some x -> x
          | None ->
              cur_err st
                (Printf.sprintf "%s must follow an expression"
                   (quoted_token st.tok))
        in
        (* Each operator in a chain nests the syntax tree one level deeper. *)
        enter_node st;
        let pos = st.pos and op_pos = cur_tok st in
        next_arith_op st compact;
        let y =
          match next_op st compact with
          | Some y -> y
          | None ->
              follow_err_exp st pos
                (quoted_token (Bash_token.token_of_bin_arit_operator op))
        in
        chain (Some (BinaryArithm { op_pos; op; x; y }))
    | _ ->
        st.open_nodes <- open_nodes;
        value
  in
  chain (next_op st compact)

(* isArithName *)
and is_arith_name (left : arithm_expr) : bool =
  match left with
  | Word { parts = [ Lit (value, _) ] } -> valid_name value
  | Word { parts = [ ParamExp pe ] } -> naked_index pe
  (* Pattern: a metavariable, as [$X] in [(( $X = 1 ))]. *)
  | Word { parts = [ Metavar _ ] } -> true
  | _ -> false

and follow_arithm (st : t) (ftok : Bash_token.token) (fpos : pos) : arithm_expr
    =
  match arithm_expr st false with
  | Some x -> x
  | None -> follow_err_exp st fpos (quoted_token ftok)

let peek_arithm_end (st : t) : bool = tok_is st RightParen && rune_is st ')'

let arithm_matching_err (st : t) (pos : pos) (left : Bash_token.token)
    (right : Bash_token.token) : 'a =
  match st.tok with
  | Lit
  | LitWord ->
      cur_err st
        (Printf.sprintf "not a valid arithmetic operator: %s" (quoted st.val_))
  | LeftBrack ->
      cur_err st
        (Printf.sprintf "%s must follow a name like a[i]"
           (quoted_token LeftBrack))
  | Colon ->
      cur_err st
        (Printf.sprintf "ternary operator missing %s before %s"
           (quoted_token Quest) (quoted_token Colon))
  | RightParen
  | EOF ->
      matching_err st pos left right
  | Period -> reject_lang st st.pos [ LangZsh ] "floating point arithmetic"
  | _ ->
      if all_arithm_expr st.quote then
        cur_err st
          (Printf.sprintf "not a valid arithmetic operator: %s"
             (quoted_token st.tok));
      matching_err st pos left right

let matched_arithm (st : t) (lpos : pos) (left : Bash_token.token)
    (right : Bash_token.token) : unit =
  if not (got st right) then arithm_matching_err st lpos left right

(* arithmEnd. The token covers both closing parentheses: the first is the
   current token, the second is [st.r], which ends at [st.bsp]. *)
let arithm_end (st : t) (ltok : Bash_token.token) (lpos : pos)
    (old : save_state) : AST_bash.tok =
  if not (peek_arithm_end st) then
    recover st
      (fun () -> recovered_tok st)
      (fun () -> arithm_matching_err st lpos ltok DblRightParen)
  else
    let start = st.pos and end_ = st.bsp in
    ignore (Bash_lexer.rune st : int);
    post_nested st old;
    let right = tok st ~start ~end_ in
    Bash_lexer.next st;
    right
