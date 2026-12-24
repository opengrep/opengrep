(* Yoann Padioleau
 *
 * Copyright (C) 2019-2021 r2c
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file license.txt.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * license.txt for more details.
 *)

module T = Parser_python

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* The goal for this module is to add extra "closing" tokens
 * for the grammar to remain simple. The closing tokens
 * are usually one NEWLINE and a few DEDENTs.
 *
 * This file:
 *  class A:
 *     def f():
 *        bar()
 *
 * is tokenized as (skipping the TCommentSpace):
 *  [class; A; :; NEWLINE; INDENT;
 *   def; f; (; ); :; NEWLINE; IDENT;
 *   bar; (; ); NEWLINE; #1
 *   DEDENT; DEDENT; #2
 *   NEWLINE; EOF
 *
 * Instead if bar() is replaced by '...', many .pyi files do not have
 * the trailing NEWLINE which causes some missing DEDENT which would
 * cause parsing errors. This is why for those files we must
 * insert the NEWLINE at #1, and matching DEDENT at #2.
 *
 * alt:
 *  - could insert those closing tokens during error recovery
 *  - could look at state.offset_stack when encounters EOF in the lexer
 *    and also pop and create the DEDENT.
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let rec add_dedent_aux num ii xs =
  if num <= 0 then xs else T.DEDENT ii :: add_dedent_aux (num - 1) ii xs

let add_dedent num ii xs =
  if num <= 0 then xs
    (* this closes the small_stmt from the stmt_list in suite (see grammar)
     * which then can be reduced by the series of DEDENT created by
     * add_dedent_aux.
     *)
  else T.NEWLINE ii :: add_dedent_aux num ii xs

(*****************************************************************************)
(* Soft keywords: match / case (PEP 634)                                      *)
(*****************************************************************************)
(* `match` and `case` are *soft* keywords in Python 3.10+: they are normal
 * identifiers except at the head of a structural-pattern-matching statement.
 * The lexer therefore tokenizes them as plain NAMEs. This pass rewrites those
 * NAMEs into dedicated MATCH / CASE tokens only when the surrounding shape is
 * unambiguously a match-statement, leaving ordinary uses (a variable,
 * function, or attribute called `match` or `case`) untouched.
 *)

let is_trivia = function
  | T.TCommentSpace _
  | T.TComment _ ->
      true
  | _ -> false

(* True if the next non-trivia token starts a new statement.
 * Start-of-file is also a boundary (the caller seeds the flag with true).
 *)
let is_stmt_boundary = function
  | T.NEWLINE _
  | T.INDENT _
  | T.DEDENT _
  | T.SEMICOL _ ->
      true
  | _ -> false

let rec skip_trivia = function
  | t :: xs when is_trivia t -> skip_trivia xs
  | xs -> xs

(* True iff [xs], the tokens right after the colon of a candidate match
 * statement header, begins with NEWLINE INDENT NAME("case") (modulo trivia).
 *)
let block_starts_with_case xs =
  match skip_trivia xs with
  | T.NEWLINE _ :: xs -> (
      match skip_trivia xs with
      | T.INDENT _ :: xs -> (
          match skip_trivia xs with
          | T.NAME ("case", _) :: _ -> true
          | _ -> false)
      | _ -> false)
  | _ -> false

(* The replacement field of an f-string opens with FSTRING_LBRACE and
 * closes with RBRACE. *)
let is_opening_bracket (tok : T.token) : bool =
  match tok with
  | T.LPAREN _
  | T.LBRACK _
  | T.LBRACE _
  | T.FSTRING_LBRACE _ ->
      true
  | _ -> false

let is_closing_bracket (tok : T.token) : bool =
  match tok with
  | T.RPAREN _
  | T.RBRACK _
  | T.RBRACE _ ->
      true
  | _ -> false

(* The tokens after the bracket that closes the [depth] brackets already
 * open, or [None] if a NEWLINE or EOF comes first. The lexer turns a
 * newline inside brackets into TCommentSpace, so in valid input no NEWLINE
 * comes before the closing bracket. *)
let rec after_closing_bracket (depth : int) (toks : T.token list) :
    T.token list option =
  match toks with
  | [] -> None
  | t :: xs when is_opening_bracket t -> after_closing_bracket (depth + 1) xs
  | t :: xs when is_closing_bracket t ->
      if depth <= 1 then Some xs else after_closing_bracket (depth - 1) xs
  | (T.NEWLINE _ | T.EOF _) :: _ -> None
  | _ :: xs -> after_closing_bracket depth xs

(* Scan forward looking for a match-header COLON outside brackets.
 * Returns [Some xs] where [xs] are the tokens after the colon, or [None]
 * if we reach a top-level NEWLINE / EOF first (i.e. not a header line).
 *)
let rec find_header_after_colon (toks : T.token list) : T.token list option =
  match toks with
  | [] -> None
  | t :: xs when is_opening_bracket t ->
      Option.bind (after_closing_bracket 1 xs) find_header_after_colon
  (* unbalanced closer at top level: malformed, bail out *)
  | t :: _ when is_closing_bracket t -> None
  | T.COLON _ :: xs -> Some xs
  | (T.NEWLINE _ | T.EOF _) :: _ -> None
  | _ :: xs -> find_header_after_colon xs

(* True iff the current indent [depth] is exactly one level under the
 * innermost active match body, which is where a statement-start
 * NAME("case") should be rewritten.
 *)
let at_case_level depth = function
  | d :: _ -> depth = d + 1
  | [] -> false

(* Walk the token stream once, rewriting soft-keyword NAMEs in place.
 *   - [depth]: current absolute INDENT depth (0 at top level);
 *   - [match_depths]: stack of depths at which each enclosing active match
 *     body was opened (innermost first). Frames are popped when we DEDENT
 *     back to or below their opening depth, which transparently handles
 *     nested match statements.
 *   - [prev_bound]: whether the next non-trivia token starts a statement.
 *)
let rec rewrite depth match_depths prev_bound = function
  | [] -> []
  | T.INDENT ii :: xs ->
      T.INDENT ii :: rewrite (depth + 1) match_depths true xs
  | T.DEDENT ii :: xs ->
      let depth' = depth - 1 in
      let match_depths' =
        match match_depths with
        | d :: ds when depth' <= d -> ds
        | _ -> match_depths
      in
      T.DEDENT ii :: rewrite depth' match_depths' true xs
  | (T.NAME ("match", ii) as t) :: xs when prev_bound -> (
      match find_header_after_colon xs with
      | Some after when block_starts_with_case after ->
          T.MATCH ii :: rewrite depth (depth :: match_depths) false xs
      | _ -> t :: rewrite depth match_depths false xs)
  | T.NAME ("case", ii) :: xs
    when prev_bound && at_case_level depth match_depths ->
      T.CASE ii :: rewrite depth match_depths false xs
  | t :: xs ->
      let prev_bound' =
        if is_trivia t then prev_bound else is_stmt_boundary t
      in
      t :: rewrite depth match_depths prev_bound' xs

let rewrite_match_case toks = rewrite 0 [] true toks

(*****************************************************************************)
(* Soft keyword: type (PEP 695 'type' statement)                             *)
(*****************************************************************************)
(* Mirrors rewrite_match_case above: rewrite NAME("type") to TYPE only when
 * it unambiguously heads a `type X = ...` or `type X[T] = ...` statement
 * (not `type(x)`, `type = 5` or `type[x] = 5`). Two names in a row are not
 * an expression, so `type X` at the start of a statement has no other
 * reading.
 *)

let starts_with_eq (toks : T.token list) : bool =
  match skip_trivia toks with
  | T.EQ _ :: _ -> true
  | _ -> false

let starts_type_alias (toks : T.token list) : bool =
  match skip_trivia toks with
  | T.NAME _ :: xs -> (
      match skip_trivia xs with
      | T.LBRACK _ :: xs -> (
          match after_closing_bracket 1 xs with
          | Some rest -> starts_with_eq rest
          | None -> false)
      | xs -> starts_with_eq xs)
  | _ -> false

let rec rewrite_type_alias_aux prev_bound = function
  | [] -> []
  | (T.NAME ("type", ii) as t) :: xs when prev_bound ->
      if starts_type_alias xs then T.TYPE ii :: rewrite_type_alias_aux false xs
      else t :: rewrite_type_alias_aux false xs
  | t :: xs ->
      let prev_bound' =
        if is_trivia t then prev_bound
        else
          match t with
          (* `suite` allows a same-line simple_stmt after the colon (e.g.
           * `if cond: type Alias = int`), so a colon opens a statement
           * here too, not just NEWLINE/INDENT/DEDENT/";". *)
          | T.COLON _ -> true
          | _ -> is_stmt_boundary t
      in
      t :: rewrite_type_alias_aux prev_bound' xs

let rewrite_type_alias toks = rewrite_type_alias_aux true toks

(*****************************************************************************)
(* Python 2: except E, v                                                      *)
(*****************************************************************************)
(* The Python 2 grammar has `'except' test [('as' | ',') test]`, so in
 * `except E, v:` the comma binds the exception to `v` as `as` does. Python 3
 * reads the same tokens as a tuple of exception types (PEP 758). In Python 2
 * mode the first comma outside brackets in the clause is rewritten to AS
 * where the target is an identifier, the only target the grammar has after
 * AS; before any other target the comma stays.
 *)
let is_identifier_target (toks : T.token list) : bool =
  match skip_trivia toks with
  | T.NAME _ :: xs -> (
      match skip_trivia xs with
      | T.COLON _ :: _ -> true
      | _ -> false)
  | _ -> false

let rec rewrite_except_comma (depth : int) (toks : T.token list) :
    T.token list =
  match toks with
  | [] -> []
  | T.COMMA ii :: xs when Int.equal depth 0 ->
      if is_identifier_target xs then T.AS ii :: xs else toks
  | (T.COLON _ | T.NEWLINE _ | T.EOF _) :: _ when Int.equal depth 0 -> toks
  | t :: xs when is_opening_bracket t ->
      t :: rewrite_except_comma (depth + 1) xs
  | t :: xs when is_closing_bracket t ->
      t :: rewrite_except_comma (depth - 1) xs
  | t :: xs -> t :: rewrite_except_comma depth xs

let rec rewrite_python2_except (toks : T.token list) : T.token list =
  match toks with
  | [] -> []
  | (T.EXCEPT _ as t) :: xs ->
      t :: rewrite_python2_except (rewrite_except_comma 0 xs)
  | t :: xs -> t :: rewrite_python2_except xs

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)
let fix_tokens ~(python2 : bool) (toks : T.token list) : T.token list =
  let toks = rewrite_match_case toks in
  let toks = rewrite_type_alias toks in
  let toks = if python2 then rewrite_python2_except toks else toks in
  let rec aux indent xs =
    match xs with
    | [ T.NEWLINE ii; T.EOF _ ] -> add_dedent indent ii xs
    | [ T.EOF ii ] -> add_dedent indent ii [ T.NEWLINE ii; T.EOF ii ]
    | [] -> raise Common.Impossible
    | x :: xs ->
        let new_indent =
          match x with
          | T.INDENT _ -> indent + 1
          | T.DEDENT _ -> indent - 1
          | _ -> indent
        in
        x :: aux new_indent xs
  in
  aux 0 toks
