(* The functions of mvdan/sh syntax/parser.go which call the lexer and
   which parser_arithm.go uses. See README.md in this directory. *)

open Bash_parser_state

(* got *)
let got (st : t) (tok : Bash_token.token) : bool =
  if tok_is st tok then (
    Bash_lexer.next st;
    true)
  else false

(* followErr *)
let follow_err (st : t) (pos : pos) (left : string) (right : string) : 'a =
  pos_err st pos (Printf.sprintf "%s must be followed by %s" left right)

(* followErrExp *)
let follow_err_exp (st : t) (pos : pos) (left : string) : 'a =
  follow_err st pos left "an expression"

(* matchingErr *)
let matching_err (st : t) (lpos : pos) (left : Bash_token.token)
    (right : Bash_token.token) : 'a =
  pos_err st lpos
    (Printf.sprintf "reached %s without matching %s with %s"
       (quoted_token st.tok) (quoted_token left) (quoted_token right))

(* matched *)
let matched (st : t) (lpos : pos) (left : Bash_token.token)
    (right : Bash_token.token) : AST_bash.tok =
  let start = st.pos and end_ = st.tok_end in
  if got st right then tok st ~start ~end_
  else
    recover st
      (fun () -> recovered_tok st)
      (fun () -> matching_err st lpos left right)

(* getLit, for a current token which is a literal: the literal, which is
   then consumed. *)
let take_lit (st : t) : AST_bash.lit =
  let l = lit st st.pos st.val_ in
  Bash_lexer.next st;
  l

(* getLit *)
let get_lit (st : t) : AST_bash.lit option =
  if Bash_token.is_lit st.tok then Some (take_lit st) else None
