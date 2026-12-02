(* Pattern: the metavariables and ellipses of patterns, read from the
   source. See README.md in this directory. *)

open Bash_parser_state
open Bash_lexer
open AST_bash

(* Pattern: the end of the run of name bytes ([paramNameRune]) of the
   source starting at [off]. *)
let name_end (src : Bash_source.t) (off : int) : int =
  let segment = src.segments.(Bash_source.segment_at src off) in
  let rec from (i : int) : int =
    if i < segment.end_ && param_name_rune (Char.code src.text.[i]) then
      from (i + 1)
    else i
  in
  from off

(* Pattern: whether the source has [prefix] at [off]. *)
let source_has (src : Bash_source.t) (off : int) (prefix : string) : bool =
  let segment = src.segments.(Bash_source.segment_at src off) in
  off + String.length prefix <= segment.end_
  && String.equal (String.sub src.text off (String.length prefix)) prefix

(* Pattern: the metavariable [$X] of the source at [off], as a literal
   whose value carries the dollar. *)
let metavar_at (st : t) (off : int) : lit option =
  if source_has st.src off "$" then
    let end_ = name_end st.src (off + 1) in
    let name = String.sub st.src.text off (end_ - off) in
    if AST_generic.is_metavar_name name then Some (name, tok st ~start:off ~end_)
    else None
  else None

(* Pattern: the named ellipsis [$...X] of the source at [off]. *)
let named_ellipsis_at (st : t) (off : int) : string wrap option =
  if source_has st.src off "$..." then
    let end_ = name_end st.src (off + 4) in
    let name = String.sub st.src.text off (end_ - off) in
    if AST_generic.is_metavar_ellipsis name then
      Some (name, tok st ~start:off ~end_)
    else None
  else None

(* Pattern: an assignment to a metavariable, [$X=] or [$X+=]: the name,
   the token of the operator, whether it is [+=], and the offset after the
   operator. *)
type metavar_assign = {
  name : lit;
  eq_pos : tok;
  append : bool;
  value_start : int;
}

(* Pattern: the assignment to a metavariable of the source at [off]. *)
let metavar_assign_at (st : t) (off : int) : metavar_assign option =
  match metavar_at st off with
  | Some name ->
      let end_ = tok_end_offset (snd name) in
      let assign (append : bool) (op : int) : metavar_assign option =
        Some
          {
            name;
            eq_pos = tok st ~start:end_ ~end_:(end_ + op);
            append;
            value_start = end_ + op;
          }
      in
      if source_has st.src end_ "=" then assign false 1
      else if source_has st.src end_ "+=" then assign true 2
      else None
  | None -> None

(* Reads the runes up to the offset [end_]. *)
let rec skip_runes_to (st : t) (end_ : int) : unit =
  if next_pos st < end_ then (
    ignore (rune st);
    skip_runes_to st end_)

(* Reads the runes up to the offset [end_], and the token after them. *)
let consume_to (st : t) (end_ : int) : unit =
  skip_runes_to st end_;
  next st

(* Pattern: whether the current token starts a deep expression [<...]. *)
let deep_ellipsis_start (st : t) : bool =
  is_pattern st && tok_is st RdrIn && source_has st.src st.pos "<..."

(* Pattern: the metavariable of a [Dollar] token which is a whole name,
   such as the name of a function or of a loop variable. *)
let metavar_name (st : t) : lit option =
  if is_pattern st && tok_is st Dollar then metavar_at st st.pos else None

(* Pattern: [metavar_name], which is consumed with the token. *)
let take_metavar_name (st : t) : lit option =
  match metavar_name st with
  | Some name ->
      consume_to st (tok_end_offset (snd name));
      Some name
  | None -> None

(* Pattern: the ellipsis in place of case items at the current token, as in
   [case $X in ... esac]: a [...] which neither [)] nor [|] follows, which
   would make it a pattern. *)
let case_ellipsis (st : t) : tok option =
  if
    is_pattern st && lit_word_is st "..."
    &&
    match byte_after_blanks st with
    | Some (')' | '|') -> false
    | Some _
    | None ->
        true
  then Some (cur_tok st)
  else None

(* Pattern: the word part of a literal [l] which is a whole word: an
   [Ellipsis] for [...] in a pattern, the literal otherwise. *)
let whole_word_part (st : t) (l : lit) : word_part =
  match l with
  | "...", tok when is_pattern st -> Ellipsis tok
  | _ -> Lit l
