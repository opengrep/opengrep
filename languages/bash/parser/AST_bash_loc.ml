(* Port of the [Pos] methods of mvdan/sh syntax/nodes.go that the parser
   uses. See README.md in this directory. A method
   returns the token at the position upstream returns. *)

open AST_bash

(* Lit.Pos *)
let lit_pos (l : lit) : tok = snd l

(* ParamExp.Pos. Upstream dereferences [Param] when [Dollar] is unset;
   every parameter expansion without a dollar has a parameter. *)
let param_exp_pos (pe : param_exp) : tok =
  match (pe.dollar, pe.param) with
  | Some dollar, _ -> dollar
  | None, Some param -> lit_pos param
  | None, None ->
      invalid_arg "a parameter expansion without a dollar has a parameter"

(* The [Pos] methods of the word parts. *)
let word_part_pos (part : word_part) : tok =
  match part with
  | Lit l -> lit_pos l
  | SglQuoted q -> q.left
  | DblQuoted q -> q.left
  | ParamExp pe -> param_exp_pos pe
  | CmdSubst c -> c.left
  | ArithmExp a -> a.left
  | ProcSubst p -> p.op_pos
  | ExtGlob e -> e.op_pos
  | BraceExp b -> b.lbrace
  | Ellipsis t -> t
  | Metavar (_, t) -> t
  | Named_ellipsis (_, t) -> t
  | Deep_ellipsis (t, _, _) -> t

(* Word.Pos. A word has at least one part. *)
let word_pos (w : word) : tok =
  match w.parts with
  | part :: _ -> word_part_pos part
  | [] -> invalid_arg "a word has at least one part"

(* Assign.Pos. An assignment has a name or a value. *)
let assign_pos (a : assign) : tok =
  match (a.name, a.value) with
  | Some name, _ -> lit_pos name
  | None, Some value -> word_pos value
  | None, None -> invalid_arg "an assignment has a name or a value"

(* The last token of a word part: the token at which upstream's [End]
   method ends, for the parts which [Bash_parser] reads in a function
   name. *)
let word_part_last_tok (part : word_part) : tok =
  match part with
  | Lit (_, t) -> t
  | SglQuoted q -> q.right
  | DblQuoted q -> q.right
  | ParamExp pe -> (
      match (pe.rbrace, pe.param) with
      | Some t, _ -> t
      | None, Some param -> lit_pos param
      | None, None -> param_exp_pos pe)
  | CmdSubst c -> c.right
  | ArithmExp a -> a.right
  | ProcSubst p -> p.rparen
  | ExtGlob e -> e.op_pos
  | BraceExp b -> b.rbrace
  | Ellipsis t -> t
  | Metavar (_, t) -> t
  | Named_ellipsis (_, t) -> t
  | Deep_ellipsis (_, _, t) -> t

(* The last token of a word. *)
let word_last_tok (w : word) : tok =
  match List.rev w.parts with
  | part :: _ -> word_part_last_tok part
  | [] -> invalid_arg "a word has at least one part"
