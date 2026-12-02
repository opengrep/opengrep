(* Note!!
   `program` and `any` will behave slightly differently on metavariables.
   `program` assumes a target, and `any` assumes a pattern.
*)

(* A scalar has the size of its text in bytes (at least 1), a sequence or a
 * mapping has size 1, and a tag adds its length. The unexpanded size of an
 * input, a file with all its documents or a pattern, counts an alias as 1;
 * the expanded size counts it as the expanded size of its anchored node.
 * Every entry point raises Parsing_error.Other_error when the expanded
 * size exceeds [max_expansion_ratio] times the unexpanded size or exceeds it
 * by more than [max_expansion_difference]. *)

(* Parsing a YAML file.
 * This may raise Parsing_error.Other_error.
 *)
val program :
  max_expansion_ratio:int ->
  max_expansion_difference:int ->
  Fpath.t ->
  AST_generic.program

(* parsing a semgrep YAML pattern *)
val any :
  max_expansion_ratio:int ->
  max_expansion_difference:int ->
  string ->
  AST_generic.any

(* Parsing a YAML rule file: every alias is replaced with its anchored node,
 * shared rather than copied, whereas [program] keeps G.Alias so that
 * patterns can match it. *)
val rule_file :
  max_expansion_ratio:int ->
  max_expansion_difference:int ->
  Fpath.t ->
  AST_generic.program
