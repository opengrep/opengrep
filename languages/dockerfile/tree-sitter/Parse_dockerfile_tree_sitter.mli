(*
   Map tree-sitter-dockerfile CST to an AST.

   Note that this relies on Bash_parser to parse
   the bash constructs inside the Dockerfile.
*)

(* The program and the errors of its shell programs, in the order of the
   input. *)
val parse :
  Fpath.t ->
  (AST_dockerfile.program, unit) Tree_sitter_run.Parsing_result.t
  * Parse_bash.error list

val parse_pattern :
  string -> (AST_dockerfile.program, unit) Tree_sitter_run.Parsing_result.t

(*
   The input can be a sequence of dockerfile instructions
   or a bash snippet.
*)
val parse_docker_or_bash_pattern :
  string -> (AST_generic.any, unit) Tree_sitter_run.Parsing_result.t
