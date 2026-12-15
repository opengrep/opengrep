(*
   Convert the shell syntax tree to the generic AST.
*)

(*
   Convert a target program, parsed from a source, to the generic AST.
*)
val program : Bash_source.t -> AST_bash.file -> AST_generic.program
val any : Bash_source.t -> AST_bash.file -> AST_generic.any

(* internal function used also in Dockerfile_to_generic *)
val program_with_env :
  AST_bash.input_kind -> Bash_source.t -> AST_bash.file -> AST_generic.program
