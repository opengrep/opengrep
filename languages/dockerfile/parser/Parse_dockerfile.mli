(* Entry points of the Dockerfile parser for targets and patterns, with
   [Lenient] strictness. *)

(* An error: the location of the part of the input it concerns, and its
   text, which is always given. *)
type error = Parsing_error.skipped

(* The program of a source, and the errors of the parser, of the
   instructions that docker build rejects, which the program leaves out,
   and of the shell programs, in the order of the input. *)
val parse_source :
  AST_bash.input_kind ->
  Dockerfile_source.t ->
  AST_dockerfile.program * error list

(* [parse_source] of a file. *)
val parse : Fpath.t -> AST_dockerfile.program * error list

(* The program of a pattern, which parses completely: an error raises
   [Parsing_error.Syntax_error] with the token of the first error. *)
val parse_pattern : string -> AST_dockerfile.program

(* The pattern as Dockerfile instructions or, when it does not parse as
   such, as a shell program. *)
val parse_docker_or_bash_pattern : string -> AST_generic.any
