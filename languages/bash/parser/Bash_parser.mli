(* Port of mvdan/sh syntax/parser.go. See README.md in this directory. *)

(* The program and the errors, in the order of the input. With
   [Upstream], the parse stops at the first error, and [file] is then
   empty. With [Lenient], [file] holds every statement that parses. *)
type parsed = {
  file : AST_bash.file;
  errors : Bash_parser_state.error list;
  (* With [Lenient], the statements which the recovery skipped, in the
     order of the input: the error of each one and the offsets of its first
     byte and after its last byte. *)
  skipped : Bash_parser_state.skipped list;
}

(* With [Lenient], the number of missing tokens which a parse assumes. *)
val max_recovered_errors : int

(* Parse *)
val parse :
  strictness:Bash_parser_state.strictness ->
  input_kind:AST_bash.input_kind ->
  Bash_source.t ->
  parsed
