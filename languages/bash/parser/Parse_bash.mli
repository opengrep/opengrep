(* Entry points of the shell parser for the parsing of targets and patterns,
   with [Lenient] strictness. *)

(* An error of the parser: the location from its position to the end of
   the shell word there or to the next error in that word, and its text,
   which is always given. *)
type error = Parsing_error.skipped

(* The statements of a source that parse and the errors, in the order of
   the input. *)
val parse_source : AST_bash.input_kind -> Bash_source.t -> AST_bash.file * error list

(* The source of a file, its statements that parse and the errors, in the
   order of the input. *)
val parse : Fpath.t -> Bash_source.t * AST_bash.file * error list

(* The source of a pattern and its statements. A pattern parses
   completely: an error raises [Parsing_error.Syntax_error] with the token
   at the position of the first error. *)
val parse_pattern : string -> Bash_source.t * AST_bash.file
