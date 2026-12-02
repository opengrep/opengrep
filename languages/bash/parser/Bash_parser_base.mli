(* The functions of mvdan/sh syntax/parser.go which call the lexer and
   which parser_arithm.go uses. See README.md in this directory.

   An argument [left] or [right] of an error function is the text of the
   argument as upstream prints it: [Bash_parser_state.quoted] or
   [Bash_parser_state.quoted_token] for an argument formatted with [%#q],
   the text itself for an argument wrapped in [noQuote]. *)

open Bash_parser_state

(* got *)
val got : t -> Bash_token.token -> bool

(* followErr, followErrExp *)
val follow_err : t -> pos -> string -> string -> 'a
val follow_err_exp : t -> pos -> string -> 'a

(* matchingErr *)
val matching_err : t -> pos -> Bash_token.token -> Bash_token.token -> 'a

(* matched: the token [right], or a recovered token. *)
val matched : t -> pos -> Bash_token.token -> Bash_token.token -> AST_bash.tok

(* getLit, for a current token which is a literal: the literal, which is
   then consumed. *)
val take_lit : t -> AST_bash.lit

(* getLit *)
val get_lit : t -> AST_bash.lit option
