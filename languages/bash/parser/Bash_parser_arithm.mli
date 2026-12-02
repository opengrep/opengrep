(* Port of mvdan/sh syntax/parser_arithm.go. See README.md in this
   directory. This interface lists the functions that parser.go calls. *)

open Bash_parser_state

(* arithmExpr *)
val arithm_expr : t -> bool -> AST_bash.arithm_expr option

(* followArithm *)
val follow_arithm : t -> Bash_token.token -> pos -> AST_bash.arithm_expr

(* arithmMatchingErr *)
val arithm_matching_err : t -> pos -> Bash_token.token -> Bash_token.token -> 'a

(* matchedArithm *)
val matched_arithm : t -> pos -> Bash_token.token -> Bash_token.token -> unit

(* arithmEnd: the token of the closing parentheses, or a recovered token. *)
val arithm_end : t -> Bash_token.token -> pos -> save_state -> AST_bash.tok
