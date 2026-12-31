(* Port of mvdan/sh syntax/lexer.go. See README.md in this directory.
   This interface lists the functions that the other modules call. *)

(* dquoteEscaped, positionalRuneParam, singleRuneParam, paramNameRune,
   paramNameStartRune. The argument is a code point, a byte, or one of the
   sentinels of [Bash_parser_state]. asciiLetter and asciiDigit are in
   [Bash_parser_state]. *)
val dquote_escaped : int -> bool
val positional_rune_param : int -> bool
val single_rune_param : int -> bool
val param_name_rune : int -> bool
val param_name_start_rune : int -> bool

(* rune: reads the next code point into [st.r] and returns it. *)
val rune : Bash_parser_state.t -> int

(* next: reads the next token into [st.tok], [st.val_], [st.pos] and
   [st.tok_end]. *)
val next : Bash_parser_state.t -> unit

(* Lenient: moves the lexer to the byte at the offset, which it reads
   next. *)
val seek : Bash_parser_state.t -> int -> unit

(* Lenient: [seek], then [next]: the token at the offset. *)
val read_from : Bash_parser_state.t -> int -> unit

(* peek and peekTwo: the next bytes of the program after [st.r], across
   segments, or [Bash_parser_state.rune_self] past the end. *)
val peek : Bash_parser_state.t -> int
val peek_two : Bash_parser_state.t -> int * int

(* paramToken *)
val param_token : Bash_parser_state.t -> int -> Bash_token.token

(* Appends bytes to [lit_bs], as Go's [append] on [p.litBs] does. *)
val append_lit : Bash_parser_state.t -> string -> unit

(* newLit and endLit *)
val new_lit : Bash_parser_state.t -> int -> unit
val end_lit : Bash_parser_state.t -> string

(* quotedHdocWord *)
val quoted_hdoc_word : Bash_parser_state.t -> AST_bash.word option

(* testUnaryOp and testBinaryOp *)
val test_unary_op : string -> Bash_token.un_test_operator option
val test_binary_op : string -> Bash_token.bin_test_operator option
