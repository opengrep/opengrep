val str_of_ident : AST_generic.ident -> string

(* The code point of a text that is exactly one character in UTF-8, as the
 * contents of a character literal written without an escape. *)
val code_point_of_text : string -> int option

(* [code_point_of_text] of the text between a leading and a trailing single
 * quote, as a character literal kept with its quotes. *)
val code_point_of_quoted_text : string -> int option

(* expr conversions *)

exception NotAnExpr

(* A parameter that a call fills implicitly, outside its positional
 * arguments: a Scala `using` parameter ([AST_generic.using_tag]). *)
val is_context_param : AST_generic.parameter -> bool

(* The constructs of the shell front ends that are calls of hidden
   functions, as a simple command, a call of "!sh_cmd!" *)
type shell_construct =
  | Command
  | Coproc
  | Expand
  | Var_names
  | Array_keys
  | Concat
  | Quoted_concat
  | Translate
  | Cmd_subst
  | Proc_subst
  | Proc_subst_out
  | Proc_subst_temp
  | Redirect
  | Arithm_exp
  | Arithm_cmd
  | Test
  | Time
  | Brace_exp
  | Brace_seq

val shell_constructs : shell_construct list

(* The identifier of the hidden function of a construct *)
val shell_callee_id : shell_construct -> string

(* The construct whose hidden function [callee] is. The identifier must be
   hidden: a function of another language of the same text is not one. *)
val shell_construct_of_callee : AST_generic.expr -> shell_construct option

(* The kinds of the OtherExpr and OtherCond of the shell front ends: a
   pattern of filename expansion, a word that starts with '~', an 'until'
   condition *)
val shell_glob_kind : string
val shell_tilde_kind : string
val shell_until_kind : string

(* The kinds of the OtherExpr of a word of pattern matching with a pattern
   character, as a case pattern 'a*', and of an unquoted literal of a
   regular expression, the right operand of '=~': neither stands for its
   text *)
val shell_pattern_kind : string
val shell_regex_kind : string

(* The operators of shell redirections *)
type shell_redirection_operator =
  | Rdr_out
  | Rdr_append
  | Rdr_in
  | Rdr_in_out
  | Rdr_dup_in
  | Rdr_dup_out
  | Rdr_clobber
  | Rdr_append_clobber
  | Rdr_heredoc
  | Rdr_heredoc_tabs
  | Rdr_herestring
  | Rdr_all
  | Rdr_all_clobber
  | Rdr_append_all
  | Rdr_append_all_clobber

(* The key of a shell redirection, the keyword of its argument: its
   descriptor, if any, followed by its operator, as "2>" *)
val shell_redirection_key :
  string option -> shell_redirection_operator -> string

(* The descriptor and the operator of the key of a shell redirection, the
   inverse of [shell_redirection_key] *)
val shell_redirection_of_key :
  string -> (string option * shell_redirection_operator) option

(* What a shell redirection of key [key], its descriptor and operator, as
   "0<" or "<<<", makes the standard input of its command: the value of its
   here-string or here-document, a file, as '<f', or another descriptor, as
   '<&3'; None for a redirection of another descriptor *)
type shell_input =
  | Shell_input_value
  | Shell_input_file
  | Shell_input_descriptor

val shell_input_of_redirection : string -> shell_input option

(* What a shell redirection of key [key] makes the standard output of its
   command: a file, as '>f', '1>>f' and '&>f', or another descriptor, as
   '>&2'; None for a redirection of another descriptor *)
type shell_output = Shell_output_file | Shell_output_descriptor

val shell_output_of_redirection : string -> shell_output option

(* The bash builtins that do not read their standard input, as 'echo' *)
val shell_builtin_ignores_stdin : string -> bool

(* Shell facts about the words of commands, each its text when it is a
   literal, None otherwise *)

(* Whether a program, by its path, is a POSIX shell, which the bash parser
   reads: sh, bash, dash, ash, ksh, mksh *)
val shell_interpreter : string -> bool

(* Whether a POSIX shell run with the arguments [args] reads its script
   from its standard input: without '-c' and without an operand, which
   would be a script file, unless '-s' makes the operands the positional
   parameters. The options are bash's: '-eo pipefail', '--rcfile f'; '-'
   ends them. *)
val shell_reads_script_from_stdin : string option list -> bool

(* The number of words of the wrappers that start the words [words] of a
   command and run the rest as a command: 'sudo', 'env', 'command' (not
   'command -v'), 'exec', 'builtin', 'nice', 'nohup', 'time', 'timeout',
   with their options, the assignments of 'env' and the duration of
   'timeout' *)
val shell_wrapper_length : string option list -> int

(* Whether the command [name] with the arguments [args] may write to its
   standard output: not 'printf -v', a declaration builtin with operands
   and without '-p', '-f' or '-F', 'set' with arguments other than '-o',
   'alias' of assignments, 'cd' other than 'cd -', 'shift', 'unset',
   'true', 'false', ':' *)
val shell_command_writes_stdout : string -> string option list -> bool

(* A brace expansion of a shell word, '{a,b}' or '{1..3}' *)
val is_shell_brace_expansion : AST_generic.expr -> bool

(* A shell word that is or has a brace expansion, as '/{a,b}' *)
val is_shell_brace_word : AST_generic.expr -> bool

(* The positional arguments of a call *)
val shell_arguments_of_call : AST_generic.argument list -> AST_generic.expr list

(* The number of words that a shell word expands to by brace expansion, at
   most [max_int], computed without listing them *)
val shell_word_count : AST_generic.expr -> int

(* The kind of the OtherExpr that stands for the words of a brace expansion
   that [shell_word_list_expansion] does not list *)
val shell_brace_gap_kind : string

(* The words of a word list, as the arguments of a shell command, as bash
   passes them, when one has brace expansions: each brace word is the words
   it expands to, in bash's order, each a String or a concatenation with the
   range of the brace word. A pattern of [budget] elements other than
   ellipses matches at most [budget] of them: a brace word of more than
   [2 * budget] words is its first [budget] words, a gap of kind
   [shell_brace_gap_kind] that only an ellipsis matches, and its last
   [budget] words, which are produced lazily. Words that bash removes,
   empty and unquoted, are kept. *)
(* An element of a word list with brace expansions: a brace word, or the
   assignment of a declaration builtin of a brace word, as 'declare
   d={a,b}', which bash 5 runs as 'declare d=a d=b' *)
val shell_list_element_with_braces : AST_generic.expr -> bool

val shell_word_list_expansion :
  int -> AST_generic.expr list -> AST_generic.expr list option

(* The words of the arguments of a shell [Command], its name and
   its arguments, and the values of its prefix assignments, its optional
   keyword arguments. *)
val shell_command_parts :
  AST_generic.argument list -> AST_generic.expr list * AST_generic.expr list

(* A shell command with its redirections ([AST_generic.OSWS_Redirection]). *)
val is_redirection_stmt : AST_generic.stmt -> bool

(* A shell command with its redirections in an expression context, as an
   operand of a pipeline. *)
val is_redirection_expr : AST_generic.expr -> bool

(* The alternatives of a statement pattern that are shell commands with
   their redirections, as a pattern: the pattern itself, or the
   alternatives of a [DisjStmt] that are. *)
val redirection_alternatives : AST_generic.stmt -> AST_generic.stmt option

(* The same for an expression pattern and [DisjExpr], which equivalences
   build *)
val redirection_expr_alternatives : AST_generic.expr -> AST_generic.expr option

(* The command of a shell command with its redirections, which a pattern
   without redirections matches *)
val redirected_command : AST_generic.any -> AST_generic.stmt option

(* An argument that fills a context parameter, as `x` in Scala's
 * `f(using x)` ([AST_generic.using_tag]). *)
val is_context_arg : AST_generic.argument -> bool

(* A [PatList] / [PatConstructor] holds "map pairs" when every element is
 * one of these: a [PatKeyVal], possibly wrapped by Elixir's map-pair tag. *)
val is_map_pair_pattern : AST_generic.pattern -> bool

(* The tag of a Java switch rule (`case 1 -> s`) among the cases of its
 * branch. *)
val is_switch_rule_arrow : AST_generic.case -> bool

(* A non-empty list of map pairs ([is_map_pair_pattern]). *)
val is_map_pair_list : AST_generic.pattern list -> bool

(* The [PatKeyVal] of a map pair, without Elixir's map-pair tag. *)
val unwrap_map_pair_pattern : AST_generic.pattern -> AST_generic.pattern

(* A map pattern: its entries and brackets, tagged "MapPattern", so that an
 * empty map or a map of only `...` is not a list pattern; with [~closed],
 * tagged "ClosedMapPattern": it matches only a map with no other keys. *)
val map_pattern :
  ?closed:bool ->
  AST_generic.pattern list AST_generic.bracket -> AST_generic.pattern

val is_closed_map_pattern : AST_generic.pattern -> bool

(* The bracketed entries of a map pattern built by [map_pattern]. *)
val map_pattern_entries :
  AST_generic.pattern -> AST_generic.pattern list AST_generic.bracket option

val expr_to_pattern : AST_generic.expr -> AST_generic.pattern

(* This executes some simplifications, such as not producing
   ExprStmt (StmtExpr ...)
*)
val expr_to_stmt : AST_generic.expr -> AST_generic.stmt

(* may raise NotAnExpr *)
val pattern_to_expr : AST_generic.pattern -> AST_generic.expr

(* may raise NotAnExpr *)
val argument_to_expr : AST_generic.argument -> AST_generic.expr
val expr_to_type : AST_generic.expr -> AST_generic.type_
val expr_to_class_parent : AST_generic.expr -> AST_generic.class_parent
val expr_to_entity_name_opt : AST_generic.expr -> AST_generic.entity_name option

val entity_of_pattern:
  ?attrs:AST_generic.attribute list -> AST_generic.pattern -> AST_generic.entity

(* should avoid; used mainly during expr->condition migration for If/While/..*)
val cond_to_expr : AST_generic.condition -> AST_generic.expr

(* stmt conversions *)

val vardef_to_assign :
  AST_generic.entity * AST_generic.variable_definition -> AST_generic.expr

(* only translates an assign to a vardef if we definitely have a name on the LHS *)
val assign_to_vardef_opt :
  AST_generic.expr * AST_generic.tok * AST_generic.expr ->
  AST_generic.stmt option

val funcdef_to_lambda :
  AST_generic.entity * AST_generic.function_definition ->
  AST_generic.resolved_name option ->
  AST_generic.expr

val funcbody_to_stmt : AST_generic.function_body -> AST_generic.stmt

(* name building *)

val name_of_id : ?case_insensitive:bool -> ?hidden:bool -> AST_generic.ident -> AST_generic.name

val name_of_ids :
  ?name_top:Tok.t -> ?case_insensitive:bool -> ?hidden:bool -> AST_generic.dotted_ident -> AST_generic.name

val name_of_ids_with_opt_typeargs :
  (AST_generic.ident * AST_generic.type_arguments option) list ->
  AST_generic.name

val add_id_opt_type_args_to_name :
  AST_generic.name ->
  AST_generic.ident * AST_generic.type_arguments option ->
  AST_generic.name

val add_type_args_to_name :
  AST_generic.name -> AST_generic.type_arguments -> AST_generic.name

val add_type_args_opt_to_name :
  AST_generic.name -> AST_generic.type_arguments option -> AST_generic.name

(* takes in a suffix, and then its name *)
val add_suffix_to_name :
  AST_generic.ident -> AST_generic.name -> AST_generic.name

(* Tries to re-interpreted a DotAccess expression a.b.c as an IdQualified. *)
val name_of_dot_access : AST_generic.expr -> AST_generic.name option

val name_of_entity_name :
  AST_generic.entity_name -> AST_generic.name option

(* name conversions *)

(* You should avoid this function! *)
val dotted_ident_of_name : AST_generic.name -> AST_generic.dotted_ident

(* misc *)

val id_of_name : AST_generic.name -> AST_generic.ident * AST_generic.id_info
val name_is_global : AST_generic.resolved_name_kind -> bool

val parameter_to_catch_exn_opt :
  AST_generic.parameter -> AST_generic.catch_exn option

val ctype_of_literal : AST_generic.literal -> AST_generic.const_type
val opt_to_label_ident : AST_generic.ident option -> AST_generic.label_ident

val reorder_fields_in_class_definition :
  AST_generic.class_definition -> AST_generic.class_definition

val has_keyword_attr :
  AST_generic.keyword_attribute -> AST_generic.attribute list -> bool

val abstract_for_comparison_any : AST_generic.any -> AST_generic.any
(** Abstract away position and svalue for comparison
 * with polymorphic operators.
*)

val is_associative_operator : AST_generic.operator -> bool
(** Test whether an operator is suitable for associative-matching.  *)

val ac_matching_nf :
  AST_generic.operator ->
  AST_generic.argument list ->
  AST_generic.expr list option
(** [ac_matching_nf op args] converts the operands [args] of an
 * AC-operator [op] to a normal form (NF) better suited for AC-matching.
 * Essentially, we flatten out all [op]-operations. Note that this is not
 * a canonical form (i.e., it is not a unique representation).
 * E.g.
 *    ac_matching_nf And [a; Call(Op And, [b; c])] = Some [a; b; c]
 * The function returns [None] if [op] is not an AC-operator. It also
 * returns [None] if the operands have an unexpected shape (see code),
 * in which case we just log an error and skip AC-matching (rather
 * than crashing). *)

val undo_ac_matching_nf :
  Tok.t ->
  AST_generic.operator ->
  AST_generic.expr list ->
  AST_generic.expr option
(** [undo_ac_matching_nf tok op args_nf] folds [args_nf] using [op]
 * (in a sense, it "undoes" [ac_matching_nf]). Here [tok] is the token of
 * the operand [op] in the source file. Note that this does not remember
 * the original grouping of the operands!
 * E.g.
 *    undo_ac_matching_nf tok And [a; b; c] = Call(Op And, [Call(Op And, [a; b]); c])
 *)

(* Sets the e_range on the expression based on the left and right tokens
 * provided. No-op if either has a fake location. *)
val set_e_range : Tok.t -> Tok.t -> AST_generic.expr -> unit

(* Sets the e_range on the expression to the range defined by the given anys.
 * Noop if no location information for the anys is available (including if the
 * any list is empty). *)
val set_e_range_with_anys : AST_generic.any list -> AST_generic.expr -> unit
val ii_of_any : AST_generic.any -> Tok.t list
val info_of_any : AST_generic.any -> Tok.t

(* may raise NoTokenLocation *)
val first_info_of_any : AST_generic.any -> Tok.t
val range_of_tokens_unsafe : Tok.t list -> Tok_range.t
val range_of_tokens : Tok.t list -> Tok_range.t option
val range_of_any_opt : AST_generic.any -> (Tok.location * Tok.location) option

val nearest_any_of_pos :
  AST_generic.program ->
  int ->
  (AST_generic.any * (Tok.location * Tok.location)) option

val fix_token_locations_any :
  (Tok.location -> Tok.location) -> AST_generic.any -> AST_generic.any

val fix_token_locations_program :
  (Tok.location -> Tok.location) -> AST_generic.program -> AST_generic.program

val add_semicolon_to_last_var_def_and_convert_to_stmts :
  AST_generic.sc ->
  (AST_generic.entity * AST_generic.variable_definition) list ->
  AST_generic.stmt list

val add_semicolon_to_last_def_and_convert_to_stmts :
  AST_generic.sc -> AST_generic.definition list -> AST_generic.stmt list

val ident_of_parameter_opt : AST_generic.parameter -> AST_generic.ident option

val any_of_function_body : AST_generic.function_body -> AST_generic.any

(* The callee and arguments of a shell simple command, a call of the hidden
   function of [Command], whose first word is a literal: a call of that word
   with one argument, the list of the other words, or the word ["$@"] when
   it is the only one. In the list, a brace word is the words it expands to
   while they are among the first nine, and the brace word that crosses
   that bound is, with the words after it, one last element. *)
val call_of_shell_command :
  AST_generic.expr ->
  AST_generic.argument list ->
  (AST_generic.expr * AST_generic.argument list) option

(* The variable of a double-quoted string that is one expansion, ["$x"] or
   ["$@"], which is the value of that variable: double quotes suppress word
   splitting and globbing, and ["$@"] is the positional parameters, one word
   each. ["$*"] joins them into one word and is not one, nor is an
   expansion with an operator, as ["${v:-word}"]. *)
val variable_of_quoted_expansion :
  AST_generic.expr -> AST_generic.argument list -> AST_generic.expr option

(* The attribute of a function whose result is the output of the commands
   its body runs together with its arguments (a shell function: [$(f)]
   reads what [f] writes). Bash variables have dynamic scope: a command of
   the body can read and assign the variables of its caller, through which
   an argument can reach the output. The commands of the body read the
   standard input of the caller. *)
val command_output_attribute : Tok.t -> AST_generic.attribute

(* Whether the attributes of a function carry [command_output_attribute]. *)
val returns_command_output : AST_generic.function_definition -> bool
