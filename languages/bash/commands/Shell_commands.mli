(* Facts about the commands and the redirections of the POSIX shells and
   of bash, which the shell front ends, the lowering to IL and the matcher
   read *)

(* What a shell redirection of key [key], its descriptor and operator, as
   "0<" or "<<<", makes the standard input of its command: the value of its
   here-string or here-document, a file, as '<f', or another descriptor, as
   '<&3'; None for a redirection of another descriptor *)
type input = Input_value | Input_file | Input_descriptor

val input_of_redirection : string -> input option

(* What a shell redirection of key [key] makes the standard output of its
   command: a file, as '>f', '1>>f' and '&>f', or another descriptor, as
   '>&2'; None for a redirection of another descriptor *)
type output = Output_file | Output_descriptor

val output_of_redirection : string -> output option

(* The commands that do not read their standard input: the bash builtins
   that neither read it, nor a file, nor run another command, as 'echo',
   'exec' and 'command' when they run no command, and the POSIX utilities
   whose STDIN section is "Not used", or which read it only for the answer
   to a prompt, and which read no file that an operand or an option refers
   to, as 'rm'; each also by its path in '/bin', '/usr/bin', '/sbin' or
   '/usr/sbin', as '/bin/rm' or '/bin/echo', but 'exec' and 'command' only
   without a path. Another path is that of a program of its own. *)
val ignores_stdin : string -> bool

(* The builtins that jump: 'break' and 'continue', which leave or resume
   an enclosing loop, 'return', which leaves the function or the sourced
   script, and 'exit', which ends the shell, the last two with at most one
   word after them, the status. [jump name n] for the builtin [name]
   followed by [n] words. *)
type jump = Break | Continue | Return | Exit

val jump : string -> int -> jump option

(* The level of 'break' or 'continue' with the word [word] after it, which
   bash reads as [number_argument] does: the number of loops that it leaves
   or resumes, a number below 1,
   after which it leaves all the loops, or a word that is not a number,
   after which the shell exits *)
type loop_level = Loops of int | Out_of_range | Not_a_number

(* The number that the word [word] after one of these builtins is: a
   decimal number of 64 bits, with an optional sign and white space around
   it *)
val number_argument : string -> int option

val loop_level : string -> loop_level

(* The arguments among the words [words] after 'break', 'continue',
   'return' or 'exit', by the text of the words after quote removal: the
   words after '--' when it is the first word, and None when the first word
   is '--help', with which the builtin prints its usage and, outside POSIX
   mode, does nothing else *)
val jump_arguments : AST_generic.expr list -> AST_generic.expr list option

(* The variables that the builtin [name] with the words [words] assigns from
   its standard input: 'read' its operands, REPLY without one, or the array
   of '-a'; 'mapfile' and 'readarray' their operand or MAPFILE; none when
   '-u' reads another descriptor, or for another command. The options are
   those of bash's builtins: a letter that takes an argument takes the rest
   of the word or the next word. A variable that is not an operand gets a
   token made from the token of [name]. *)
val input_variables :
  string -> Tok.t -> AST_generic.expr list -> AST_generic.ident list

(* The variables that the builtin [name] with the words [words] after it,
   whose text [literal] returns, assigns from its input, as
   [input_variables] reads them: the words among its operands, or one
   variable; and whether the input is the standard input, not the
   descriptor of '-u' *)
type 'w input_assigned = Operands of 'w list | Variable of string

type 'w input_assignment = {
  assigned : 'w input_assigned;
  standard_input : bool;
}

val input_assignments :
  string -> ('w -> string option) -> 'w list -> 'w input_assignment option

(* Whether a program, by its path, is a POSIX shell, which the bash parser
   reads: sh, bash, dash, ash, ksh, mksh *)
val is_interpreter : string -> bool

(* The words of a command below are given as their texts when they are
   literals, None otherwise *)

(* Whether a POSIX shell run with the arguments [args] reads its script
   from its standard input: without '-c' and without an operand, which
   would be a script file, unless '-s' makes the operands the positional
   parameters. The options are bash's: '-eo pipefail', '--rcfile f'; '-'
   ends them. *)
val reads_script_from_stdin : string option list -> bool

(* A word of a command as the wrappers read it: a literal, a word that is
   not a literal and whose leading literal text has '=' in it, as an
   assignment NAME=VALUE or an option '--user=$x', or another word *)
type word =
  | Literal of string
  | Assignment
  | Other

(* The word [w] of the generic AST as the wrappers read it: env and sudo
   read a word whose leading literal text has '=' in it as an assignment *)
val of_expr : AST_generic.expr -> word

(* The text of the word [w] when it is a literal *)
val literal : word -> string option

(* The variable that the text [text] of an assignment NAME=VALUE assigns,
   or of the start of one *)
val assignment_name : string -> string option

(* The number of words of the wrappers that start the words [words] of a
   command and run the rest as a command: 'sudo', 'env', 'command' (not
   'command -v'), 'exec', 'builtin', 'nice', 'nohup', 'time', 'timeout',
   with their options, the assignments of 'env' and 'sudo' and the duration
   of 'timeout' *)
val wrapper_length : word list -> int

(* The indices in [words] of the assignments NAME=VALUE of the wrappers that
   start [words], as 'env A=1' and 'sudo A=1' *)
val wrapper_assignments : word list -> int list

(* The variables that the wrappers that start the words [words] of a
   command remove from the environment of the rest: those of 'env -u';
   None when 'env -i' or 'exec -c' empties it *)
val removed_variables : word list -> string list option

(* Whether the command [name] with the arguments [args] may write to its
   standard output: not 'printf -v', 'export' and 'readonly' with operands,
   'declare', 'typeset' and 'local' with operands and without '-p', '+p',
   '-f' or '-F', 'set' with arguments other than '-o',
   'alias' of assignments, 'cd' other than 'cd -', 'shift', 'unset',
   'true', 'false', ':' *)
val writes_stdout : string -> string option list -> bool
