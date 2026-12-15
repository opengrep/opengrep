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
   to, as 'rm'. A word with a slash is the path of a program, not one of
   them. *)
val ignores_stdin : string -> bool

(* The builtins that jump: 'break' and 'continue', which leave or resume
   an enclosing loop, and 'return' and 'exit' with at most one word after
   them, the status, which leave the function or end the shell. [jump name
   n] for the builtin [name] followed by [n] words. *)
type jump = Break | Continue | Leave

val jump : string -> int -> jump option

(* The variables that the builtin [name] with the words [words] assigns from
   its standard input: 'read' its operands, REPLY without one, or the array
   of '-a'; 'mapfile' and 'readarray' their operand or MAPFILE; none when
   '-u' reads another descriptor, or for another command. The options are
   those of bash's builtins: a letter that takes an argument takes the rest
   of the word or the next word. A variable that is not an operand gets a
   token made from the token of [name]. *)
val input_variables :
  string -> Tok.t -> AST_generic.expr list -> AST_generic.ident list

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

(* The number of words of the wrappers that start the words [words] of a
   command and run the rest as a command: 'sudo', 'env', 'command' (not
   'command -v'), 'exec', 'builtin', 'nice', 'nohup', 'time', 'timeout',
   with their options, the assignments of 'env' and the duration of
   'timeout' *)
val wrapper_length : string option list -> int

(* Whether the command [name] with the arguments [args] may write to its
   standard output: not 'printf -v', a declaration builtin with operands
   and without '-p', '-f' or '-F', 'set' with arguments other than '-o',
   'alias' of assignments, 'cd' other than 'cd -', 'shift', 'unset',
   'true', 'false', ':' *)
val writes_stdout : string -> string option list -> bool
