(* Entry points of the Dockerfile parser for targets and patterns, with
   [Lenient] strictness. See README.md in this directory. *)

module Tree = Dockerfile_tree
module Source = Dockerfile_source

type error = Parsing_error.skipped

let parser_error (src : Source.t) (e : Tree.error) : error =
  {
    loc = Tok.unsafe_loc_of_tok (Source.token src e.range);
    message = Some (Tree.message_of_error_kind e.kind);
  }

let by_position (errors : error list) : error list =
  List.stable_sort
    (fun (a : error) (b : error) ->
      Int.compare a.loc.pos.bytepos b.loc.pos.bytepos)
    errors

(* The program of [text], and the errors of the parser, of the
   instructions left out and of the shell programs, in the order of the
   input. *)
let parse_source (input_kind : AST_bash.input_kind) (src : Source.t) :
    AST_dockerfile.program * error list =
  let result =
    Dockerfile_parser.parse ~strictness:Lenient ~input_kind src.text
  in
  let program, skipped = Dockerfile_to_ast.program src ~input_kind result in
  let shell_errors =
    List.concat_map Dockerfile_shell.instruction_shell_errors program
  in
  ( program,
    by_position
      (List.map (parser_error src) result.errors @ skipped @ shell_errors) )

let parse (file : Fpath.t) : AST_dockerfile.program * error list =
  parse_source Program (Source.make ~file (UFile.read_file file))

let pattern_file = Fpath.v "<pattern>"

(* A pattern parses completely: an error raises [Parsing_error.Syntax_error]
   with the token at the position of the first error. *)
let parse_pattern (str : string) : AST_dockerfile.program =
  match parse_source Pattern (Source.make ~file:pattern_file str) with
  | program, [] -> program
  | _, err :: _ -> raise (Parsing_error.Syntax_error (Tok.tok_of_loc err.loc))

(* The input can be a sequence of dockerfile instructions or a bash
   snippet. *)
let parse_docker_or_bash_pattern (str : string) : AST_generic.any =
  match parse_pattern str with
  | program -> Dockerfile_to_generic.any program
  | exception (Parsing_error.Syntax_error _ as dockerfile_error) -> (
      let src = Bash_source.of_string ~file:pattern_file str in
      match Dockerfile_shell.parse_shell_pattern src with
      | Some program -> Bash_to_generic.any src program
      | None -> raise dockerfile_error)
