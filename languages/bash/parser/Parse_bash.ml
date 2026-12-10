(* Entry points of the shell parser for the parsing of targets and patterns,
   with [Lenient] strictness, and the errors they report. See README.md in
   this directory. *)

type error = Parsing_error.skipped

(* The token from the position of the error to the next blank, which is
   the shell word at that position. *)
let error_tok (src : Bash_source.t) (err : Bash_parser_state.error) : Tok.t =
  let pos =
    match err with
    | Parse_error { pos; _ }
    | Lang_error { pos; _ } ->
        pos
  in
  let len = String.length src.text in
  let start = if Bash_parser_state.pos_is_valid pos then Int.min pos len else 0 in
  let rec word_end (i : int) : int =
    if i < len && not (String_.is_space src.text.[i]) then word_end (i + 1) else i
  in
  Bash_source.tok src ~start ~end_:(word_end start)

(* LangVariant.String *)
let lang_variant_name (lang : Bash_parser_state.lang_variant) : string =
  match lang with
  | LangBash -> "bash"
  | LangPOSIX -> "posix"
  | LangMirBSDKorn -> "mksh"
  | LangBats -> "bats"
  | LangZsh -> "zsh"

(* The text of an error, as upstream's ParseError.Error and
   LangError.Error print it without the position. *)
let error_message (err : Bash_parser_state.error) : string =
  match err with
  | Parse_error { text; _ } -> text
  | Lang_error { feature; langs; _ } ->
      let verb =
        if String.ends_with ~suffix:"s" feature then " are a " else " is a "
      in
      feature ^ verb
      ^ String.concat "/" (List.map lang_variant_name langs)
      ^ " feature; tried parsing as bash"

let parse_source (input_kind : AST_bash.input_kind) (src : Bash_source.t) :
    AST_bash.file * error list =
  let parsed = Bash_parser.parse ~strictness:Lenient ~input_kind src in
  let errors =
    List.map
      (fun (err : Bash_parser_state.error) : error ->
        {
          loc = Tok.unsafe_loc_of_tok (error_tok src err);
          message = Some (error_message err);
        })
      parsed.errors
  in
  (parsed.file, errors)

let parse (file : Fpath.t) : Bash_source.t * AST_bash.file * error list =
  let src = Bash_source.of_string ~file (UFile.read_file file) in
  let program, errors = parse_source Program src in
  (src, program, errors)

let parse_pattern (str : string) : Bash_source.t * AST_bash.file =
  let src = Bash_source.of_string ~file:(Fpath.v "<pattern>") str in
  match parse_source Pattern src with
  | pattern, [] -> (src, pattern)
  | _, err :: _ -> raise (Parsing_error.Syntax_error (Tok.tok_of_loc err.loc))
