(* Entry points of the shell parser for the parsing of targets and patterns,
   with [Lenient] strictness, and the errors they report. See README.md in
   this directory. *)

type error = Parsing_error.skipped

module Int_map = Map.Make (Int)

(* The offset of the error in the text. *)
let error_start (src : Bash_source.t) (err : Bash_parser_state.error) : int =
  let pos =
    match err with
    | Parse_error { pos; _ }
    | Lang_error { pos; _ } ->
        pos
  in
  if Bash_parser_state.pos_is_valid pos then
    Int.min pos (String.length src.text)
  else 0

(* The end of the token of the error at each offset of [starts]: the next
   blank, which ends the shell word at that offset, or the start of the next
   error in the same word. The tokens of the errors do not overlap, so that
   their texts are together at most the text. *)
let token_ends (text : string) (starts : int list) : int Int_map.t =
  let rec word_end (i : int) (bound : int) : int =
    if i < bound && not (String_.is_space text.[i]) then word_end (i + 1) bound
    else i
  in
  let rec ends (acc : int Int_map.t) (starts : int list) : int Int_map.t =
    match starts with
    | [] -> acc
    | [ start ] -> Int_map.add start (word_end start (String.length text)) acc
    | start :: (next :: _ as rest) ->
        ends (Int_map.add start (word_end start next) acc) rest
  in
  ends Int_map.empty (List.sort_uniq Int.compare starts)

(* LangVariant.String *)
let lang_variant_name (lang : Bash_parser_state.lang_variant) : string =
  match lang with
  | LangBash -> "bash"
  | LangPOSIX -> "posix"
  | LangMirBSDKorn -> "mksh"
  | LangBats -> "bats"
  | LangZsh -> "zsh"

(* The text of an error: as upstream's ParseError.Error prints it without
   the position, and for a LangError, the feature and the shells that have
   it. *)
let error_message (err : Bash_parser_state.error) : string =
  match err with
  | Parse_error { text; _ } -> text
  | Lang_error { feature; langs; _ } ->
      let verb =
        if String.ends_with ~suffix:"s" feature then " are a " else " is a "
      in
      feature ^ verb
      ^ String.concat "/" (List.map lang_variant_name langs)
      ^ " feature, which bash does not have"

let parse_source (input_kind : AST_bash.input_kind) (src : Bash_source.t) :
    AST_bash.file * error list =
  let parsed = Bash_parser.parse ~strictness:Lenient ~input_kind src in
  let starts = List.map (error_start src) parsed.errors in
  let ends = token_ends src.text starts in
  let errors =
    List.map2
      (fun (err : Bash_parser_state.error) (start : int) : error ->
        {
          loc =
            Tok.unsafe_loc_of_tok
              (Bash_source.tok src ~start ~end_:(Int_map.find start ends));
          message = Some (error_message err);
        })
      parsed.errors starts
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
