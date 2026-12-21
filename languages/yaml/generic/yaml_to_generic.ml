(* Emma Jin
 *
 * Copyright (C) 2021 Semgrep Inc.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)
module Y = Yaml
module S = Yaml.Stream
module E = Yaml.Stream.Event
module M = Yaml.Stream.Mark
module G = AST_generic

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* YAML "AST" to AST_generic.
 *
 * The tree-sitter grammar for YAML is somewhat complicated,
 * since YAML is whitespace sensitive. Instead, we use the OCaml Yaml module,
 * which we also use to parse YAML for semgrep. To get positions, we use the
 * low-level Stream API, which we parse into our generic AST
 *
 * Before we parse a YAML file, we first need to replace ellipses with valid
 * YAML. All ellipses are replaced with
                 __sgrep_ellipses__ : __sgrep_ellipses__
 * This means - ... becomes - __sgrep_ellipses__ : __sgrep_ellipses__, which
 * is a little awkward, since this looks like a dictionary. However, we will
 * recognize this as a single ellipsis in parse
 *
 * It is unfortunately impossible to simply replace every ellipsis with that
 * because we need to add dashes to match other list items
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

type anchored_node = { node : G.expr * E.pos; expanded_size : int }

type yaml_input_kind = Target_file | Rule_file | Pattern

(* right now we just pass down the filename in the environment, but
 * we could need to pass more information later.
 *)
type env = {
  (* when we parse a pattern, the filename is fake ("<pattern_file>") *)
  file : Fpath.t;
  (* This is the literal text of the program.
     We will use this to help us find the proper content of a metavariable
     matching a "folded" or "literal" style string.
     Essentially, a string using "|" or ">".
  *)
  text : string;
  bytepos_to_pos : int -> int * int;
  input : string;
  source_byte : int -> int;
  restore_anchor : int -> E.t -> E.t;
  mutable cursor : int * int;
  (* From yaml.mli: "[parser] tracks the state of generating {!Event.t}
   * values" *)
  parser : S.parser;
  anchors : (string, anchored_node) Hashtbl.t;
  mutable last_event : (E.t * E.pos) option;
  input_kind : yaml_input_kind;
  (* An alias refers only to an anchor defined before it, so the expanded
   * size of its anchored node is known when the alias is read. *)
  mutable unexpanded_size : int;
  mutable expanded_size : int;
}

(*****************************************************************************)
(* Helper functions *)
(*****************************************************************************)

let sgrep_ellipses_inline = "__sgrep_ellipses__"
let sgrep_ellipses = "__sgrep_ellipses__: __sgrep_ellipses__"

let p_token = function
  | E.Stream_start _ -> "stream start"
  | E.Stream_end -> "stream end"
  | E.Document_start _ -> "document start"
  | E.Document_end _ -> "document end"
  | E.Sequence_start _ -> "sequence start"
  | E.Sequence_end -> "sequence end"
  | E.Mapping_start _ -> "mapping start"
  | E.Mapping_end -> "mapping end"
  | E.Alias _ -> "alias"
  | E.Scalar { value; _ } -> "scalar " ^ value
  | E.Nothing -> "nothing"

let _pos_str
    {
      E.start_mark = { M.index = s_index; M.line = s_line; M.column = s_column };
      E.end_mark = { M.index = e_index; M.line = e_line; M.column = e_column };
    } =
  Printf.sprintf "index: %d line: %d col %d -> index: %d line: %d col %d"
    s_index (s_line + 1) s_column e_index (e_line + 1) e_column

let tok (index : int) (str : string) (env : env) =
  let line, column = env.bytepos_to_pos index in
  let pos = Pos.make env.file ~line ~column index in
  Tok.OriginTok { str; pos }

let mk_tok ?(style : Y.scalar_style = `Plain) (pos : E.pos) (str : string)
    (env : env) =
  let index = pos.start_mark.index in
  let source (start : int) =
    tok start (String.sub env.text start (pos.end_mark.index - start)) env
  in
  match style with
  | `Literal
  | `Folded ->
      (* Skip the | or > indicator and any chomping indicator. *)
      let next = index + 1 in
      if
        next < String.length env.text
        && (Char.equal env.text.[next] '+' || Char.equal env.text.[next] '-')
      then source (next + 1)
      else source next
  | `Double_quoted
  | `Single_quoted ->
      source index
  | `Plain
  | `Any ->
      tok index str env

let mk_bracket ((start_pos, end_pos) : E.pos * E.pos) (v : G.expr list)
    (env : env) =
  (* libyaml reports an exclusive end for a mapping or sequence. The
     generic AST expects the closing token at the last included byte. *)
  let first = start_pos.start_mark.index in
  let last = end_pos.end_mark.index - 1 in
  (tok first "(" env, v, tok last ")" env)

let mk_id str pos env = G.Id ((str, mk_tok pos "" env), G.empty_id_info ())
let fb = Tok.unsafe_fake_bracket

(*****************************************************************************)
(* Error management *)
(*****************************************************************************)

exception ImpossibleDots
exception UnreachableList

let error str v pos env =
  let t = mk_tok pos (p_token v) env in
  raise (Parsing_error.Other_error (str, t))

let get_res (file : Fpath.t) = function
  | Result.Error (`Msg str) ->
      let loc = Tok.first_loc_of_file file in
      let tok = Tok.tok_of_loc loc in
      raise (Parsing_error.Other_error (str, tok))
  | Result.Ok v -> v

let check_expanded_size ~(max_expansion_ratio : int)
    ~(max_expansion_difference : int) (env : env) : unit =
  if
    env.expanded_size > max_expansion_ratio * env.unexpanded_size
    || env.expanded_size - env.unexpanded_size > max_expansion_difference
  then
    raise
      (Parsing_error.Other_error
         ( Printf.sprintf
             "the expansion of the YAML aliases is too large: the expanded \
              size may be at most %d times the size and may exceed it by at \
              most %d"
             max_expansion_ratio max_expansion_difference,
           Tok.tok_of_loc (Tok.first_loc_of_file env.file) ))

(* libyaml consumes an initial BOM without advancing its character index. *)
let first_byte (input : string) =
  if String.length input > 0 then
    let first = String.get_utf_8_uchar input 0 in
    if Uchar.equal (Uchar.utf_decode_uchar first) Uchar.bom then
      Uchar.utf_decode_length first
    else 0
  else 0

(* Translate marks as libyaml emits them, before the parser reuses earlier
   events to close containers. This avoids a table of offsets proportional
   to the input size. Only the index is used to locate tokens. *)
let byte_mark (env : env) ~(exclusive : bool) (mark : M.t) =
  let rec advance (character : int) (byte : int) =
    if character >= mark.index || byte >= String.length env.input then byte
    else
      let width =
        if Char.code env.input.[byte] < 128 then 1
        else Uchar.utf_decode_length (String.get_utf_8_uchar env.input byte)
      in
      advance (character + 1) (byte + width)
  in
  let character, byte = env.cursor in
  let index =
    if character <= mark.index then advance character byte
    else advance 0 (first_byte env.input)
  in
  env.cursor <- (mark.index, index);
  (* At a skipped BOM a nonempty token ends before the BOM, whereas
     the next token starts after it. *)
  let index =
    if exclusive && index > 0 then env.source_byte (index - 1) + 1
    else env.source_byte index
  in
  if Int.equal index mark.index then mark else { mark with index }

let do_parse (env : env) =
  match S.do_parse env.parser with
  (* like get_res, but with better error location *)
  | Result.Error (`Msg str) ->
      let prefix, tok =
        match env.last_event with
        | None ->
            let loc = Tok.first_loc_of_file env.file in
            ("(incorrect error location) ", Tok.tok_of_loc loc)
        | Some (v, pos) ->
            ( "(approximate error location; error nearby after) ",
              mk_tok pos (p_token v) env )
      in
      raise (Parsing_error.Other_error (prefix ^ str, tok))
  | Result.Ok (ev, pos) ->
      let start_mark = byte_mark env ~exclusive:false pos.start_mark in
      let ev = env.restore_anchor start_mark.index ev in
      let exclusive = pos.end_mark.index > pos.start_mark.index in
      let end_mark = byte_mark env ~exclusive pos.end_mark in
      let pos = { E.start_mark; end_mark } in
      env.last_event <- Some (ev, pos);
      (ev, pos)

(*****************************************************************************)
(* Parser functions *)
(*****************************************************************************)

(* A saturated expanded size exceeds the ratio bound of check_expanded_size
 * whenever the unexpanded size is below max_int / max_expansion_ratio. *)
let add_to_expanded_size (env : env) (size : int) : unit =
  env.expanded_size <-
    (if env.expanded_size > Int.max_int - size then Int.max_int
     else env.expanded_size + size)

let tag_size (tag : string option) : int =
  match tag with
  | None -> 0
  | Some tag -> String.length tag

let scalar_size (tag : string option) (value : string) : int =
  Int.max 1 (String.length value) + tag_size tag

let collection_size (tag : string option) : int = 1 + tag_size tag

let count_node (env : env) (size : int) : unit =
  env.unexpanded_size <- env.unexpanded_size + size;
  add_to_expanded_size env size

(* [expanded_size_before] is [env.expanded_size] before the node's children
 * were read. *)
let make_node f anchor ~(size : int) (expanded_size_before : int) args env =
  let node_expr = f args env in
  count_node env size;
  (match anchor with
  | Some anchor ->
      Hashtbl.add env.anchors anchor
        {
          node = node_expr;
          expanded_size = env.expanded_size - expanded_size_before;
        }
  | None -> ());
  node_expr

let make_alias anchor pos env =
  let t = mk_tok pos anchor env in
  match Hashtbl.find env.anchors anchor with
  | { node = expr, _p; expanded_size } -> (
      env.unexpanded_size <- env.unexpanded_size + 1;
      add_to_expanded_size env expanded_size;
      match env.input_kind with
      | Rule_file -> (expr, pos)
      | Target_file
      | Pattern ->
          (G.e (G.Alias ((anchor, t), expr)), pos))
  | exception Not_found -> error "Unrecognized alias" (E.Alias { anchor }) pos env

(*
   A tag is a sort of type annotation e.g. '!number 42' tags the value
   '42' with the tag 'number'.
*)
let apply_optional_tag (tag : string option) (tag_pos : E.pos) (e : G.expr) env
    : G.expr =
  match tag with
  | None -> e
  | Some tag_str ->
      let tag_name =
        if String.starts_with "!" tag_str then
          (* "!foo" -> "foo", "!$X" -> "$X"
             Removing the exclamation mark is necessary for the metavariable
             to be identified during matching. *)
          String_.safe_sub tag_str 1 (String.length tag_str - 1)
        else (* invalid but safer than an exception *)
          tag_str
      in
      let tok = mk_tok tag_pos tag_str env in
      let type_ = G.ty_builtin (tag_name, tok) in
      Cast (type_, tok, e) |> G.e

(* Scalars must first be checked for sgrep patterns *)
(* Then, they may need to be converted from a string to a value *)
let scalar (tag, pos, value, (style : Y.scalar_style)) env : G.expr * E.pos =
  (* If it's a target, then we don't want to parse it like a metavariable,
     or else matching will mess up when it attempts to match a pattern
     metavariable to target YAML code which looks like a metavariable
     (but ought to be interpreted as a string)
  *)
  let quoted =
    match style with
    | `Double_quoted
    | `Single_quoted ->
        true
    | `Folded
    | `Literal
    | `Plain
    | `Any ->
        false
  in
  let is_pattern =
    match env.input_kind with
    | Pattern -> true
    | Target_file
    | Rule_file ->
        false
  in
  let expr =
    if AST_generic.is_metavar_name value && is_pattern && not quoted then
      G.N (mk_id value pos env) |> G.e
    else
      let token = mk_tok ~style pos value env in
      (if quoted then G.L (G.String (fb (value, token)))
       else
         match value with
         | "__sgrep_ellipses__" -> G.Ellipsis (Tok.fake_tok token "...")
         (* TODO: emma: I will put "" back to Null and have either a warning or
          * an error when we try to parse a string and get Null in another PR.
          *)
         | "null"
         | "NULL"
         | "Null"
         | "~" ->
             G.L (G.Null token)
         | "y"
         | "Y"
         | "yes"
         | "Yes"
         | "YES"
         | "true"
         | "True"
         | "TRUE"
         | "on"
         | "On"
         | "ON" ->
             G.L (G.Bool (true, token))
         | "n"
         | "N"
         | "no"
         | "No"
         | "NO"
         | "false"
         | "False"
         | "FALSE"
         | "off"
         | "Off"
         | "OFF" ->
             G.L (G.Bool (false, token))
         | "-.inf" -> G.L (G.Float (Some neg_infinity, token))
         | ".inf" -> G.L (G.Float (Some neg_infinity, token))
         | ".nan"
         | ".NaN"
         | ".NAN" ->
             G.L (G.Float (Some nan, token))
         | _ -> (
             try G.L (G.Float (Some (float_of_string value), token)) with
             | _ -> G.L (G.String (fb (value, token)))))
      |> G.e
  in
  let expr = apply_optional_tag tag pos expr env in
  (expr, pos)

(* Sequences are arrays in the generic AST *)
let sequence (tag, start_pos, (es, end_pos)) env =
  let expr =
    G.Container (G.Array, mk_bracket (start_pos, end_pos) es env) |> G.e
  in
  let expr = apply_optional_tag tag start_pos expr env in
  (expr, end_pos)

(* Mappings are dictionaries in the generic AST *)
let mappings (tag, start_pos, (es, end_pos)) env =
  let expr =
    match es with
    | [ { G.e = G.Ellipsis e; _ } ] -> G.Ellipsis e |> G.e
    | _ -> G.Container (G.Dict, mk_bracket (start_pos, end_pos) es env) |> G.e
  in
  let expr = apply_optional_tag tag start_pos expr env in
  (expr, end_pos)

let make_mapping (pos1, pos2) ((key, value) : G.expr * G.expr) env =
  match (key.G.e, value.G.e) with
  | G.Ellipsis _, G.Ellipsis _ ->
      let tok = mk_tok pos1 "..." env in
      (G.Ellipsis (Tok.fake_tok tok "...") |> G.e, pos2)
  (* less: use G.keyval? *)
  | _ ->
      ( G.Container (G.Tuple, mk_bracket (pos1, pos2) [ key; value ] env) |> G.e,
        pos2 )

let make_doc start_pos (doc, end_pos) env : G.expr list =
  match doc with
  | [] -> []
  | [ x ] -> [ x ]
  | xs ->
      [ G.Container (G.Array, mk_bracket (start_pos, end_pos) xs env) |> G.e ]

let parse (env : env) : G.expr list =
  (* Parse states *)
  let rec read_stream () : G.expr list =
    match do_parse env with
    | E.Stream_start _, pos -> make_doc pos (read_documents []) env
    | v, pos -> error "Expected start of string, got" v pos env
  and read_documents acc : G.expr list * E.pos =
    match do_parse env with
    | E.Document_start _, _pos ->
        Hashtbl.clear env.anchors;
        let docs, _ = read_document () in
        let rest, end_pos = read_documents acc in
        (docs :: rest, end_pos)
    | E.Stream_end, pos -> (acc, pos)
    | v, pos ->
        error "Expected start of document or end of stream, got" v pos env
  and read_document () : G.expr * E.pos =
    let node_ast, _ = read_node () in
    match do_parse env with
    | E.Document_end _, pos -> (node_ast, pos)
    | v, pos -> error "Expected end of document, got" v pos env
  and read_node ?node_val:(res = None) () : G.expr * E.pos =
    let res =
      match res with
      | None -> do_parse env
      | Some r -> r
    in
    match res with
    | E.Alias { anchor }, pos -> make_alias anchor pos env
    | E.Scalar { anchor; tag; value; style; _ }, pos ->
        make_node scalar anchor ~size:(scalar_size tag value) env.expanded_size
          (tag, pos, value, style) env
    | E.Sequence_start { anchor; tag; _ }, pos ->
        let expanded_size_before = env.expanded_size in
        let items = read_sequence [] in
        make_node sequence anchor ~size:(collection_size tag)
          expanded_size_before (tag, pos, items) env
    | E.Mapping_start { anchor; tag; _ }, pos ->
        let expanded_size_before = env.expanded_size in
        let entries = read_mappings [] in
        make_node mappings anchor ~size:(collection_size tag)
          expanded_size_before (tag, pos, entries) env
    | v, pos ->
        error "Expected a valid YAML element or end of sequence, got" v pos env
  and read_sequence acc : G.expr list * E.pos =
    (* Capture the mutable `last_event` field prior to parsing, as the *)
    (* `Sequence_end` event needs to make use of it. *)
    let last_ev = env.last_event in
    match do_parse env with
    | E.Sequence_end, pos ->
        (* The `Sequence_end` event position is inaccurate: it specifies the *)
        (* position immediately prior to the next token. This causes comments *)
        (* and the leading whitespace of the next yaml element to be chomped on *)
        (* autofix. *)
        let pos' = Option.fold ~none:pos ~some:(fun (_, pos) -> pos) last_ev in
        (* Important: we mess with the pos, we need to propagate it for consumers *)
        (* of env.last_ev. *)
        env.last_event <- Some (E.Sequence_end, pos');
        (acc, pos')
    | v, pos ->
        let seq = fst (read_node ~node_val:(Some (v, pos)) ()) in
        let rest, end_pos = read_sequence acc in
        (seq :: rest, end_pos)
  and read_mappings acc : G.expr list * E.pos =
    (* Capture the mutable `last_event` field prior to parsing, as the *)
    (* `Mapping_end` event needs to make use of it. *)
    let last_ev = env.last_event in
    match do_parse env with
    | E.Mapping_end, pos ->
        (* The `Mapping_end` event position is inaccurate: it specifies the *)
        (* position immediately prior to the next token. This causes comments *)
        (* and the leading whitespace of the next yaml element to be chomped on *)
        (* autofix. *)
        let pos' = Option.fold ~none:pos ~some:(fun (_, pos) -> pos) last_ev in
        (* Important: we mess with the pos, we need to propagate it for consumers *)
        (* of env.last_ev. *)
        env.last_event <- Some (E.Mapping_end, pos');
        (acc, pos')
    | v, pos ->
        let map = read_mapping (v, pos) in
        let rest, end_pos = read_mappings acc in
        (map :: rest, end_pos)
  and read_mapping first_node : G.expr =
    let key, pos1 =
      match first_node with
      | E.Scalar { anchor; tag; value; style; _ }, pos ->
          make_node scalar anchor ~size:(scalar_size tag value)
            env.expanded_size (tag, pos, value, style) env
      | E.Mapping_start { tag; _ }, start_pos ->
          let _mappings, end_pos = read_mappings [] in
          count_node env (collection_size tag);
          ( G.OtherExpr
              ( ("Mapping", mk_tok start_pos "" env),
                [ G.Str (fb ("", mk_tok end_pos "" env)) ] )
            |> G.e,
            end_pos )
      | E.Alias { anchor }, pos -> make_alias anchor pos env
      | v, pos -> error "Expected a valid scalar, got" v pos env
    in
    let value, pos2 = read_node () in
    let value, _ = make_mapping (pos1, pos2) (key, value) env in
    value
  in
  read_stream ()

let make_pattern_expr e =
  match e with
  (* If the user creates a pattern with a single field, assume they just want *
   * to match the field, not the whole enclosing container *)
  | [ { G.e = G.Container (G.Dict, (_lp, [ x ], _rp)); _ } ] -> G.E x
  | [ { G.e = G.Container (G.Array, (_lp, [ x ], _rp)); _ } ] -> G.E x
  | [ x ] -> G.E x
  | _ -> raise UnreachableList

(*****************************************************************************)
(* Preprocess the file to replace ellipses with a standin value *)
(*****************************************************************************)

let substring str first last = String.sub str first (last - first)

(* Match ellipses to previous line with same indentation *)
let last_same_whitespace whitespace context =
  let target_len = String.length whitespace in
  let rec find_last_whitespace context =
    match context with
    | [] -> None
    | (ws_len, ws) :: xs ->
        if ws_len = target_len then Some ws else find_last_whitespace xs
  in
  find_last_whitespace context

(* Used for '- ...' when the '...' is being replaced by     *
 * '- __sgrep_ellipses__' and we want to keep both dashes.  *
 * We expect that |e_sp| <= |w_sp| because we match ' ...'  *
 * with ' - foo', but in that case would take ' ' as e_sp   *
   ' and ' - ' as w_sp *)
let union_whitespace e_sp w_sp =
  let esp_len = String.length e_sp in
  let check_esp i c =
    if i < esp_len then
      match e_sp.[i] with
      | ' ' -> c
      | c1 -> c1
    else c
  in
  String.mapi check_esp w_sp

(* Ellipses will not be immediately replaced in the case of  *
   * ...                                                      *
   * - foo                                                    *
   * so when '- foo' has been read we check for whether there *
   * is an ellipsis that can now be resolved *)
let convert_leftover_ellipses (prev_space_len, prev_space) ~is_line ellipses =
  let rec convert_ellipses ellipses =
    match ellipses with
    | [] -> ([], ellipses)
    | (ellipses_space_len, ellipses_space) :: rest ->
        let converted_ellipses, _ = convert_ellipses rest in
        (* Don't convert when you see *
         *    ...                     *
         *    ... *)
        if is_line && ellipses_space_len = prev_space_len then
          ( (union_whitespace ellipses_space prev_space ^ sgrep_ellipses)
            :: converted_ellipses,
            rest )
          (* Do convert when you see *
           *    ...                     *
           *  ... *)
        else if ellipses_space_len > prev_space_len then
          ((ellipses_space ^ sgrep_ellipses) :: converted_ellipses, rest)
        else ([], ellipses)
  in
  convert_ellipses ellipses

(* Given "  - foo", return 2, "  - ", so that if you have    *
 *   ...                                                     *
 *   - foo                                                   *
 * This converts to                                          *
 *   - __sgrep_ellipses__                                    *
 *   - foo                                                   *
 * recognizing the ... as aligned with - foo but using its - *)
let split_whitespace line =
  let line_len = String.length line in
  let rec read_string i =
    if i = line_len then (line, "")
    else
      match line.[i] with
      | ' '
      | '\t'
      | '-' ->
          read_string (i + 1)
      | _ -> (substring line 0 i, substring line i line_len)
  in
  let whitespace, line = read_string 0 in
  if String.contains whitespace '-' then
    (String.index whitespace '-', whitespace, line)
  else (String.length whitespace, whitespace, line)

(* Split a line by the ellipses *)
let split_on_ellipses line =
  let rec split line i ellipses_start num_dots =
    let line_length = String.length line in
    if i = line_length then [ line ]
    else
      match line.[i] with
      | '.' -> (
          match num_dots with
          | 0 -> split line (i + 1) i 1
          | 1 -> split line (i + 1) ellipses_start 2
          | 2 ->
              substring line 0 ellipses_start
              :: split (substring line (i + 1) line_length) 0 0 0
          | _ -> raise ImpossibleDots)
      | _ -> split line (i + 1) 0 0
  in
  let pieces = split line 0 0 0 in
  pieces

(* Pop child lines when the pattern exits *)
let rec exit_context whitespace_len context =
  match context with
  | [] -> []
  | (prev_len, _) :: rest ->
      if prev_len > whitespace_len then exit_context whitespace_len rest
      else context

(***** Preprocess the yaml *****)

let preprocess_yaml str =
  let lines = String.split_on_char '\n' str in
  (* Main processing function *)
  let rec process_lines lines context ellipses =
    match lines with
    | [] -> []
    | line :: rest ->
        let hyphen_loc, ws, str = split_whitespace line in
        let context', line', ellipses' =
          match String.trim str with
          | "..." -> (
              let ws_len = String.length ws in
              let conv, ellipses' =
                convert_leftover_ellipses (ws_len, ws) ~is_line:false ellipses
              in
              match last_same_whitespace ws context with
              | Some ws -> (context, conv @ [ ws ^ sgrep_ellipses ], ellipses')
              | None -> (context, conv, (ws_len, ws) :: ellipses'))
          | _ ->
              let conv, ellipses' =
                convert_leftover_ellipses (hyphen_loc, ws) ~is_line:true
                  ellipses
              in
              ( (hyphen_loc, ws) :: exit_context hyphen_loc context,
                conv
                @ [
                    String.concat sgrep_ellipses_inline (split_on_ellipses line);
                  ],
                ellipses' )
        in
        line' @ process_lines rest context' ellipses'
  in
  String.concat "\n" (process_lines lines [] [])

(* libyaml rejects malformed UTF-8 and C1 controls, and treats NEL, LS and
   PS as line breaks even in comments. Keep the old one-byte substitution
   only for these inputs. Rule files still go to libyaml unchanged. *)
let needs_mask (dec : Uchar.utf_decode) =
  let code = Uchar.to_int (Uchar.utf_decode_uchar dec) in
  (not (Uchar.utf_decode_is_valid dec))
  || (code >= 0x80 && code <= 0x9f)
  || Int.equal code 0x2028 || Int.equal code 0x2029 || Int.equal code 0xfffe
  || Int.equal code 0xffff

let mask_byte (c : char) = Char.chr ((Char.code c mod 95) + 32)

let parser_input (str : string) =
  if String.for_all (fun (c : char) -> Char.code c < 128) str then str
  else
    let mask (copy : bytes Lazy.t) (i : int) (dec : Uchar.utf_decode) =
      if needs_mask dec then
        for j = i to i + Uchar.utf_decode_length dec - 1 do
          Bytes.set (Lazy.force copy) j (mask_byte str.[j])
        done;
      copy
    in
    let copy = Utf8.fold mask (lazy (Bytes.of_string str)) str in
    if Lazy.is_val copy then Bytes.unsafe_to_string (Lazy.force copy) else str

let utf8_bom = "\u{feff}"

let ascii_view (input : string) =
  let bom = first_byte input in
  String.mapi
    (fun (i : int) (c : char) ->
      if i < bom || Char.code c < 128 then c else 'x')
    input

(* A scalar event includes its optional tag and anchor, separated by
   whitespace and possibly comments, before the scalar itself. *)
let property_prefix (indicators : string) (count : int) =
  let suffix = Re.Perl.re {|\S*(?:\s+(?:#[^\r\n]*)?)*|} in
  Re.(
    compile
      (seq [ start; repn (seq [ set indicators; suffix ]) 1 (Some count) ]))

let property_end (re : Re.re) (input : string) (first : int) (last : int) =
  match Re.exec_opt ~pos:first ~len:(last - first) re input with
  | Some group -> Re.Group.stop group 0
  | None -> first

(* A BOM inside a quoted scalar is data. Locate the quoted spans with
   one ASCII byte per source byte, using blank lines at possible breaks. *)
let outside_quotes (input : string) (offsets : int list) =
  let bom = first_byte input in
  let probe = Bytes.of_string (ascii_view input) in
  List.iter
    (fun (i : int) -> Bytes.fill probe i (String.length utf8_bom) '\n')
    offsets;
  let probe = Bytes.unsafe_to_string probe in
  let properties = property_prefix "!&" 2 in
  let rec loop (parser : S.parser) (acc : int list) (rest : int list) =
    if List.is_empty rest then List.rev acc
    else
      match S.do_parse parser with
      | Error _ -> []
      | Ok (E.Stream_end, _) -> List.rev_append acc rest
      | Ok (E.Scalar { style = `Single_quoted | `Double_quoted; _ }, pos) ->
          let last = bom + pos.end_mark.index in
          let first =
            property_end properties probe (bom + pos.start_mark.index) last
          in
          let before, tail = List_.span (fun (i : int) -> i <= first) rest in
          let _, after = List_.span (fun (i : int) -> i < last) tail in
          loop parser (List.rev_append before acc) after
      | Ok _ -> loop parser acc rest
  in
  match S.parser probe with
  | Ok parser -> loop parser [] offsets
  | Error _ -> []

(* A concatenated file can have a BOM at the start of a later line.
   libyaml counts it as indentation. Only the parser skips those bytes. *)
let strip_line_boms (input : string) =
  let width = String.length utf8_bom in
  let offsets =
    if not (String.contains input utf8_bom.[0]) then []
    else
      let re = Re.(compile (seq [ set "\r\n"; group (str utf8_bom) ])) in
      Re.Seq.all re input
      |> Seq.map (fun (m : Re.Group.t) -> Re.Group.start m 1)
      |> List.of_seq
      |> function
      | [] -> []
      | offsets -> outside_quotes input offsets
  in
  match offsets with
  | [] -> (input, Fun.id)
  | offsets ->
      let buf = Buffer.create (String.length input) in
      let stop, starts =
        List.fold_left_map
          (fun (prev : int) (first : int) ->
            Buffer.add_substring buf input prev (first - prev);
            (first + width, Buffer.length buf))
          0 offsets
      in
      Buffer.add_substring buf input stop (String.length input - stop);
      let starts = Array.of_list starts in
      let cmp = Ord.to_comparison Int.compare in
      let source_byte (i : int) =
        let count =
          match
            Ord.binary_search_arr
              ~f:(fun _ (offset : int) -> cmp i offset)
              starts
          with
          | Ok (idx, _) -> idx + 1
          | Error idx -> idx
        in
        i + (count * width)
      in
      (Buffer.contents buf, source_byte)

(* For identifiers libyaml rejects, locate node properties in an ASCII
   copy with one character per byte. Only mask those properties in the
   retry, since the same text inside a scalar must retain its value. *)
let mask_properties (source_byte : int -> int) (input : string) =
  let bom = first_byte input in
  let ascii = ascii_view input in
  (* The tag may precede an anchor. Store the original identifier by
     event offset, since different anchors can have identical masks. *)
  let properties = property_prefix "!&" 2 in
  let tag_prefix = property_prefix "!" 1 in
  let originals = Hashtbl.create 8 in
  let copy = Bytes.of_string input in
  let mask_anchor (first : int) (last : int) (anchor : string) =
    let start = property_end tag_prefix ascii first last + 1 in
    let len = String.length anchor in
    let original = String.sub input start len in
    if not (String.equal original anchor) then (
      Bytes.blit_string ascii start copy start len;
      Hashtbl.replace originals (source_byte first) original)
  in
  let restore (first : int) (ev : E.t) =
    match Hashtbl.find_opt originals first with
    | None -> ev
    | Some anchor -> (
        match ev with
        | E.Alias _ -> E.Alias { anchor }
        | E.Scalar ({ anchor = Some _; _ } as v) ->
            E.Scalar { v with anchor = Some anchor }
        | E.Sequence_start ({ anchor = Some _; _ } as v) ->
            E.Sequence_start { v with anchor = Some anchor }
        | E.Mapping_start ({ anchor = Some _; _ } as v) ->
            E.Mapping_start { v with anchor = Some anchor }
        | _ -> ev)
  in
  let rec loop (parser : S.parser) =
    match S.do_parse parser with
    | Error _ -> input
    | Ok (E.Stream_end, _) -> Bytes.unsafe_to_string copy
    | Ok (event, pos) ->
        let first = bom + pos.start_mark.index in
        let last = bom + pos.end_mark.index in
        let stop =
          match event with
          | E.Document_start _
          | E.Sequence_start _
          | E.Mapping_start _
          | E.Alias _ ->
              last
          | E.Scalar { anchor = Some _; _ }
          | E.Scalar { tag = Some _; _ } ->
              property_end properties ascii first last
          | _ -> first
        in
        for i = first to stop - 1 do
          if Char.code input.[i] >= 128 then
            Bytes.set copy i (mask_byte input.[i])
        done;
        (match event with
        | E.Scalar { anchor = Some anchor; _ }
        | E.Mapping_start { anchor = Some anchor; _ }
        | E.Sequence_start { anchor = Some anchor; _ }
        | E.Alias { anchor } ->
            mask_anchor first last anchor
        | _ -> ());
        loop parser
  in
  let masked =
    match S.parser ascii with
    | Ok parser -> loop parser
    | Error _ -> input
  in
  (masked, restore)

let decode_yaml (file : Fpath.t) (input_kind : yaml_input_kind) (text : string)
    : string =
  let decode_rule (get : string -> int -> Uchar.utf_decode) =
    match input_kind with
    | Target_file
    | Pattern ->
        get_res file
          (Error (`Msg "UTF-16 YAML is unsupported. Save the file as UTF-8."))
    | Rule_file ->
        (* Rule strings and their token slices use the same UTF-8 buffer. *)
        let buf = Buffer.create (String.length text / 2) in
        let rec loop (i : int) =
          if i = String.length text then Buffer.contents buf
          else
            let dec = get text i in
            if not (Uchar.utf_decode_is_valid dec) then
              get_res file (Error (`Msg "Invalid UTF-16 in YAML rule file."));
            Buffer.add_utf_8_uchar buf (Uchar.utf_decode_uchar dec);
            loop (i + Uchar.utf_decode_length dec)
        in
        loop 2
  in
  if String.starts_with "\xff\xfe" text then
    decode_rule String.get_utf_16le_uchar
  else if String.starts_with "\xfe\xff" text then
    decode_rule String.get_utf_16be_uchar
  else text

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)

let parse_yaml ~(input_kind : yaml_input_kind) ~(max_expansion_ratio : int)
    ~(max_expansion_difference : int) (file : Fpath.t) (text : string) =
  let text = decode_yaml file input_kind text in
  let input, source_byte =
    match input_kind with
    | Rule_file -> (text, Fun.id)
    | Target_file
    | Pattern ->
        strip_line_boms (parser_input text)
  in
  let bytepos_to_pos = (Pos.full_converters_str text).bytepos_to_linecol_fun in
  let read (input : string) (restore_anchor : int -> E.t -> E.t) =
    let parser = get_res file (S.parser input) in
    let env =
      {
        file;
        text;
        bytepos_to_pos;
        input;
        source_byte;
        restore_anchor;
        cursor = (0, first_byte input);
        parser;
        anchors = Hashtbl.create 1;
        last_event = None;
        input_kind;
        unexpanded_size = 0;
        expanded_size = 0;
      }
    in
    (parse env, env)
  in
  let xs, env =
    match read input (fun _ ev -> ev) with
    | result -> result
    | exception (Parsing_error.Other_error _ as exn) -> (
        match input_kind with
        | Rule_file -> raise exn
        | Target_file
        | Pattern ->
            if not (String.exists (fun (c : char) -> Char.code c >= 128) input)
            then raise exn;
            let masked, restore = mask_properties source_byte input in
            if String.equal input masked then raise exn else read masked restore
        )
  in
  check_expanded_size ~max_expansion_ratio ~max_expansion_difference env;
  xs

let rule_file ~(max_expansion_ratio : int) ~(max_expansion_difference : int)
    (file : Fpath.t) : G.program =
  parse_yaml ~input_kind:Rule_file ~max_expansion_ratio
    ~max_expansion_difference file (UFile.read_file file)
  |> List_.map G.exprstmt

(* The entry points for yaml-language parsing *)

let any ~(max_expansion_ratio : int) ~(max_expansion_difference : int)
    (str : string) =
  let file = Fpath.v "<pattern_file>" in
  parse_yaml ~input_kind:Pattern ~max_expansion_ratio ~max_expansion_difference
    file (preprocess_yaml str)
  |> make_pattern_expr

let program ~(max_expansion_ratio : int) ~(max_expansion_difference : int)
    (file : Fpath.t) =
  (* Ellipses are transformed only in patterns. *)
  parse_yaml ~input_kind:Target_file ~max_expansion_ratio
    ~max_expansion_difference file (UFile.read_file file)
  |> List_.map G.exprstmt
