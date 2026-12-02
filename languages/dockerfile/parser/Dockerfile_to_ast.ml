(* The AST of the instructions that the parser read: each instruction with
   the structure of its arguments, its strings, and its shell programs. An
   instruction that docker build rejects, and which the AST cannot hold, is
   left out with an error. *)

open AST_dockerfile
module Tree = Dockerfile_tree
module Source = Dockerfile_source
module Logical = Dockerfile_logical
module Strings = Dockerfile_strings
module Shell = Dockerfile_shell

type env = {
  src : Source.t;
  input_kind : AST_bash.input_kind;
  escape : char;
  shell : shell_compatibility;
}

(* An instruction that is left out: its text and its span in the logical
   line. *)
exception Rejected of string * Tree.span

let reject (message : string) (span : Tree.span) =
  raise (Rejected (message, span))

let strings_env (env : env) (line : Tree.logical_line) : Strings.env =
  { src = env.src; line; input_kind = env.input_kind; escape = env.escape }

let shell_env (env : env) : Shell.env =
  { src = env.src; input_kind = env.input_kind; shell = env.shell }

let wrap (env : env) (line : Tree.logical_line) (span : Tree.span) : string wrap
    =
  Source.span_wrap env.src line span

let tok (env : env) (line : Tree.logical_line) (span : Tree.span) : tok =
  Source.span_token env.src line span

let word_wrap (env : env) (line : Tree.logical_line) (w : Tree.word) :
    string wrap =
  wrap env line w.span

let is_pattern (env : env) : bool =
  match env.input_kind with
  | Pattern -> true
  | Program -> false

let is_ellipsis (env : env) (w : Tree.word) : bool =
  is_pattern env && String.equal w.value "..."

let is_metavariable (env : env) (value : string) : bool =
  is_pattern env && AST_generic.is_metavar_name value

(* The string of a span with its expansions, as paths and image names. *)
let docker_string (env : env) (line : Tree.logical_line) (span : Tree.span) :
    docker_string =
  Strings.of_span (strings_env env line) ~quotes:false span

(* The string of a span with its quoted parts and expansions, as the values
   of ENV, LABEL and ARG. *)
let quoted_string (env : env) (line : Tree.logical_line) (span : Tree.span) :
    docker_string =
  Strings.of_span (strings_env env line) ~quotes:true span

let last_tok (loc : Tok_range.t) : tok = snd loc

(******************************************************************************)
(* Flags *)
(******************************************************************************)

(* The parts of a flag '--NAME=VALUE' or '--NAME': the tokens of '--', of
   the name, of '=' and of the value, from the origins of the bytes of its
   text. *)
type flag_parts = {
  dashdash : tok;
  name : string wrap;
  equal_value : (tok * string wrap) option;
  flag_loc : loc;
}

(* The bytes [a, b) of the text of a flag and their token. *)
let flag_range (env : env) (line : Tree.logical_line) (f : Tree.flag) (a : int)
    (b : int) : string wrap =
  if b <= a then
    let at =
      if a < Array.length f.origins then f.origins.(a) else f.span.end_
    in
    ("", tok env line { start = at; end_ = at })
  else
    ( String.sub f.value a (b - a),
      tok env line { start = f.origins.(a); end_ = f.origins.(b - 1) + 1 } )

let flag_parts (env : env) (line : Tree.logical_line) (f : Tree.flag) :
    flag_parts =
  let range = flag_range env line f in
  let len = String.length f.value in
  let dashdash = snd (range 0 2) in
  match String.index_from_opt f.value 2 '=' with
  | Some k ->
      let name = range 2 k and equal = snd (range k (k + 1)) in
      let value = range (k + 1) len in
      {
        dashdash;
        name;
        equal_value = Some (equal, value);
        flag_loc = (dashdash, snd value);
      }
  | None ->
      let name = range 2 len in
      { dashdash; name; equal_value = None; flag_loc = (dashdash, snd name) }

(* A flag as '--NAME=VALUE'; a flag without a value has an empty value. *)
let param (env : env) (line : Tree.logical_line) (f : Tree.flag) : param =
  let p = flag_parts env line f in
  match p.equal_value with
  | Some (equal, value) -> (p.flag_loc, (p.dashdash, p.name, equal, value))
  | None ->
      let empty = Tok.empty_tok_after (snd p.name) in
      (p.flag_loc, (p.dashdash, p.name, empty, ("", empty)))

let copy_param (env : env) (line : Tree.logical_line) (f : Tree.flag) :
    copy_param =
  let p = flag_parts env line f in
  match p.equal_value with
  | Some (equal, value) ->
      CopyParam (p.flag_loc, (p.dashdash, p.name, equal, value))
  | None -> CopyFlag (p.flag_loc, (p.dashdash, p.name))

(* The flags of RUN: '--mount=' with comma-separated 'KEY=VALUE' items is a
   mount; an item without '=' has an empty value. *)
let run_param (env : env) (line : Tree.logical_line) (f : Tree.flag) : run_param
    =
  let p = flag_parts env line f in
  match p.equal_value with
  | Some _ when String.equal (fst p.name) "mount" ->
      let text = f.value and len = String.length f.value in
      let range = flag_range env line f in
      (* the items of the value, which starts after '--mount=' *)
      let rec items (acc : (loc * string wrap * string wrap) list) (a : int) :
          (loc * string wrap * string wrap) list =
        let b =
          Option.value ~default:len
            (Dockerfile_chars.index_between text ',' ~start:a ~end_:len)
        in
        let key, value =
          match Dockerfile_chars.index_between text '=' ~start:a ~end_:b with
          | Some e -> (range a e, range (e + 1) b)
          | None -> (range a b, range b b)
        in
        let acc = ((snd key, snd value), key, value) :: acc in
        if b < len then items acc (b + 1) else List.rev acc
      in
      Mount_param (p.flag_loc, p.name, items [] (String.length "--mount="))
  | _ -> Param (param env line f)

(******************************************************************************)
(* Arguments *)
(******************************************************************************)

let json_element (env : env) (line : Tree.logical_line) (e : Tree.json_element)
    : array_elt =
  match e with
  | Json_string w ->
      let open_ =
        tok env line { start = w.span.start; end_ = w.span.start + 1 }
      in
      let close =
        tok env line { start = w.span.end_ - 1; end_ = w.span.end_ }
      in
      let content =
        wrap env line { start = w.span.start + 1; end_ = w.span.end_ - 1 }
      in
      Arr_string ((open_, close), (open_, content, close))
  | Json_ellipsis span -> Arr_ellipsis (tok env line span)
  | Json_metavar w -> Arr_metavar (word_wrap env line w)

let string_array (env : env) (line : Tree.logical_line) (a : Tree.json_array) :
    loc * string_array =
  let open_ = tok env line { start = a.open_; end_ = a.open_ + 1 } in
  let close = tok env line { start = a.close; end_ = a.close + 1 } in
  ((open_, close), (open_, List.map (json_element env line) a.elements, close))

(* The command of RUN, CMD, ENTRYPOINT or HEALTHCHECK CMD. *)
let command (env : env) (instr : Tree.instruction) (arguments : Tree.arguments)
    (keyword : string wrap) : command =
  let line = instr.line in
  match arguments with
  | Json a ->
      let loc, array = string_array env line a in
      Argv (loc, array)
  | Text w -> Shell.command (shell_env env) line w.span instr.here_documents
  | No_arguments ->
      Other_shell_command (Sh, ("", Tok.empty_tok_after (snd keyword)))
  (* the parser reads a command in the JSON form or the string form *)
  | Words _
  | Pairs _
  | Health_check _
  | Nested _
  | Unknown ->
      raise Common.Impossible

(* The arguments that the here-documents of the instruction cover are
   their templates; the other words of a marker are left out. *)
let paths (env : env) (instr : Tree.instruction) (words : Tree.word list) :
    path_or_ellipsis list =
  let line = instr.line in
  let template (doc : Tree.here_document) : str_or_ellipsis =
    let closing =
      match doc.terminator with
      | Some t -> Source.token env.src t
      | None -> Source.empty_token env.src doc.body.end_
    in
    let body =
      if doc.body.end_ > doc.body.start then
        let t = Source.token env.src doc.body in
        (Tok.content_of_tok t, t)
      else ("", closing)
    in
    Str_template { opening = tok env line doc.marker; closing; body }
  in
  let overlaps (doc : Tree.here_document) (w : Tree.word) : bool =
    w.span.start < doc.marker.end_ && doc.marker.start < w.span.end_
  in
  (* the words and the markers are both in the order of the line *)
  let rec merge (acc : path_or_ellipsis list) (words : Tree.word list)
      (docs : Tree.here_document list) : path_or_ellipsis list =
    match (words, docs) with
    | [], _ -> List.rev acc
    | w :: _, doc :: docs when doc.marker.end_ <= w.span.start ->
        merge acc words docs
    | w :: rest, doc :: docs when overlaps doc w ->
        merge (template doc :: acc) (List.drop_while (overlaps doc) rest) docs
    | w :: rest, _ when is_ellipsis env w ->
        merge (Str_semgrep_ellipsis (tok env line w.span) :: acc) rest docs
    | w :: rest, _ ->
        merge (Str_str (docker_string env line w.span) :: acc) rest docs
  in
  merge [] words instr.here_documents

let path_of_json (env : env) (line : Tree.logical_line) (e : Tree.json_element)
    : path_or_ellipsis =
  match json_element env line e with
  | Arr_string (loc, (open_, content, close)) ->
      Str_str
        ( loc,
          [
            Double_quoted (loc, (open_, [ Dbl_string_content content ], close));
          ] )
  | Arr_ellipsis t -> Str_semgrep_ellipsis t
  | Arr_metavar m -> Str_str ((snd m, snd m), [ Frag_semgrep_metavar m ])

let add_or_copy (env : env) (instr : Tree.instruction) (name : string wrap) :
    add_or_copy =
  let line = instr.line in
  let params = List.map (copy_param env line) instr.flags in
  let all =
    match instr.arguments with
    | Words words -> paths env instr words
    | Json a -> List.map (path_of_json env line) a.elements
    | No_arguments -> []
    | Text _
    | Pairs _
    | Health_check _
    | Nested _
    | Unknown ->
        []
  in
  match List.rev all with
  | dst :: (_ :: _ as rev_src) ->
      let dst =
        match dst with
        | Str_str s -> s
        | Str_semgrep_ellipsis t -> ((t, t), [ Unquoted ("...", t) ])
        | Str_template t ->
            ( (t.opening, t.opening),
              [ Unquoted (Tok.content_of_tok t.opening, t.opening) ] )
      in
      let src = List.rev rev_src in
      ((snd name, last_tok (fst dst)), name, params, src, dst)
  | [ (Str_semgrep_ellipsis t as only) ] when is_pattern env ->
      (* 'COPY ...': any sources and destination *)
      ((snd name, t), name, params, [ only ], ((t, t), [ Unquoted ("...", t) ]))
  | _ ->
      reject
        (String.uppercase_ascii (fst name) ^ " requires at least two arguments")
        instr.span

let from (env : env) (instr : Tree.instruction) (name : string wrap) :
    instruction =
  let line = instr.line in
  let senv = strings_env env line in
  let image_spec (w : Tree.word) : image_spec =
    let s = line.text in
    let { Tree.start; end_ } = w.span in
    let ats = Strings.outside_expansions senv ~start ~end_ '@' in
    let name_end =
      match ats with
      | at :: _ -> at
      | [] -> end_
    in
    let colons = Strings.outside_expansions senv ~start ~end_:name_end ':' in
    let tag_colon =
      match List.rev colons with
      | c :: _
        when Option.is_none
               (Dockerfile_chars.index_between s '/' ~start:c ~end_:name_end) ->
          Some c
      | _ -> None
    in
    let image_end = Option.value tag_colon ~default:name_end in
    let str (a : int) (b : int) : docker_string =
      Strings.docker_string senv ~quotes:false ~start:a ~end_:b
    in
    let image = str start image_end in
    let tag =
      Option.map
        (fun (c : int) ->
          (tok env line { start = c; end_ = c + 1 }, str (c + 1) name_end))
        tag_colon
    in
    let digest =
      match ats with
      | at :: _ ->
          Some (tok env line { start = at; end_ = at + 1 }, str (at + 1) end_)
      | [] -> None
    in
    let last =
      match (digest, tag) with
      | Some (_, d), _ -> fst d
      | None, Some (_, t) -> fst t
      | None, None -> fst image
    in
    { loc = Tok_range.range (fst image) last; name = image; tag; digest }
  in
  let params = List.map (param env line) instr.flags in
  match instr.arguments with
  | Words [ image ] ->
      let spec = image_spec image in
      From ((snd name, last_tok spec.loc), name, params, spec, None)
  | Words [ image; as_; alias ]
    when String.equal (String.lowercase_ascii as_.value) "as" ->
      let spec = image_spec image in
      let alias = docker_string env line alias.span in
      From
        ( (snd name, last_tok (fst alias)),
          name,
          params,
          spec,
          Some (tok env line as_.span, alias) )
  | _ ->
      reject "FROM requires one argument, or three of the form 'image AS name'"
        instr.span

let env_instruction (env : env) (instr : Tree.instruction) (name : string wrap)
    : instruction =
  let line = instr.line in
  let pairs =
    match instr.arguments with
    | Pairs ps ->
        List.map
          (function
            | Tree.Pair_ellipsis span ->
                Env_semgrep_ellipsis (tok env line span)
            | Tree.Pair p ->
                let key : ident_or_metavar =
                  if is_metavariable env p.key.value then
                    Semgrep_metavar (word_wrap env line p.key)
                  else Ident (word_wrap env line p.key)
                in
                let separator =
                  match p.equal with
                  | Some e -> tok env line { start = e; end_ = e + 1 }
                  | None ->
                      tok env line
                        { start = p.key.span.end_; end_ = p.value.span.start }
                in
                let value = quoted_string env line p.value.span in
                Env_pair
                  ( Tok_range.range
                      (AST_dockerfile_loc.ident_or_metavar_loc key)
                      (fst value),
                    key,
                    separator,
                    value ))
          ps
    | Words _
    | No_arguments ->
        []
    | Json _
    | Text _
    | Health_check _
    | Nested _
    | Unknown ->
        []
  in
  let end_ =
    match List_.last_opt pairs with
    | Some p -> last_tok (AST_dockerfile_loc.env_pair_loc p)
    | None -> snd name
  in
  Env ((snd name, end_), name, pairs)

let label_key (env : env) (line : Tree.logical_line) (w : Tree.word) :
    key_or_metavar =
  if is_metavariable env w.value then Semgrep_metavar (word_wrap env line w)
  else
    match quoted_string env line w.span with
    | _, [ fragment ] -> Key fragment
    | _ -> Key (Unquoted (word_wrap env line w))

let label (env : env) (instr : Tree.instruction) (name : string wrap) :
    instruction =
  let line = instr.line in
  let pairs =
    match instr.arguments with
    | Pairs ps ->
        List.map
          (function
            | Tree.Pair_ellipsis span ->
                Label_semgrep_ellipsis (tok env line span)
            | Tree.Pair p ->
                let key = label_key env line p.key in
                let separator =
                  match p.equal with
                  | Some e -> tok env line { start = e; end_ = e + 1 }
                  | None ->
                      tok env line
                        { start = p.key.span.end_; end_ = p.value.span.start }
                in
                let value =
                  if is_metavariable env p.value.value then
                    let m = word_wrap env line p.value in
                    ((snd m, snd m), [ Frag_semgrep_metavar m ])
                  else quoted_string env line p.value.span
                in
                Label_pair
                  ( Tok_range.range
                      (AST_dockerfile_loc.key_or_metavar_loc key)
                      (fst value),
                    key,
                    separator,
                    value ))
          ps
    | _ -> []
  in
  let loc =
    match pairs with
    | [] -> (snd name, snd name)
    | _ :: _ ->
        Tok_range.extend
          (Tok_range.of_list AST_dockerfile_loc.label_pair_loc pairs)
          (snd name)
  in
  Label (loc, name, pairs)

(* ARG: one instruction for each of its names. *)
let arg (env : env) (instr : Tree.instruction) (name : string wrap) :
    instruction list =
  let line = instr.line in
  match instr.arguments with
  | Words (_ :: _ as words) ->
      List.map
        (fun (w : Tree.word) ->
          let s = line.text in
          match
            Dockerfile_chars.index_between s '=' ~start:w.span.start
              ~end_:w.span.end_
          with
          | Some e ->
              let key_span = { Tree.start = w.span.start; end_ = e } in
              let key_value =
                String.sub s key_span.start (e - key_span.start)
              in
              let key : ident_or_metavar =
                if is_metavariable env key_value then
                  Semgrep_metavar (wrap env line key_span)
                else Ident (wrap env line key_span)
              in
              let value =
                quoted_string env line { start = e + 1; end_ = w.span.end_ }
              in
              Arg
                ( (snd name, last_tok (fst value)),
                  name,
                  key,
                  Some (tok env line { start = e; end_ = e + 1 }, value) )
          | None ->
              let key : ident_or_metavar =
                if is_metavariable env w.value then
                  Semgrep_metavar (word_wrap env line w)
                else Ident (word_wrap env line w)
              in
              Arg
                ( ( snd name,
                    last_tok (AST_dockerfile_loc.ident_or_metavar_loc key) ),
                  name,
                  key,
                  None ))
        words
  | _ -> reject "ARG requires at least one argument" instr.span

let expose (env : env) (instr : Tree.instruction) (name : string wrap) :
    instruction =
  let line = instr.line in
  let port (w : Tree.word) : expose_port =
    let v = w.value in
    let is_port (s : string) : bool =
      let parts = String.split_on_char '-' s in
      List.length parts <= 2
      && List.for_all
           (fun (p : string) ->
             (not (String.equal p ""))
             && String.for_all Dockerfile_chars.is_ascii_digit p)
           parts
    in
    if is_ellipsis env w then Expose_semgrep_ellipsis (tok env line w.span)
    else
      match String.index_opt v '/' with
      | Some k when is_port (String.sub v 0 k) ->
          Expose_port
            ( wrap env line { start = w.span.start; end_ = w.span.start + k },
              Some
                (wrap env line { start = w.span.start + k; end_ = w.span.end_ })
            )
      | None when is_port v -> Expose_port (word_wrap env line w, None)
      | _ -> (
          match docker_string env line w.span with
          | _, [ fragment ] -> Expose_fragment fragment
          | _ -> Expose_port (word_wrap env line w, None))
  in
  match instr.arguments with
  | Words (_ :: _ as words) ->
      let ports = List.map port words in
      let _, end_ =
        Tok_range.of_list AST_dockerfile_loc.expose_port_loc ports
      in
      Expose ((snd name, end_), name, ports)
  | _ -> reject "EXPOSE requires at least one argument" instr.span

let volume (env : env) (instr : Tree.instruction) (name : string wrap) :
    instruction =
  let line = instr.line in
  let args =
    match instr.arguments with
    | Json a ->
        let loc, array = string_array env line a in
        Array (loc, array)
    | Words (_ :: _ as words) ->
        let paths =
          List.map
            (fun (w : Tree.word) ->
              if is_ellipsis env w then
                Str_semgrep_ellipsis (tok env line w.span)
              else Str_str (docker_string env line w.span))
            words
        in
        Paths
          (Tok_range.of_list AST_dockerfile_loc.str_or_ellipsis_loc paths, paths)
    | _ -> reject "VOLUME requires at least one argument" instr.span
  in
  Volume
    ( Tok_range.extend (AST_dockerfile_loc.array_or_paths_loc args) (snd name),
      name,
      args )

let text_argument (instr : Tree.instruction) (what : string) : Tree.word =
  match instr.arguments with
  | Text w -> w
  | _ -> reject (what ^ " requires an argument") instr.span

let user (env : env) (instr : Tree.instruction) (name : string wrap) :
    instruction =
  let line = instr.line in
  let w = text_argument instr "USER" in
  let senv = strings_env env line in
  let { Tree.start; end_ } = w.span in
  match Strings.outside_expansions senv ~start ~end_ ':' with
  | c :: _ ->
      let user = Strings.docker_string senv ~quotes:false ~start ~end_:c in
      let group =
        Strings.docker_string senv ~quotes:false ~start:(c + 1) ~end_
      in
      User
        ( (snd name, last_tok (fst group)),
          name,
          user,
          Some (tok env line { start = c; end_ = c + 1 }, group) )
  | [] ->
      let user = docker_string env line w.span in
      User ((snd name, last_tok (fst user)), name, user, None)

let healthcheck (env : env) (instr : Tree.instruction) (name : string wrap) :
    instruction =
  let line = instr.line in
  let params =
    List.map (fun (f : Tree.flag) -> ParamParam (param env line f)) instr.flags
  in
  let cmd (params : param_or_ellipsis list) (kind : Tree.word)
      (command_args : Tree.arguments) =
    let cmd_name = word_wrap env line kind in
    match command_args with
    | No_arguments -> reject "HEALTHCHECK CMD requires a command" instr.span
    | _ ->
        let command = command env instr command_args cmd_name in
        let cmd_loc =
          (snd cmd_name, last_tok (AST_dockerfile_loc.command_loc command))
        in
        let loc =
          match params with
          | [] -> cmd_loc
          | _ :: _ ->
              Tok_range.range
                (Tok_range.of_list AST_dockerfile_loc.param_or_ellipsis_loc
                   params)
                cmd_loc
        in
        Healthcheck_cmd (loc, params, (cmd_loc, cmd_name, [], command))
  in
  let arg =
    match instr.arguments with
    | Health_check (kind, No_arguments) when is_ellipsis env kind ->
        Healthcheck_ellipsis (tok env line kind.span)
    | Health_check (kind, No_arguments) when is_metavariable env kind.value ->
        Healthcheck_semgrep_metavar (word_wrap env line kind)
    | Health_check (kind, No_arguments)
      when String.equal (String.uppercase_ascii kind.value) "NONE" ->
        Healthcheck_none (tok env line kind.span)
    | Health_check (kind, Text rest) when is_ellipsis env kind ->
        (* in a pattern, '...' before the type stands for any flags, and the
           flags after it are read before the type *)
        let end_ = rest.span.end_ in
        let flags, after =
          Dockerfile_words.flags ~strictness:Lenient ~escape:env.escape
            line.text ~start:rest.span.start ~end_
        in
        let more =
          List.map (fun (f : Tree.flag) -> ParamParam (param env line f)) flags
        in
        let rec type_end (i : int) : int =
          if i < end_ && not (Dockerfile_chars.is_flag_space line.text.[i]) then
            type_end (i + 1)
          else i
        in
        let t = type_end after in
        let c = Dockerfile_words.skip_flag_spaces line.text t ~end_ in
        let command_args =
          if c >= end_ then Tree.No_arguments
          else
            fst
              (Dockerfile_parser.json_or ~input_kind:env.input_kind line c end_
                 (fun () -> Tree.Text (Dockerfile_parser.word line c end_)))
        in
        cmd
          (params @ [ ParamEllipsis (tok env line kind.span) ] @ more)
          (Dockerfile_parser.word line after t)
          command_args
    | Health_check (kind, command_args)
      when String.equal (String.uppercase_ascii kind.value) "CMD" ->
        cmd params kind command_args
    | _ -> reject "HEALTHCHECK requires NONE, or CMD and a command" instr.span
  in
  Healthcheck
    ( Tok_range.extend (AST_dockerfile_loc.healthcheck_loc arg) (snd name),
      name,
      arg )

(******************************************************************************)
(* Instructions *)
(******************************************************************************)

(* The instructions of [instr] and the shell of the instructions after it. *)
let rec instructions (env : env) (instr : Tree.instruction) :
    instruction list * shell_compatibility =
  let line = instr.line in
  let name = word_wrap env line instr.keyword in
  let keyword = Dockerfile_chars.lowercase_keyword instr.keyword.value in
  let one (i : instruction) : instruction list * shell_compatibility =
    ([ i ], env.shell)
  in
  let cmd_instr () : cmd_instr =
    let params = List.map (run_param env line) instr.flags in
    let command = command env instr instr.arguments name in
    let end_ = last_tok (AST_dockerfile_loc.command_loc command) in
    let end_ =
      Option.value ~default:end_
        (Shell.here_documents_end env.src instr.here_documents)
    in
    ((snd name, end_), name, params, command)
  in
  match keyword with
  | "from" -> one (from env instr name)
  | "run" -> one (Run (cmd_instr ()))
  | "cmd" -> one (Cmd (cmd_instr ()))
  | "entrypoint" ->
      let loc, name, _params, command = cmd_instr () in
      one (Entrypoint (loc, name, command))
  | "label" -> one (label env instr name)
  | "expose" -> one (expose env instr name)
  | "env" -> one (env_instruction env instr name)
  | "add" -> one (Add (add_or_copy env instr name))
  | "copy" -> one (Copy (add_or_copy env instr name))
  | "volume" -> one (volume env instr name)
  | "user" -> one (user env instr name)
  | "workdir" ->
      let w = text_argument instr "WORKDIR" in
      let dir = docker_string env line w.span in
      one (Workdir ((snd name, last_tok (fst dir)), name, dir))
  | "arg" -> (arg env instr name, env.shell)
  | "stopsignal" ->
      let w = text_argument instr "STOPSIGNAL" in
      let signal = docker_string env line w.span in
      one (Stopsignal ((snd name, last_tok (fst signal)), name, signal))
  | "healthcheck" -> one (healthcheck env instr name)
  | "shell" -> (
      match instr.arguments with
      | Json a ->
          let loc, array = string_array env line a in
          let shell =
            Option.value ~default:env.shell (Shell.classify_shell array)
          in
          ([ Shell ((snd name, snd loc), name, array) ], shell)
      | _ -> reject "SHELL requires the arguments to be a JSON array" instr.span
      )
  | "maintainer" ->
      let w = text_argument instr "MAINTAINER" in
      let m = word_wrap env line w in
      let string_or_metavar =
        if is_metavariable env w.value then Str_semgrep_metavar m
        else Str_string m
      in
      one (Maintainer ((snd name, snd m), name, string_or_metavar))
  | "onbuild" -> (
      match instr.arguments with
      | Nested nested ->
          let nested = { nested with here_documents = instr.here_documents } in
          let inner, _shell = instructions env nested in
          ( List.map
              (fun (i : instruction) ->
                Onbuild
                  ( (snd name, last_tok (AST_dockerfile_loc.instruction_loc i)),
                    name,
                    i ))
              inner,
            env.shell )
      | _ -> reject "ONBUILD requires an instruction" instr.span)
  | _ when String.starts_with ~prefix:"cross_build" keyword ->
      let data =
        wrap env line { start = instr.arguments_start; end_ = instr.span.end_ }
      in
      one (Cross_build_xxx ((snd name, snd data), name, data))
  | _ ->
      (* in a pattern, '...' and '$X' alone are instructions *)
      let alone = Int.equal instr.keyword.span.end_ instr.span.end_ in
      if alone && is_ellipsis env instr.keyword then
        one (Instr_semgrep_ellipsis (snd name))
      else if alone && is_metavariable env instr.keyword.value then
        one (Instr_semgrep_metavar name)
      else
        reject
          (Printf.sprintf "%s is not a Dockerfile instruction"
             instr.keyword.value)
          instr.span

(* The program of the instructions, and the errors of the instructions that
   are left out. *)
let program (src : Source.t) ~(input_kind : AST_bash.input_kind)
    (result : Tree.result) : program * Parsing_error.skipped list =
  let skipped (line : Tree.logical_line) (message : string) (span : Tree.span) :
      Parsing_error.skipped =
    {
      loc = Tok.unsafe_loc_of_tok (Source.span_token src line span);
      message = Some message;
    }
  in
  let _shell, instrs, errors =
    List.fold_left
      (fun ((shell, instrs, errors) :
             shell_compatibility * instruction list * Parsing_error.skipped list)
           (instr : Tree.instruction) ->
        let env = { src; input_kind; escape = result.escape; shell } in
        match instructions env instr with
        | is, shell -> (shell, List.rev_append is instrs, errors)
        | exception Rejected (message, span) ->
            (shell, instrs, skipped instr.line message span :: errors))
      (AST_dockerfile.Sh, [], [])
      result.instructions
  in
  (List.rev instrs, List.rev errors)
