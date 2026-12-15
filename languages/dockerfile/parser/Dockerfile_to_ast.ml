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
  (* the paths, and the closing bracket of the JSON form, which ends the
     instruction *)
  let all, close =
    match instr.arguments with
    | Words words -> (paths env instr words, None)
    | Json a ->
        ( List.map (path_of_json env line) a.elements,
          Some (tok env line { start = a.close; end_ = a.close + 1 }) )
    | No_arguments
    | Text _
    | Pairs _
    | Health_check _
    | Nested _
    | Unknown ->
        ([], None)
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
      ( (snd name, Option.value ~default:(last_tok (fst dst)) close),
        name,
        params,
        src,
        dst )
  | [ (Str_semgrep_ellipsis t as only) ] when is_pattern env ->
      (* 'COPY ...': any sources and destination *)
      ( (snd name, Option.value ~default:t close),
        name,
        params,
        [ only ],
        ((t, t), [ Unquoted ("...", t) ]) )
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
  (* ENV takes no flags: in a pattern, 'env --ignore-environment ...' is the
     'env' command *)
  (match instr.flags with
  | _ :: _ when is_pattern env -> reject "ENV takes no flags" instr.span
  | _ -> ());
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
                  else if
                    (* in a pattern, an option or a shell operator, as in
                       'env -i ...' or 'env | grep $X', makes the pattern
                       the 'env' command *)
                    is_pattern env
                    && (String.starts_with ~prefix:"-" p.key.value
                       || String.exists
                            (fun (c : char) -> String.contains "|&;<>()" c)
                            p.key.value)
                  then reject "ENV requires the name of a variable" p.key.span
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
             (not (String.equal p "")) && String.for_all Char.Ascii.is_digit p)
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
    | Health_check (kind, No_arguments) ->
        (* Lenient: another type, as 'HEALTHCHECK $X' *)
        Healthcheck_other_type (tok env line kind.span)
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
  | _ when Dockerfile_chars.is_cross_build_keyword keyword ->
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

(* The text of an expansion, as a tree of its parts with its length: the
   value of an ARG shares the values it contains, since ARG A=$A$A doubles
   the length of A. No part of a text that is not empty is empty, so it
   has at most as many parts as characters; the length saturates at
   [max_int]. *)
type text = { length : int; parts : text_parts }
and text_parts = Characters of string | Concatenation of text * text

let text_of_string (s : string) : text =
  { length = String.length s; parts = Characters s }

let empty_text : text = text_of_string ""

let concat_texts (a : text) (b : text) : text =
  if Int.equal a.length 0 then b
  else if Int.equal b.length 0 then a
  else
    let length =
      if a.length > max_int - b.length then max_int else a.length + b.length
    in
    { length; parts = Concatenation (a, b) }

(* Whether the text [t] is the string [s] *)
let text_equal_string (t : text) (s : string) : bool =
  let rec strings (t : text) (rest : string list) : string list =
    match t.parts with
    | Characters s -> s :: rest
    | Concatenation (a, b) -> strings a (strings b rest)
  in
  Int.equal t.length (String.length s)
  && String.equal (String.concat "" (strings t [])) s

(* The value of an ARG before the first FROM: its text, or Unknown when
   docker build rejects its default, when an expansion in it is not known,
   and for the arguments that docker build predefines from the platforms
   and the target of the build; the latest ARG of a name *)
type arg_value = Known of text | Unknown
type global_args = arg_value Common.SMap.t

let predefined_global_args : global_args =
  Common.SMap.of_list
  @@ List.map
       (fun (name : string) -> (name, Unknown))
       [
         "BUILDPLATFORM";
         "BUILDOS";
         "BUILDOSVERSION";
         "BUILDARCH";
         "BUILDVARIANT";
         "TARGETPLATFORM";
         "TARGETOS";
         "TARGETOSVERSION";
         "TARGETARCH";
         "TARGETVARIANT";
         "TARGETSTAGE";
       ]

(* The source text of the word of the fragments [fragments], with its
   quotes and escape characters, and its expansions as ${...}; None for a
   metavariable *)
let word_source (fragments : docker_string_fragment list) : string option =
  let expansion (e : expansion) : string option =
    match e with
    | Expand_var (spec, _) -> Some ("${" ^ spec ^ "}")
    | Expand_semgrep_metavar _ -> None
  in
  let concat (texts : string option list) : string option =
    if List.for_all Option.is_some texts then
      Some (String.concat "" (List.filter_map Fun.id texts))
    else None
  in
  fragments
  |> List.map (fun (fragment : docker_string_fragment) ->
      match fragment with
      | Unquoted (text, _) -> Some text
      | Single_quoted (_, (_, (text, _), _)) -> Some ("'" ^ text ^ "'")
      | Double_quoted (_, (_, parts, _)) ->
          parts
          |> List.map (fun (part : double_quoted_string_fragment) ->
              match part with
              | Dbl_string_content (text, _) -> Some text
              | Dbl_expansion (_, e) -> expansion e
              | Dbl_frag_semgrep_metavar _ -> None)
          |> concat
          |> Option.map (fun (text : string) -> "\"" ^ text ^ "\"")
      | Expansion (_, e) -> expansion e
      | Frag_semgrep_metavar _ -> None)
  |> concat

(* The text of the word [source] as docker build expands it in FROM and in
   the default of an ARG, with the values [args]: the escape character
   [escape] escapes any character outside quotes, and '"', '$' and itself
   in double quotes; single quotes keep their content; a parameter is a
   name, a run of digits or one special character, and expands to nothing
   when it is not set; ${name-word}, ${name:-word}, ${name+word},
   ${name:+word}, ${name?word} and ${name:?word} expand their word as a
   word. None when docker build rejects the word or an expansion is not
   known. *)
let expand_word (args : global_args) ~(escape : char) (source : string) :
    text option =
  let length = String.length source in
  let char_at (i : int) : char option =
    if i < length then Some source.[i] else None
  in
  let rec skip_while (p : char -> bool) (i : int) : int =
    match char_at i with
    | Some c when p c -> skip_while p (i + 1)
    | _ -> i
  in
  let parameter_end (i : int) : int =
    match char_at i with
    | Some c when Char.Ascii.is_digit c -> skip_while Char.Ascii.is_digit i
    | Some c when String.contains "@*#?-$!" c -> i + 1
    | _ ->
        skip_while
          (fun (c : char) -> Char.Ascii.is_alphanum c || Char.equal c '_')
          i
  in
  let value (name : string) : arg_value option =
    Common.SMap.find_opt name args
  in
  (* the text of the characters from [i] up to one of [special] *)
  let run (i : int) ~(special : char -> bool) : text * int =
    let j = skip_while (fun (c : char) -> not (special c)) i in
    (text_of_string (String.sub source i (j - i)), j)
  in
  (* the text of the word from [i] to the end, or to the character [stop],
     and the position after it *)
  let character (c : char) : text = text_of_string (String.make 1 c) in
  let rec word (i : int) ~(stop : char option) (acc : text) :
      (text * int) option =
    let continue (text : text) (j : int) : (text * int) option =
      word j ~stop (concat_texts acc text)
    in
    match (char_at i, stop) with
    | None, None -> Some (acc, i)
    | None, Some _ -> None
    | Some c, Some s when Char.equal c s -> Some (acc, i + 1)
    | Some '$', _ ->
        Option.bind
          (dollar (i + 1))
          (fun ((text, j) : text * int) -> continue text j)
    | Some '\'', _ ->
        Option.bind
          (String.index_from_opt source (i + 1) '\'')
          (fun (j : int) ->
            continue
              (text_of_string (String.sub source (i + 1) (j - i - 1)))
              (j + 1))
    | Some '"', _ ->
        Option.bind
          (double_quoted (i + 1) empty_text)
          (fun ((text, j) : text * int) -> continue text j)
    | Some c, _ when Char.equal c escape -> (
        match char_at (i + 1) with
        | Some d -> continue (character d) (i + 2)
        | None -> word (i + 1) ~stop acc)
    | Some _, _ ->
        let text, j =
          run i ~special:(fun (c : char) ->
              String.contains "$'\"" c || Char.equal c escape
              || Option.fold ~none:false ~some:(Char.equal c) stop)
        in
        continue text j
  and double_quoted (i : int) (acc : text) : (text * int) option =
    match (char_at i, char_at (i + 1)) with
    | None, _ -> None
    | Some '"', _ -> Some (acc, i + 1)
    | Some '$', _ ->
        Option.bind
          (dollar (i + 1))
          (fun ((text, j) : text * int) ->
            double_quoted j (concat_texts acc text))
    | Some c, Some d
      when Char.equal c escape
           && (Char.equal d '"' || Char.equal d '$' || Char.equal d escape) ->
        double_quoted (i + 2) (concat_texts acc (character d))
    | Some c, None when Char.equal c escape -> double_quoted (i + 1) acc
    | Some c, Some _ when Char.equal c escape ->
        double_quoted (i + 1) (concat_texts acc (character c))
    | Some _, _ ->
        let text, j =
          run i ~special:(fun (c : char) ->
              String.contains "\"$" c || Char.equal c escape)
        in
        double_quoted j (concat_texts acc text)
  (* the expansion after a '$' at [i - 1], and the position after it *)
  and dollar (i : int) : (text * int) option =
    match char_at i with
    | Some '{' -> braced (i + 1)
    | _ -> (
        let j = parameter_end i in
        let name = String.sub source i (j - i) in
        match value name with
        | _ when Int.equal j i -> Some (character '$', i)
        | None -> Some (empty_text, j)
        | Some (Known v) -> Some (v, j)
        | Some Unknown -> None)
  and braced (i : int) : (text * int) option =
    match char_at i with
    | None
    | Some ('{' | '}' | ':') ->
        None
    | Some _ -> (
        let j = parameter_end i in
        let name = String.sub source i (j - i) in
        let with_word (k : int)
            (result : arg_value option -> text -> text option) :
            (text * int) option =
          Option.bind (word k ~stop:(Some '}') empty_text)
            (fun ((text, after) : text * int) ->
              Option.map
                (fun (text : text) -> (text, after))
                (result (value name) text))
        in
        (* an ARG of unknown value is set: it has a default, or docker build
           predefines it *)
        let unset (v : arg_value option) ~(null_is_unset : bool) : bool option =
          match v with
          | None -> Some true
          | Some (Known v) when Int.equal v.length 0 -> Some null_is_unset
          | Some (Known _) -> Some false
          | Some Unknown when not null_is_unset -> Some false
          | Some Unknown -> None
        in
        let alternative (k : int) ~(null_is_unset : bool) (op : char) :
            (text * int) option =
          with_word k (fun (v : arg_value option) (text : text) ->
              Option.bind (unset v ~null_is_unset) (fun (unset : bool) ->
                  match (op, unset, v) with
                  | '-', true, _ -> Some text
                  | '-', false, Some (Known v) -> Some v
                  | '+', true, _ -> Some empty_text
                  | '+', false, _ -> Some text
                  | '?', false, Some (Known v) -> Some v
                  | _ -> None))
        in
        match (char_at j, char_at (j + 1)) with
        | Some '}', _ -> (
            match value name with
            | None -> Some (empty_text, j + 1)
            | Some (Known v) -> Some (v, j + 1)
            | Some Unknown -> None)
        | Some ':', Some (('-' | '+' | '?') as op) ->
            alternative (j + 2) ~null_is_unset:true op
        | Some (('-' | '+' | '?') as op), _ ->
            alternative (j + 1) ~null_is_unset:false op
        | _ -> None)
  in
  Option.map fst (word 0 ~stop:None empty_text)

(* The text of the word of the fragments [fragments] as docker build
   expands it, with the values [args] *)
let word_text (args : global_args) ~(escape : char)
    (fragments : docker_string_fragment list) : text option =
  Option.bind (word_source fragments) (expand_word args ~escape)

(* The state of the reading of the instructions of a Dockerfile: the shell
   of the instructions, the name of the current stage and the shells that
   the earlier stages end with, by their names, the values of the ARG
   instructions before the first FROM, which docker build expands in FROM,
   and whether a FROM has been read *)
type program_state = {
  shell : shell_compatibility;
  stage : string option;
  stages : (string * shell_compatibility) list;
  global_args : global_args;
  after_from : bool;
  instrs : instruction list;
  errors : Parsing_error.skipped list;
}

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
  (* The name of a stage: docker build takes an alias as it is written,
     without case, and rejects one that is not a lowercase letter followed
     by lowercase letters, digits, '-', '_' and '.'; it looks up the image
     of a FROM as it expands it *)
  let alias_name ((_, fragments) : docker_string) : string option =
    word_source fragments
    |> Option.map String.lowercase_ascii
    |> Fun.flip Option.bind (fun (name : string) ->
        let valid_char (c : char) : bool =
          Char.Ascii.is_lower c || Char.Ascii.is_digit c
          || String.contains "-_." c
        in
        if
          String.length name > 0
          && Char.Ascii.is_lower name.[0]
          && String.for_all valid_char name
        then Some name
        else None)
  in
  (* A FROM clears the state of the stage before it: the shell of a stage
     is that of the earlier stage that it starts from, an image without a
     tag or a digest, and else that of a new image *)
  let stage_shell (args : global_args)
      (stages : (string * shell_compatibility) list) (image : image_spec) :
      shell_compatibility =
    match
      ( image.tag,
        image.digest,
        word_text args ~escape:result.escape (snd image.name) )
    with
    | None, None, Some name when name.length > 0 ->
        List.find_map
          (fun ((stage, shell) : string * shell_compatibility) ->
            if text_equal_string name stage then Some shell else None)
          stages
        |> Option.value ~default:AST_dockerfile.Sh
    | _ -> AST_dockerfile.Sh
  in
  let state =
    List.fold_left
      (fun (state : program_state) (instr : Tree.instruction) ->
        let env =
          { src; input_kind; escape = result.escape; shell = state.shell }
        in
        match instructions env instr with
        | ([ From (_, _, _, spec, alias) ] as is), _ ->
            let stages =
              match state.stage with
              | Some name -> (name, state.shell) :: state.stages
              | None -> state.stages
            in
            {
              state with
              shell = stage_shell state.global_args stages spec;
              stage =
                Option.bind alias (fun ((_, alias) : tok * docker_string) ->
                    alias_name alias);
              stages;
              after_from = true;
              instrs = List.rev_append is state.instrs;
            }
        | is, shell ->
            let global_args =
              if state.after_from then state.global_args
              else
                List.fold_left
                  (fun (args : global_args) (i : instruction) ->
                    match i with
                    | Arg (_, _, Ident (name, _), Some (_, (_, value))) ->
                        Common.SMap.add name
                          (match word_text args ~escape:result.escape value with
                          | Some text -> Known text
                          | None -> Unknown)
                          args
                    | _ -> args)
                  state.global_args is
            in
            {
              state with
              shell;
              global_args;
              instrs = List.rev_append is state.instrs;
            }
        | exception Rejected (message, span) ->
            {
              state with
              errors = skipped instr.line message span :: state.errors;
            })
      {
        shell = AST_dockerfile.Sh;
        stage = None;
        stages = [];
        global_args = predefined_global_args;
        after_from = false;
        instrs = [];
        errors = [];
      }
      result.instructions
  in
  (List.rev state.instrs, List.rev state.errors)
