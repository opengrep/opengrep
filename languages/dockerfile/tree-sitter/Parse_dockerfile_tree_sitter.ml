(**
   Mapping from tree-sitter-dockerfile tree-sitter's CST to the Dockerfile
   AST type, which itself includes nodes of the Bash AST.

   Derived from generated code 'dockerfile/lib/Boilerplate.ml'
*)

open! Common
open Fpath_.Operators
module AST = AST_dockerfile
module CST = Tree_sitter_dockerfile.CST
open AST_dockerfile
module H = Parse_tree_sitter_helpers
open AST_dockerfile_loc (* provides functions that end in '_loc' or '_tok' *)
module R = Tree_sitter_run.Raw_tree
module Token = Tree_sitter_run.Token

(*
   This is preferred for debugging since it raises Assert_failures where
   there are bugs. In production, it's best to avoid raising exceptions
   when possible.
*)
let strict = true

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* The 'extra' field of the environment. [text] is the input as read, before
   the preprocessing that tree-sitter parses, and [converters] are those of
   [text]. *)
type extra = {
  (* whether we're parsing a pattern or a program *)
  input_kind : AST_bash.input_kind;
  (* the current shell, which can change when encountering a SHELL directive *)
  shell : shell_compatibility;
  text : string;
  converters : Pos.bytepos_linecol_converters;
}

type env = extra H.env

let token = H.token
let str = H.str

(* The end of a token in the input *)
let end_bytepos (tok : tok) : int =
  Tok.bytepos_of_tok tok + String.length (Tok.content_of_tok tok)

let concat_tokens first_tok other_toks : string wrap =
  let tok = Tok.combine_toks first_tok other_toks in
  (Tok.content_of_tok tok, tok)

(* Tricky: insert newlines and blanks corresponding to Docker comments
   that were removed during parsing.
   For example:

     RUN a && \
       # comment
       b

   results in "a &&   b" if we concatenate the shell fragments naively.
   This results in a wrong location for "b". What we want is:
   - preserve the global byte offset count: if the backslash is gone,
     put it back or replace it by a space.
   - preserve the line numbering: insert a newline for each comment line
     that was ignored.

   In the end, we want something like "a && \\\n\\\n            b".
*)
let concat_shell_fragments first_tok other_toks : string wrap =
  let tok_opt =
    Tok.combine_sparse_toks ~ignorable_newline:"\\\n" ~ignorable_blank:' '
      first_tok other_toks
  in
  match tok_opt with
  (* TODO What should I do here *)
  | None -> failwith "concat of fake token"
  | Some tok -> (Tok.content_of_tok tok, tok)

(* TODO: This basic stuff should not exist here. Move it to Tok. *)
let opt_concat_tokens toks : string wrap option =
  match toks with
  | first_tok :: other_toks -> Some (concat_tokens first_tok other_toks)
  | [] -> None

(* TODO: This basic stuff should not exist here. Move it to Tok. *)
(* Requires at least one token, which must be guaranteed statically. *)
let unsafe_concat_tokens toks : string wrap =
  match opt_concat_tokens toks with
  | Some res -> res
  | None ->
      if strict then assert false
      else
        let s = "" in
        (s, Tok.unsafe_fake_tok s)

let concat_string_wraps ((_open, xs, _close) as x) =
  let tok = Tok.combine_bracket_contents x in
  let str = List_.map fst xs |> String.concat "" in
  (str, tok)

(*
   Collapse consecutive literal string fragments.

   This is useful to detect special fragments that otherwise could get split,
   such as the ellipsis for COPY/ADD that get split into "." and "..".
   This could also avoid complications during matching.
*)
let collapse_fragments ~(view_collapsible_fragment : 'a -> tok option)
    ~(reconstruct_collapsed_fragment : string wrap -> 'a) (fragments : 'a list)
    : 'a list =
  let concat toks tail =
    match toks with
    | [] -> tail
    | first :: others ->
        let tok = Tok.combine_toks first others in
        reconstruct_collapsed_fragment (Tok.content_of_tok tok, tok) :: tail
  in
  let rec simplify acc = function
    | [] -> concat (List.rev acc) []
    | x :: xs -> (
        match view_collapsible_fragment x with
        | None -> concat (List.rev acc) (x :: simplify [] xs)
        | Some tok -> simplify (tok :: acc) xs)
  in
  simplify [] fragments

let collapse_unquoted_fragments (fragments : docker_string_fragment list) :
    docker_string_fragment list =
  collapse_fragments
    ~view_collapsible_fragment:(function
      | Unquoted (_, tok) -> Some tok
      | _ -> None)
    ~reconstruct_collapsed_fragment:(fun s -> Unquoted s)
    fragments

(* Same as 'collapse_unquoted_fragments' but within a double-quoted string *)
let collapse_double_quoted_fragments
    (fragments : double_quoted_string_fragment list) :
    double_quoted_string_fragment list =
  collapse_fragments
    ~view_collapsible_fragment:(function
      | Dbl_string_content (_, tok) -> Some tok
      | _ -> None)
    ~reconstruct_collapsed_fragment:(fun s -> Dbl_string_content s)
    fragments

(* The shell of a program, by its file name: the POSIX shells, which the bash
   parser reads, are Sh *)
let shell_of_program (path : string) : shell_compatibility =
  match Filename.basename path with
  | _ when AST_generic_helpers.shell_interpreter path -> Sh
  | "cmd" -> Cmd
  | "powershell" -> Powershell
  | _ -> Other path

(* best effort to extract the name of the shell *)
let classify_shell ((_open, ar, _close) : string_array) :
    shell_compatibility option =
  let command =
    match ar with
    | Arr_string (_, (_, ("/usr/bin/env", _), _))
      :: Arr_string (_, (_, (name, _), _))
      :: _ ->
        Some name
    | Arr_string (_, (_, (path, _), _)) :: _ -> Some path
    | _ -> None
  in
  Option.map shell_of_program command

let is_metavar (env : env) (x : string wrap) =
  match env.extra.input_kind with
  | Pattern when AST_generic.is_metavar_name (fst x) -> true
  | _ -> false

(*
   Return the position of the first non-blank character, if any.
   This implementation turns out to be simpler than using Pcre.
*)
let find_nonblank (s : string) =
  let pos = ref 0 in
  try
    for i = 0 to String.length s - 1 do
      pos := i;
      match s.[i] with
      | ' '
      | '\t'
      | '\r'
      | '\n' ->
          ()
      | _ -> raise Exit
    done;
    None
  with
  | Exit -> Some !pos

let remove_blank_prefix (x : string wrap) : string wrap =
  let s, tok = x in
  match find_nonblank s with
  | None -> x
  | Some pos ->
      let _blanks, tok = Tok.split_tok_at_bytepos pos tok in
      (Tok.content_of_tok tok, tok)

(*****************************************************************************)
(* Dockerfile heredocs *)
(*****************************************************************************)
(*
   Dockerfile supports its own syntax for heredocs which is similar to
   the heredoc syntax supported by Bash.

   This syntax allows the user to pass multiline string templates
   instead of files for COPY or ADD. For the RUN instruction which executes
   a shell command, using a Dockerfile heredoc rather than a Bash heredoc
   avoids the use of backlashes at the end of each line.

   Other instructions (CMD, ...) don't support heredocs.

   The unquoted heredoc markers '<<XXX' and '<<-XXX' will substitute
   Docker variables set with ARG or --build-arg at build time.

   Quoted heredoc markers '<<"XXX"' and '<<-"XXX"' will block the expansion
   of build-time variables (ARG or --build-arg).
*)

(*****************************************************************************)
(* Parsing bash *)
(*****************************************************************************)

type ellipsis_or_bash =
  | Semgrep_ellipsis of tok
  | Semgrep_named_ellipsis of string wrap
  | Bash of shell_program option
  (* a script of another interpreter, which is not parsed *)
  | Interpreted_script of string

(* A plain ellipsis such as '...' (not e.g. '...;') is identified so
   that we can treat it as special dockerfile syntax rather than bash
   syntax.

   Alternatively, this can be done be extending the tree-sitter-dockerfile
   grammar.
*)
let is_plain_ellipsis =
  let rex = Pcre2_.regexp {|\A[ \t\r\n]*[.]{3}[ \t\r\n]*\z|} in
  fun s ->
    match Pcre2_.pmatch ~rex s with
    | Ok res -> res
    | Error _err -> false

(* A named ellipsis such as '$...ARGS'.
   See remarks for 'is_plain_ellipsis'. *)
let is_named_ellipsis =
  let rex =
    Pcre2_.regexp {|\A[ \t\r\n]*(\$[.]{3}[A-Z_][A-Z_0-9]*)[ \t\r\n]*\z|}
  in
  fun s ->
    match Pcre2_.pmatch ~rex s with
    | Ok res -> res
    | Error _err -> false

(* The shell program made of the fragments of an instruction, in the text
   of the Dockerfile or of the pattern. As in BuildKit, a continuation line
   keeps its leading blanks: the segment of each fragment after the first
   starts at the beginning of its line. The line continuations, comment lines and
   empty lines between the fragments, which Docker removes, are the gaps
   between the segments. *)
let fragments_source (env : env) (frags : tok list)
    (heredocs : Bash_source.segment list) : Bash_source.t =
  let { text; converters; _ } = env.extra in
  let segment (i : int) (tok : tok) : Bash_source.segment =
    let start = Tok.bytepos_of_tok tok in
    let end_ = end_bytepos tok in
    let start =
      if Int.equal i 0 then start
      else
        match String.rindex_from_opt text (start - 1) '\n' with
        | Some newline -> newline + 1
        | None -> 0
    in
    { start; end_ }
  in
  Bash_source.make ~file:env.file ~text ~converters
    ~segments:(Array.of_list (List.mapi segment frags @ heredocs))

(* The text of a here-document of an instruction that the shell reads after
   the command line, in the Dockerfile: from the newline that ends the
   command line through the terminator *)
let heredoc_input_segment (env : env) ((nl, _lines, end_) : CST.heredoc_block)
    : Bash_source.segment =
  {
    start = Tok.bytepos_of_tok (token env nl);
    end_ = end_bytepos (token env end_);
  }

(* The terminator of the last here-document of an instruction *)
let heredocs_end (env : env) (heredocs : CST.heredoc_block list) : tok option =
  List_.last_opt heredocs
  |> Option.map (fun ((_, _, end_) : CST.heredoc_block) -> token env end_)

(* The lines of the body of a here-document, which are the script of the
   instruction *)
let heredoc_script_segment (env : env)
    ((nl, _lines, end_) : CST.heredoc_block) : Bash_source.segment =
  {
    start = end_bytepos (token env nl);
    end_ = Tok.bytepos_of_tok (token env end_);
  }

(* What BuildKit runs for a RUN with here-documents (dockerfile2llb's
   dispatchRun): when the command line is one here-document, as 'RUN <<EOT'
   or 'RUN 3<<EOT', its body, by the interpreter of its '#!' line if it has
   one, else by the shell; otherwise the command line and the bodies, which
   are here-documents of the shell. *)
type heredoc_role =
  (* the bodies are the input of the commands of the command line *)
  | Input
  (* the body is the script of the instruction's shell, which is then the
     program of the instruction; a shell of the command line that reads
     its script from a here-document, as 'RUN <<EOT bash', reads it as a
     here-document of the program (Bash_to_generic) *)
  | Script of CST.heredoc_block
  (* the body is a script of the interpreter of its '#!' line *)
  | Interpreted of string

(* The program of the '#!' line that starts a script, if any: its first
   word or, for '#!/usr/bin/env [OPTION]... [NAME=VALUE]... PROGRAM', the
   program *)
let shebang_program (body : string) : string option =
  match String.starts_with ~prefix:"#!" body with
  | false -> None
  | true ->
      let line =
        match String.index_opt body '\n' with
        | Some newline -> String.sub body 2 (newline - 2)
        | None -> String.sub body 2 (String.length body - 2)
      in
      let words =
        String.map (fun (c : char) -> if Char.equal c '\t' then ' ' else c) line
        |> String.split_on_char ' '
        |> List.filter (fun (word : string) -> not (String.equal word ""))
      in
      let program =
        match words with
        | env :: args when String.equal (Filename.basename env) "env" ->
            List.find_opt
              (fun (word : string) ->
                not
                  (String.starts_with ~prefix:"-" word
                  || String.contains word '='))
              args
        | program :: _ -> Some program
        | [] -> None
      in
      Some (Option.value ~default:"" program)

(* The text of the body of a here-document, without the leading tabs of its
   lines for '<<-' *)
let heredoc_body (env : env) (op : Bash_token.redir_operator)
    (block : CST.heredoc_block) : string =
  let { start; end_ } : Bash_source.segment =
    heredoc_script_segment env block
  in
  let body = String.sub env.extra.text start (end_ - start) in
  match op with
  | DashHdoc -> String_.lstrip_tabs_of_lines ~first_line:true body
  | _ -> body

(* The role of the here-documents [heredocs] of an instruction whose command
   line is [command_line] *)
let heredoc_role (env : env) (command_line : AST_bash.file)
    (heredocs : CST.heredoc_block list) : heredoc_role =
  let is_heredoc (redir : AST_bash.redirect) : bool =
    match redir.op with
    | Hdoc
    | DashHdoc ->
        true
    | _ -> false
  in
  let plain (st : AST_bash.stmt) : bool =
    not (st.negated || st.background || st.coprocess || st.disown)
  in
  match (command_line.stmts, heredocs) with
  | [ ({ cmd = None; redirs = [ redir ]; _ } as st) ], [ block ]
    when plain st && is_heredoc redir -> (
      match shebang_program (heredoc_body env redir.op block) with
      | None -> Script block
      | Some program -> (
          match shell_of_program program with
          | Sh -> Script block
          | Cmd
          | Powershell
          | Other _ ->
              Interpreted program))
  | _ -> Input

(* A shell pattern, which must parse without error. *)
let parse_shell_pattern (src : Bash_source.t) : AST_bash.file option =
  match Parse_bash.parse_source Pattern src with
  | pattern, [] -> Some pattern
  | _, _ :: _ -> None

(* The shell program of a target keeps the statements that parse, as the
   rest of the Dockerfile does, and its errors are those of the target. *)
let parse_shell (env : env) (src : Bash_source.t) : shell_program option =
  match env.extra.input_kind with
  | Pattern ->
      parse_shell_pattern src
      |> Option.map (fun (program : AST_bash.file) ->
             { source = src; program; errors = [] })
  | Program -> (
      match Parse_bash.parse_source Program src with
      | { stmts = [] }, [] -> None
      | program, errors -> Some { source = src; program; errors })

let parse_bash (env : env) (frags : tok list)
    (heredocs : CST.heredoc_block list) shell_cmd : ellipsis_or_bash =
  let { input_kind; _ } = env.extra in
  let contents, tok = shell_cmd in
  match input_kind with
  | Pattern when is_plain_ellipsis contents -> Semgrep_ellipsis (snd shell_cmd)
  | Pattern when is_named_ellipsis contents ->
      Semgrep_named_ellipsis (String.trim contents, tok)
  | Pattern
  | Program -> (
      let segments = List_.map (heredoc_input_segment env) heredocs in
      let command_line =
        parse_shell env (fragments_source env frags segments)
      in
      match (command_line, heredocs) with
      | None, _
      | Some _, [] ->
          Bash command_line
      | Some { program; errors; _ }, _ :: _ -> (
          match heredoc_role env program heredocs with
          | Input -> Bash command_line
          | Interpreted program -> Interpreted_script program
          | Script block ->
              let script =
                Bash_source.make ~file:env.file ~text:env.extra.text
                  ~converters:env.extra.converters
                  ~segments:[| heredoc_script_segment env block |]
              in
              Bash
                (parse_shell env script
                |> Option.map (fun (script : shell_program) ->
                       { script with errors = errors @ script.errors }))))

(*****************************************************************************)
(* Boilerplate converter *)
(*****************************************************************************)

(*
   $FOO or ${FOO} expansion of a variable passed at docker build time.

   The scope of an ARG is a stage, i.e. the section between a FROM instruction
   and the next FROM instruction or the end of the file.

   The braceless syntax $FOO, like we do for Bash, is co-opted for opengrep
   metavariables when parsing an opengrep pattern. In a pattern, ${FOO}
   is the expansion of the FOO argument while ${$FOO} is the expansion
   of any argument represented by the metavariable $FOO.
*)
let expansion (env : env) ((v1, v2) : CST.expansion) : docker_string_fragment =
  let dollar = token env v1 (* "$" *) in
  match v2 with
  | `Var tok -> (
      let name = str env tok (* pattern [a-zA-Z][a-zA-Z0-9_]* *) in
      let mv_tok = Tok.combine_toks dollar [ snd name ] in
      let mv_s = Tok.content_of_tok mv_tok in
      match env.extra.input_kind with
      | Pattern when AST_generic.is_metavar_name mv_s ->
          Frag_semgrep_metavar (mv_s, mv_tok)
      | _ ->
          let loc = (dollar, wrap_tok name) in
          Expansion (loc, Expand_var name))
  | `Imm_tok_lcurl_imm_tok_pat_8713919_imm_tok_rcurl (v1, v2, v3) ->
      let _open = token env v1 (* "{" *) in
      let var_or_mv = str env v2 (* pattern [^\}]+ *) in
      let name, _tok = var_or_mv in
      let expansion =
        match env.extra.input_kind with
        | Pattern when AST_generic.is_metavar_name name ->
            Expand_semgrep_metavar var_or_mv
        | _ -> Expand_var var_or_mv
      in
      let close = token env v3 (* "}" *) in
      let loc = (dollar, close) in
      Expansion (loc, expansion)

let double_quoted_expansion (env : env) (x : CST.expansion) :
    double_quoted_string_fragment =
  match expansion env x with
  | Frag_semgrep_metavar x -> Dbl_frag_semgrep_metavar x
  | Expansion x -> Dbl_expansion x
  | _ -> assert false

let param (env : env) ((v1, v2, v3, v4) : CST.param) : param =
  let dashdash = token env v1 (* "--" *) in
  let key = str env v2 (* pattern [a-z][-a-z]* *) in
  let equal = token env v3 (* "=" *) in
  let value = str env v4 (* pattern [^\s]+ *) in
  let loc = (dashdash, snd value) in
  (loc, (dashdash, key, equal, value))

let flag_param (env : env) ((v1, v2) : CST.flag_param) : copy_param =
  let dashdash = token env v1 (* "--" *) in
  let name = str env v2 (* pattern [a-z][-a-z]* *) in
  let loc = (dashdash, snd name) in
  CopyFlag (loc, (dashdash, name))

let copy_or_add_param (env : env) x : copy_param =
  match x with
  | `Param x -> CopyParam (param env x)
  | `Flag_param x -> flag_param env x

let expose_port (env : env) (x : CST.expose_port) : expose_port =
  match x with
  | `Semg_ellips tok -> Expose_semgrep_ellipsis (token env tok (* "..." *))
  | `Pat_e0f3805_opt_choice_SLAS (v1, v2) ->
      let port_tok = token env v1 (* pattern \d+(-\d+)? *) in
      let protocol =
        match v2 with
        | Some x ->
            let tok =
              match x with
              | `SLAS_ce91595 tok -> token env tok (* "/tcp" *)
              | `SLAS_c773c8d tok -> token env tok (* "/udp" *)
            in
            Some (Tok.content_of_tok tok, tok)
        | None -> None
      in
      let port_num = port_tok |> Tok.content_of_tok in
      Expose_port ((port_num, port_tok), protocol)

let image_tag (env : env) ((v1, v2) : CST.image_tag) : tok * docker_string =
  let colon = token env v1 (* ":" *) in
  let tag =
    match v2 with
    | [] ->
        let loc = (colon, colon) in
        (loc, [])
    | fragments ->
        let fragments =
          fragments
          |> List_.map (fun x ->
                 match x with
                 | `Imm_tok_pat_bcfc287 tok ->
                     Unquoted (str env tok (* pattern [^@\s\$]+ *))
                 | `Imme_expa x -> expansion env x)
          |> collapse_unquoted_fragments
        in
        let loc = Tok_range.of_list docker_string_fragment_loc fragments in
        (loc, fragments)
  in
  (colon, tag)

let image_digest (env : env) ((v1, v2) : CST.image_digest) : tok * docker_string
    =
  let at = token env v1 (* "@" *) in
  let digest =
    match v2 with
    | [] ->
        let loc = (at, at) in
        (loc, [])
    | fragments ->
        let fragments =
          fragments
          |> List_.map (fun x ->
                 match x with
                 | `Imm_tok_pat_d2727a0 tok ->
                     Unquoted (str env tok (* pattern [a-zA-Z0-9:]+ *))
                 | `Imme_expa x -> expansion env x)
          |> collapse_unquoted_fragments
        in
        let loc = Tok_range.of_list docker_string_fragment_loc fragments in
        (loc, fragments)
  in
  (at, digest)

let image_name (env : env) ((x, xs) : CST.image_name) =
  let first_fragment =
    match x with
    | `Pat_8165e5f tok -> Unquoted (str env tok (* pattern [^@:\s\$-]+ *))
    | `Expa x -> expansion env x
  in
  let fragments =
    xs
    |> List_.map (fun x ->
           match x with
           | `Imm_tok_pat_2b37705 tok ->
               Unquoted (str env tok (* pattern [^@:\s\$]+ *))
           | `Imme_expa x -> expansion env x)
  in
  let fragments = first_fragment :: fragments |> collapse_unquoted_fragments in
  let loc = Tok_range.of_list docker_string_fragment_loc fragments in
  (loc, fragments)

let image_alias (env : env) ((x, xs) : CST.image_alias) : docker_string =
  let first_fragment =
    match x with
    | `Pat_9a14b5c tok -> Unquoted (str env tok)
    | `Expa x -> expansion env x
  in
  let other_fragments =
    xs
    |> List_.map (fun x ->
           match x with
           | `Imm_tok_pat_9a14b5c tok ->
               Unquoted (str env tok (* pattern [-a-zA-Z0-9_]+ *))
           | `Imme_expa x -> expansion env x)
  in
  let fragments =
    first_fragment :: other_fragments |> collapse_unquoted_fragments
  in
  let loc = Tok_range.of_list docker_string_fragment_loc fragments in
  (loc, fragments)

let immediate_user_name_or_group_fragment (env : env)
    (x : CST.immediate_user_name_or_group_fragment) : docker_string_fragment =
  match x with
  | `Imm_tok_pat_7642c4f tok ->
      Unquoted (str env tok (* pattern ([a-zA-Z][-a-zA-Z0-9_]*|[0-9]+) *))
  | `Imme_expa x -> expansion env x

let immediate_user_name_or_group (env : env)
    (xs : CST.immediate_user_name_or_group) : docker_string =
  let fragments = List_.map (immediate_user_name_or_group_fragment env) xs in
  let loc = Tok_range.of_list docker_string_fragment_loc fragments in
  (loc, fragments)

let user_name_or_group (env : env) ((x, xs) : CST.user_name_or_group) :
    docker_string =
  let head =
    match x with
    | `Pat_05444c2 tok -> Unquoted (str env tok)
    | `Expa x -> expansion env x
  in
  let tail = List_.map (immediate_user_name_or_group_fragment env) xs in
  let fragments = head :: tail |> collapse_unquoted_fragments in
  let loc = Tok_range.of_list docker_string_fragment_loc fragments in
  (loc, fragments)

let unquoted_string (env : env) (xs : CST.unquoted_string) : docker_string =
  let fragments =
    List_.map
      (fun x ->
        match x with
        | `Imm_tok_pat_9f6bbb9 tok ->
            Unquoted (str env tok (* pattern "[^\\s\\n\\\"\\\\\\$]+" *))
        | `Imm_tok_bsla tok -> Unquoted (str env tok (* "\\ " *))
        | `Imme_expa x -> expansion env x)
      xs
    |> collapse_unquoted_fragments
  in
  let loc = Tok_range.of_list docker_string_fragment_loc fragments in
  (loc, fragments)

(*
   Union of different types that represent fragments of strings.
   The first fragment typically uses a different regexp than the
   following fragments, and it's different from one instruction to another.
   All these simple string fragments end up being treated the same.
*)
type generic_path_fragment =
  [ `Pat_9873c86 of Token.t (* pattern [^-\s\$<] *)
  | `Pat_0851d06 of Token.t (* pattern <[^-\s\$<] *)
  | `Pat_a667757 of Token.t (* pattern <[^<] *)
  | `Imm_tok_pat_0c7fc22 of Token.t (* pattern [^\s\$]+ *)
  | `Expa of CST.expansion (* = imm_expansion = Token.t * expansion_body *)
  | `Imme_expa of CST.expansion ]

type generic_path = generic_path_fragment * generic_path_fragment list

let docker_string_fragment env (x : generic_path_fragment) :
    docker_string_fragment =
  match x with
  | `Pat_9873c86 tok
  | `Pat_0851d06 tok
  | `Pat_a667757 tok
  | `Imm_tok_pat_0c7fc22 tok ->
      Unquoted (str env tok)
  | `Expa x
  | `Imme_expa x ->
      expansion env x

let generic_path (env : env) ((v1, v2) : generic_path) :
    docker_string_fragment list =
  let first_fragment = docker_string_fragment env v1 in
  let more_fragments = List_.map (docker_string_fragment env) v2 in
  first_fragment :: more_fragments |> collapse_unquoted_fragments

let generic_path_or_ellipsis (env : env) (x : generic_path) : str_or_ellipsis =
  match (env.extra.input_kind, generic_path env x) with
  | Pattern, [ Unquoted ("...", tok) ] -> Str_semgrep_ellipsis tok
  | _, fragments ->
      let loc = Tok_range.of_list docker_string_fragment_loc fragments in
      Str_str (loc, fragments)

let path (env : env) (x : CST.path) : docker_string =
  let fragments = generic_path env (x :> generic_path) in
  let loc = Tok_range.of_list docker_string_fragment_loc fragments in
  (loc, fragments)

let path_with_heredoc_but_ignore_heredoc (env : env) (x : CST.path_with_heredoc)
    : docker_string option =
  match x with
  | `Here_marker _heredoc_marker -> None
  | `Choice_pat_9873c86_rep_choice_imm_tok_pat_0c7fc22 x ->
      let fragments = generic_path env (x :> generic_path) in
      let loc = Tok_range.of_list docker_string_fragment_loc fragments in
      Some (loc, fragments)

let assemble_heredoc_template (env : env) (opening : Token.t)
    ((_heredoc_nl, v2, closing) : CST.heredoc_block) : heredoc_template =
  let opening = (* heredoc_nl *) token env opening in
  let closing = (* heredoc_end *) token env closing in
  let fragments =
    v2
    |> List_.map (fun (v1, v2) ->
           let v1 = (* heredoc_line *) token env v1 in
           let v2 = (* "\n" *) token env v2 in
           Tok.combine_toks v1 [ v2 ])
  in
  let body : string wrap =
    match fragments with
    | [] -> ("", closing)
    | x :: xs ->
        let tok = Tok.combine_toks x xs in
        (Tok.content_of_tok tok, tok)
  in
  { opening; closing; body }

let path_with_heredoc_or_ellipsis (env : env) (x : CST.path_with_heredoc)
    (take_heredoc_body : unit -> CST.heredoc_block option) :
    str_or_ellipsis option =
  match x with
  | `Here_marker heredoc_marker -> (
      match take_heredoc_body () with
      | Some x ->
          Some (Str_template (assemble_heredoc_template env heredoc_marker x))
      | None -> None)
  | `Choice_pat_9873c86_rep_choice_imm_tok_pat_0c7fc22 x ->
      Some (generic_path_or_ellipsis env (x :> generic_path))

(*
   Some of the src_paths are the start of a heredoc and they should be
   attached with the next heredoc body in the list.
   If there's a mismatch between the number of heredoc openings and
   heredoc bodies, the half-missing heredocs are dropped silently.
*)
let reattach_heredoc_bodies env
    (src_paths : (CST.path_with_heredoc * Token.t) list)
    (heredoc_bodies : CST.heredoc_block list) : path_or_ellipsis list =
  let queue = ref heredoc_bodies in
  let take_heredoc_body () =
    match !queue with
    | [] -> None
    | x :: xs ->
        queue := xs;
        Some x
  in
  (* Assume that 'List.filter_map' proceeds from left-to-right *)
  src_paths
  |> List_.filter_map (fun ((v1 : CST.path_with_heredoc), _blank) ->
         path_with_heredoc_or_ellipsis env v1 take_heredoc_body)

let stopsignal_value (env : env) ((x, xs) : CST.stopsignal_value) :
    docker_string =
  let first_fragment =
    match x with
    | `Pat_441cd81 tok -> Unquoted (str env tok)
    | `Expa x -> expansion env x
  in
  let other_fragments =
    List_.map
      (fun x ->
        match x with
        | `Imm_tok_pat_441cd81 tok ->
            Unquoted (str env tok (* pattern [A-Z0-9]+ *))
        | `Imme_expa x -> expansion env x)
      xs
  in
  let fragments =
    first_fragment :: other_fragments |> collapse_unquoted_fragments
  in
  let loc = Tok_range.of_list docker_string_fragment_loc fragments in
  (loc, fragments)

let double_quoted_string (env : env) ((v1, v2, v3) : CST.double_quoted_string) :
    docker_string_fragment =
  let open_ = str env v1 (* "\"" *) in
  let contents =
    List_.map
      (fun x ->
        match x with
        | `Imm_tok_pat_589b0f8 tok ->
            let s = str env tok (* pattern "[^\"\\n\\\\\\$]+" *) in
            Dbl_string_content s
        | `Double_quoted_esc_seq tok ->
            (* TODO: provide unescaped version *)
            let s = str env tok (* escape_sequence *) in
            Dbl_string_content s
        | `BSLASH tok ->
            let s = str env tok in
            Dbl_string_content s (* lone, unescaped backslash *)
        | `Imme_expa x -> double_quoted_expansion env x)
      v2
  in
  let close = str env v3 (* "\"" *) in
  let loc = (wrap_tok open_, wrap_tok close) in
  let fragments = collapse_double_quoted_fragments contents in
  Double_quoted (loc, (wrap_tok open_, fragments, wrap_tok close))

let single_quoted_string (env : env) ((v1, v2, v3) : CST.single_quoted_string) :
    docker_string_fragment =
  let open_ = token env v1 (* "'" *) in
  let contents =
    List_.map
      (fun x ->
        match x with
        | `Imm_tok_pat_0ab9261 tok -> str env tok (* literal characters *)
        | `Single_quoted_esc_seq tok ->
            (* TODO: provide unescaped version *)
            str env tok (* single_quoted_escape_sequence *)
        | `BSLASH tok -> str env tok (* lone, unescaped backslash *))
      v2
  in
  let close = token env v3 (* "'" *) in
  let contents = concat_string_wraps (open_, contents, close) in
  let loc = (open_, close) in
  Single_quoted (loc, (open_, contents, close))

(* The text of a shell fragment is that of the input from its first token
   to its last, with the blanks between them, which tree-sitter skips. *)
let shell_fragment (env : env) (xs : CST.shell_fragment) : tok =
  let toks =
    List_.map
      (fun x ->
        match x with
        | `Here_marker_pat_ea34a52 (v1, _v2) -> token env v1
        | `Pat_b1120d3 tok
        | `Pat_7f1e397 tok
        | `Pat_eda9032 tok
        | `Pat_a667757 tok ->
            token env tok)
      xs
  in
  match (toks, List_.last_opt toks) with
  | first :: _, Some last when Tok.is_origintok first && Tok.is_origintok last
    ->
      let start = Tok.bytepos_of_tok first in
      let end_ = end_bytepos last in
      Tok.rewrap_str (String.sub env.extra.text start (end_ - start)) first
  | _ -> unsafe_concat_tokens toks |> snd

let image_spec (env : env) ((v1, v2, v3) : CST.image_spec) : image_spec =
  let name = image_name env v1 in
  let tag =
    match v2 with
    | Some x -> Some (image_tag env x)
    | None -> None
  in
  let digest =
    match v3 with
    | Some x -> Some (image_digest env x)
    | None -> None
  in
  let loc =
    let start = docker_string_loc name in
    let end_ = start in
    let end_ =
      match tag with
      | None -> end_
      | Some (_colon, x) -> docker_string_loc x
    in
    let end_ =
      match digest with
      | None -> end_
      | Some (_at, x) -> docker_string_loc x
    in
    Tok_range.range start end_
  in
  { loc; name; tag; digest }

let array_element (env : env) (x : CST.array_element) : array_elt =
  match x with
  | `Json_str (v1, v2, v3) ->
      let open_ = token env v1 (* "\"" *) in
      let contents =
        List_.map
          (fun x ->
            match x with
            | `Imm_tok_pat_3a2a380 tok -> str env tok (* literal characters *)
            | `Json_esc_seq tok ->
                (* TODO: produce also an unescaped version *)
                str env tok (* JSON escape sequence *))
          v2
      in
      let close = token env v3 (* "\"" *) in
      let contents = concat_string_wraps (open_, contents, close) in
      let loc = (open_, close) in
      Arr_string (loc, (open_, contents, close))
  | `Semg_ellips tok -> Arr_ellipsis (token env tok)
  | `Semg_meta tok -> Arr_metavar (str env tok)

let string (env : env) (x : CST.anon_choice_double_quoted_str_6156383) :
    docker_string =
  (* TODO: fix the tree-sitter-dockerfile grammar so that it accepts
     multifragment strings such as a'b'$C"d$E" *)
  match x with
  | `Double_quoted_str x ->
      let fragment = double_quoted_string env x in
      (docker_string_fragment_loc fragment, [ fragment ])
  | `Single_quoted_str x ->
      let fragment = single_quoted_string env x in
      (docker_string_fragment_loc fragment, [ fragment ])
  | `Unqu_str x -> unquoted_string env x

let json_string_array (env : env) ((v1, v2, v3) : CST.json_string_array) :
    Tok_range.t * string_array =
  let open_ = token env v1 (* "[" *) in
  let argv =
    match v2 with
    | Some (v1, v2) ->
        let x0 = array_element env v1 in
        let xs =
          List_.map
            (fun (v1, v2) ->
              let _comma = token env v1 (* "," *) in
              let arg = array_element env v2 in
              arg)
            v2
        in
        x0 :: xs
    | None -> []
  in
  let close = token env v3 (* "]" *) in
  let loc = (open_, close) in
  (loc, (open_, argv, close))

let env_pair (env : env) (x : CST.env_pair) : env_pair =
  match x with
  | `Semg_ellips tok -> Env_semgrep_ellipsis (token env tok (* "..." *))
  | `Env_key_imm_tok_eq_opt_choice_double_quoted_str (v1, v2, v3) ->
      let k =
        Ident (str env v1 (* pattern [a-zA-Z][a-zA-Z0-9_]*[a-zA-Z0-9] *))
      in
      let eq = token env v2 (* "=" *) in
      let v =
        match v3 with
        | None ->
            (* the empty token gives us the correct location which we need
               even if we returned an empty list of fragments. *)
            let tok = Tok.empty_tok_after eq in
            let loc = (tok, tok) in
            (loc, [ Unquoted (Tok.content_of_tok tok, tok) ])
        | Some x -> string env x
      in
      let loc = ident_or_metavar_loc k in
      Env_pair (loc, k, eq, v)

let spaced_env_pair (env : env) ((v1, v2, v3) : CST.spaced_env_pair) : env_pair
    =
  let k = Ident (str env v1 (* pattern [a-zA-Z][a-zA-Z0-9_]*[a-zA-Z0-9] *)) in
  let blank = token env v2 (* pattern \s+ *) in
  let value_element_fragments (xs : CST.env_value_element) =
    List_.map
      (fun x ->
        match x with
        | `Double_quoted_str x -> double_quoted_string env x
        | `Single_quoted_str x -> single_quoted_string env x
        | `Pat_9f6bbb9 tok -> Unquoted (str env tok)
        | `BSLASHSPACE tok -> Unquoted (str env tok)
        | `Expa x -> expansion env x)
      xs
  in
  let v =
    match v3 with
    | `Double_quoted_str x ->
        let frag = double_quoted_string env x in
        (docker_string_fragment_loc frag, [ frag ])
    | `Single_quoted_str x ->
        let frag = single_quoted_string env x in
        (docker_string_fragment_loc frag, [ frag ])
    | `Unqu_str x -> unquoted_string env x
    | `Opt_choice_double_quoted_str_rep1_requ_line_cont_opt_env_value_elem
        (opt_first, continuations) ->
        let first_fragments =
          match opt_first with
          | None -> []
          | Some x -> snd (string env x)
        in
        let cont_fragments =
          List.concat_map
            (fun (_line_cont, opt_v) ->
              match opt_v with
              | None -> []
              | Some xs -> value_element_fragments xs)
            continuations
        in
        let fragments =
          (first_fragments @ cont_fragments) |> collapse_unquoted_fragments
        in
        let loc = Tok_range.of_list docker_string_fragment_loc fragments in
        (loc, fragments)
  in
  let loc = ident_or_metavar_loc k in
  Env_pair (loc, k, blank, v)

let label_pair (env : env) (x : CST.label_pair) : label_pair =
  match x with
  | `Semg_ellips tok -> Label_semgrep_ellipsis (token env tok (* "..." *))
  | `Choice_semg_meta_imm_tok_eq_choice_double_quoted_str (v1, v2, v3) ->
      let key : key_or_metavar =
        match v1 with
        | `Semg_meta tok ->
            Semgrep_metavar (str env tok (* pattern \$[A-Z_][A-Z_0-9]* *))
        | `Pat_f266d6a tok ->
            Key (Unquoted (str env tok (* pattern [-a-zA-Z0-9\._:]+ *)))
        | `Double_quoted_str x -> Key (double_quoted_string env x)
        | `Single_quoted_str x -> Key (single_quoted_string env x)
      in
      let eq = token env v2 (* "=" *) in
      let value = string env v3 in
      let loc = key_or_metavar_loc key in
      Label_pair (loc, key, eq, value)

let spaced_label_pair (env : env) ((v1, v2, v3) : CST.spaced_label_pair) :
    label_pair =
  let key = Key (Unquoted (str env v1 (* pattern [-a-zA-Z0-9\._:]+ *))) in
  let blank = token env v2 (* pattern \s+ *) in
  let value : docker_string =
    match v3 with
    | `Semg_meta tok ->
        let tok = token env tok in
        ((tok, tok), [ Frag_semgrep_metavar (Tok.content_of_tok tok, tok) ])
    | `Double_quoted_str x ->
        let fragment = double_quoted_string env x in
        (docker_string_fragment_loc fragment, [ fragment ])
    | `Single_quoted_str x ->
        let fragment = single_quoted_string env x in
        (docker_string_fragment_loc fragment, [ fragment ])
    | `Unqu_str x -> unquoted_string env x
  in
  let loc = key_or_metavar_loc key in
  Label_pair (loc, key, blank, value)

let shell_command (env : env) (heredocs : CST.heredoc_block list)
    (x : CST.shell_command) =
  match x with
  | `Semg_ellips tok -> Command_semgrep_ellipsis (token env tok)
  | `Shell_frag_rep_requ_line_cont_shell_frag (v1, v2) -> (
      (* Stitch back the fragments together, then parse using the correct
         shell language. *)
      let first_frag = shell_fragment env v1 in
      let continued_frags =
        v2
        |> List_.map (fun (v1, v2) ->
               (* dockerfile's line continuation character without \n *)
               (token env v1, shell_fragment env v2))
      in
      let more_frags =
        continued_frags
        |> List_.map (fun (dockerfile_line_cont, shell_frag) ->
               (* Keep the line continuation so as to preserve the original
                  locations when parsing the shell command.

                  Warning: dockerfile line continuation character may be different
                  than '\'. Since we reinject a line continuation into
                  the shell code to preserve locations, we must ensure that
                  we inject a backslash, not whatever dockerfile is using.
               *)
               let shell_line_cont =
                 (* we would omit this if it weren't for preserving
                    line numbers *)
                 Tok.rewrap_str "\\\n" dockerfile_line_cont
               in
               [ shell_line_cont; shell_frag ])
        |> List_.flatten
      in
      let raw_shell_code = concat_shell_fragments first_frag more_frags in
      let frags = first_frag :: List_.map snd continued_frags in
      match env.extra.shell with
      | Sh -> (
          match parse_bash env frags heredocs raw_shell_code with
          | Semgrep_ellipsis tok -> Command_semgrep_ellipsis tok
          | Semgrep_named_ellipsis x -> Command_semgrep_named_ellipsis x
          | Bash (Some shell_program) ->
              let start, end_ = wrap_loc raw_shell_code in
              Sh_command
                ( (start, Option.value ~default:end_ (heredocs_end env heredocs)),
                  shell_program )
          | Bash None -> Other_shell_command (Sh, raw_shell_code)
          | Interpreted_script program ->
              Other_shell_command (Other program, raw_shell_code))
      | (Cmd | Powershell | Other _) as shell ->
          Other_shell_command (shell, raw_shell_code))

let command (env : env) (heredocs : CST.heredoc_block list)
    (x : CST.anon_choice_json_str_array_0106ace) =
  match x with
  | `Json_str_array x ->
      let loc, ar = json_string_array env x in
      Argv (loc, ar)
  | `Shell_cmd x -> shell_command env heredocs x

let mount_param_param (env : env) ((v1, v2, v3) : CST.mount_param_param) =
  let key = str env v1 in
  let _eq = token env v2 in
  let value = str env v3 in
  let loc = (snd key, snd value) in
  (loc, key, value)

let rec unsafe_list_last = function
  | [] -> assert false
  | [ x ] -> x
  | _ :: xs -> unsafe_list_last xs

let mount_param (env : env) ((v1, v2, v3, v4, v5) : CST.mount_param) =
  let start = (* "--" *) token env v1 in
  let mount = str env v2 in
  let _eq = token env v3 in
  let param1 = mount_param_param env v4 in
  let params =
    List_.map
      (fun (v1, v2) ->
        let _comma = token env v1 in
        let kv = mount_param_param env v2 in
        kv)
      v5
  in
  let params = param1 :: params in
  let (_, end_), _k, _v = unsafe_list_last params in
  let loc = (start, end_) in
  Mount_param (loc, mount, params)

let runlike_instruction (env : env) name params cmd
    (heredocs : CST.heredoc_block list) =
  let name = str env name (* RUN, CMD, ... *) in
  let params =
    List_.map
      (fun x ->
        match x with
        | `Param x -> Param (param env x)
        | `Mount_param x -> mount_param env x)
      params
  in
  let cmd = command env heredocs cmd in
  let _, end_ = command_loc cmd in
  (* the instruction ends with the terminator of its last here-document *)
  let end_ = Option.value ~default:end_ (heredocs_end env heredocs) in
  let loc = (wrap_tok name, end_) in
  (loc, name, params, cmd)

let add_or_copy (env : env) (v1, v2, src_paths, v4, heredoc_bodies) :
    add_or_copy =
  let name = str env v1 in
  let param = List_.map (copy_or_add_param env) v2 in
  let src = reattach_heredoc_bodies env src_paths heredoc_bodies in
  (* heredocs are not allowed as the destination file name *)
  let dst =
    match path_with_heredoc_but_ignore_heredoc env v4 with
    | Some x -> x
    | None ->
        (* TODO: at least report the location of the syntax error *)
        failwith
          "syntax error: heredocs are not allowed as the destination file name \
           in a COPY or ADD instruction"
  in
  let loc = (wrap_tok name, docker_string_loc dst |> snd) in
  (loc, name, param, src, dst)

let rec instruction (env : env) (x : CST.instruction) : env * instruction =
  match x with
  | `Semg_ellips tok -> (* "..." *) (env, Instr_semgrep_ellipsis (token env tok))
  | `Semg_meta tok ->
      (* pattern \$[A-Z_][A-Z_0-9]* *)
      (env, Instr_semgrep_metavar (str env tok))
  | `Choice_from_inst x -> (
      match x with
      | `From_inst (v1, v2, v3, v4) ->
          let name = str env v1 (* pattern [fF][rR][oO][mM] *) in
          let loc =
            let tok = snd name in
            (tok, tok)
          in
          let param, loc =
            match v2 with
            | Some x ->
                let param = param env x in
                (Some param, Tok_range.range loc (param_loc param))
            | None -> (None, loc)
          in
          let image_spec = image_spec env v3 in
          let loc = Tok_range.range loc (image_spec_loc image_spec) in
          let alias, loc =
            match v4 with
            | Some (v1, v2) ->
                let as_ = token env v1 (* pattern [aA][sS] *) in
                let alias = image_alias env v2 in
                ( Some (as_, alias),
                  Tok_range.union loc (docker_string_loc alias) )
            | None -> (None, loc)
          in
          (env, From (loc, name, param, image_spec, alias))
      | `Run_inst (v1, v2, v3, v4) ->
          let loc, name, params, cmd =
            runlike_instruction (env : env) v1 v2 v3 v4
          in
          (env, Run (loc, name, params, cmd))
      | `Cmd_inst (v1, v2) ->
          let loc, name, params, cmd =
            runlike_instruction (env : env) v1 [] v2 []
          in
          (env, Cmd (loc, name, params, cmd))
      | `Label_inst (v1, v2) ->
          let name = str env v1 (* pattern [lL][aA][bB][eE][lL] *) in
          let pairs =
            match v2 with
            | `Rep1_label_pair xs -> List_.map (label_pair env) xs
            | `Spaced_label_pair x -> [ spaced_label_pair env x ]
          in
          let loc = Tok_range.of_list label_pair_loc pairs in
          let loc = Tok_range.extend loc (snd name) in
          (env, Label (loc, name, pairs))
      | `Expose_inst (v1, v2) ->
          let name = str env v1 (* pattern [eE][xX][pP][oO][sS][eE] *) in
          let port_protos =
            List_.map
              (fun x ->
                match x with
                | `Expose_port x -> expose_port env x
                | `Expa x -> Expose_fragment (expansion env x))
              v2
          in
          let _, end_ = Tok_range.of_list expose_port_loc port_protos in
          let loc = (wrap_tok name, end_) in
          (env, Expose (loc, name, port_protos))
      | `Env_inst (v1, v2) ->
          let name = str env v1 (* pattern [eE][nN][vV] *) in
          let pairs =
            match v2 with
            | `Rep1_env_pair xs -> List_.map (env_pair env) xs
            | `Spaced_env_pair x -> [ spaced_env_pair env x ]
          in
          let _, end_ = Tok_range.of_list env_pair_loc pairs in
          let loc = (wrap_tok name, end_) in
          (env, Env (loc, name, pairs))
      | `Add_inst x -> (env, Add (add_or_copy env x))
      | `Copy_inst x ->
          (*
             COPY is the same as ADD but with less magic in the interpretation
             of the arguments.
             See https://docs.docker.com/develop/develop-images/dockerfile_best-practices/#add-or-copy
          *)
          (env, Copy (add_or_copy env x))
      | `Entr_inst (v1, v2) ->
          let loc, name, _params, cmd =
            runlike_instruction (env : env) v1 [] v2 []
          in
          (env, Entrypoint (loc, name, cmd))
      | `Volume_inst (v1, v2) ->
          let name = str env v1 (* pattern [vV][oO][lL][uU][mM][eE] *) in
          let args =
            match v2 with
            | `Json_str_array x ->
                let loc, ar = json_string_array env x in
                Array (loc, ar)
            | `Path_rep_non_nl_whit_path (v1, v2) ->
                let path0 = generic_path_or_ellipsis env (v1 :> generic_path) in
                let paths =
                  List_.map
                    (fun (v1, v2) ->
                      let _blank = token env v1 (* pattern [\t ]+ *) in
                      generic_path_or_ellipsis env (v2 :> generic_path))
                    v2
                in
                let paths = path0 :: paths in
                let loc = Tok_range.of_list str_or_ellipsis_loc paths in
                Paths (loc, paths)
          in
          let loc =
            Tok_range.extend (array_or_paths_loc args) (wrap_tok name)
          in
          (env, Volume (loc, name, args))
      | `User_inst (v1, v2, v3) ->
          let name = str env v1 (* pattern [uU][sS][eE][rR] *) in
          let user = user_name_or_group env v2 in
          let end_ = docker_string_loc user |> snd in
          let opt_group, end_ =
            match v3 with
            | Some (v1, v2) ->
                let colon = token env v1 (* ":" *) in
                let group = immediate_user_name_or_group env v2 in
                (Some (colon, group), docker_string_loc group |> snd)
            | None -> (None, end_)
          in
          let loc = (wrap_tok name, end_) in
          (env, User (loc, name, user, opt_group))
      | `Work_inst (v1, v2) ->
          let name = str env v1 (* pattern [wW][oO][rR][kK][dD][iI][rR] *) in
          let dir = path env v2 in
          let loc = (wrap_tok name, docker_string_loc dir |> snd) in
          (env, Workdir (loc, name, dir))
      | `Arg_inst (v1, v2, v3) ->
          let name = str env v1 (* pattern [aA][rR][gG] *) in
          let key : ident_or_metavar =
            match v2 with
            | `Semg_meta tok ->
                Semgrep_metavar (str env tok (* pattern \$[A-Z_][A-Z_0-9]* *))
            | `Pat_4de4cb9 tok ->
                Ident (str env tok (* pattern [a-zA-Z0-9_]+ *))
          in
          let loc = (wrap_tok name, ident_or_metavar_loc key |> snd) in
          let opt_value, loc =
            match v3 with
            | Some (v1, v2) ->
                let eq = token env v1 (* "=" *) in
                let value = string env v2 in
                ( Some (eq, value),
                  Tok_range.extend loc (docker_string_loc value |> snd) )
            | None -> (None, loc)
          in
          (env, Arg (loc, name, key, opt_value))
      | `Onbu_inst (v1, v2) ->
          let name = str env v1 (* pattern [oO][nN][bB][uU][iI][lL][dD] *) in
          let _env, instr = instruction env v2 in
          let _, end_ = instruction_loc instr in
          let loc = (wrap_tok name, end_) in
          (env, Onbuild (loc, name, instr))
      | `Stop_inst (v1, v2) ->
          let name =
            str env v1
            (* pattern [sS][tT][oO][pP][sS][iI][gG][nN][aA][lL] *)
          in
          let signal = stopsignal_value env v2 in
          let loc = (wrap_tok name, docker_string_loc signal |> snd) in
          (env, Stopsignal (loc, name, signal))
      | `Heal_inst (v1, v2) ->
          let name =
            str env v1
            (* pattern [hH][eE][aA][lL][tT][hH][cC][hH][eE][cC][kK] *)
          in
          let arg =
            match v2 with
            | `Semg_meta tok ->
                Healthcheck_semgrep_metavar
                  (str env tok (* pattern \$[A-Z_][A-Z_0-9]* *))
            | `Semg_ellips tok ->
                let tok = token env tok in
                Healthcheck_ellipsis tok
            | `NONE tok -> Healthcheck_none (token env tok (* "NONE" *))
            | `Rep_choice_semg_ellips_cmd_inst (v1, (name (* CMD *), args)) ->
                let params =
                  List_.map
                    (function
                      | `Param x -> ParamParam (param env x)
                      | `Semg_ellips tok ->
                          let tok = token env tok in
                          ParamEllipsis tok)
                    v1
                in
                let params_loc =
                  Tok_range.of_list param_or_ellipsis_loc params
                in
                let cmd_loc, name, run_params, args =
                  runlike_instruction env name [] args []
                in
                let loc = Tok_range.range params_loc cmd_loc in
                Healthcheck_cmd (loc, params, (cmd_loc, name, run_params, args))
          in
          let loc = Tok_range.extend (healthcheck_loc arg) (wrap_tok name) in
          (env, Healthcheck (loc, name, arg))
      | `Shell_inst (v1, v2) ->
          let ((_, start_tok) as name) =
            str env v1
            (* pattern [sS][hH][eE][lL][lL] *)
          in
          let cmd_loc, cmd = json_string_array env v2 in
          let env =
            match classify_shell cmd with
            | None -> env
            | Some shell_compat ->
                { env with extra = { env.extra with shell = shell_compat } }
          in
          let _, end_tok = cmd_loc in
          let loc = (start_tok, end_tok) in
          (env, Shell (loc, name, cmd))
      | `Main_inst (v1, v2) ->
          (* deprecated feature *)
          let name =
            str env v1
            (* pattern [mM][aA][iI][nN][tT][aA][iI][nN][eE][rR] *)
          in
          let maintainer_data = str env v2 (* pattern .* *) in
          let maintainer = remove_blank_prefix maintainer_data in
          let loc = (wrap_tok name, wrap_tok maintainer) in
          let string_or_mv =
            if is_metavar env maintainer then Str_semgrep_metavar maintainer
            else Str_string maintainer
          in
          (env, Maintainer (loc, name, string_or_mv))
      | `Cross_build_inst (v1, v2) ->
          (* undocumented *)
          let name =
            str env v1
            (* pattern [cC][rR][oO][sS][sS]_[bB][uU][iI][lL][dD][a-zA-Z_]* *)
          in
          let data = str env v2 (* pattern .* *) in
          let loc = (wrap_tok name, wrap_tok data) in
          (env, Cross_build_xxx (loc, name, data)))

let source_file (env : env) (xs : CST.source_file) =
  let _env, instrs =
    List.fold_left
      (fun (env, instrs) (v1, v2) ->
        let env, instr = instruction env v1 in
        let acc = (env, instr :: instrs) in
        let _newline = token env v2 (* "\n" *) in
        acc)
      (env, []) xs
  in
  List.rev instrs

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)

(* tree-sitter-dockerfile parser requires a trailing newline, unlike the
   official 'docker' command.

   This may be fixed in the grammar eventually but for now, tree-sitter
   inserts a "missing token" for the missing newline, and semgrep doesn't
   report it as an error.

   However, in some cases, a segfault occurs. This is fixed in recent
   versions of tree-sitter but we need to upgrade (as of 2024-05-03,
   we're using 0.20.6).
   See https://github.com/camdencheek/tree-sitter-dockerfile/issues/22
   Appending a trailing newline to the input works around this segfault.
*)
(* Windows-style CRLF line endings cause tree-sitter-dockerfile to fail
   parsing. We strip all \r characters before passing content to tree-sitter.
   This is only needed for the Dockerfile parser because it's the only
   tree-sitter parser that reads files manually via UFile.read_file and
   Parse.string, rather than using Parse.file which handles CRLF natively.
   The position mapping (line_col_to_pos) still works correctly because it
   reads the original file where \r only appears at line ends, so column
   positions for actual content are unaffected. *)
let normalize_line_endings str =
  if String.contains str '\r' then
    String.concat "" (String.split_on_char '\r' str)
  else str

let ensure_trailing_newline str =
  if str <> "" then
    let len = String.length str in
    match str.[len - 1] with
    | '\n' -> str
    | _ -> str ^ "\n"
  else str

(* Pre-process Dockerfile content before passing to tree-sitter.

   This fixes three classes of issues that the grammar alone can't handle:

   1. Trailing whitespace after a line-continuation backslash (e.g. "\ "
      at end of line).  The grammar already accepts /\\[ \t]*\n/ as
      line_continuation, but combine_sparse_toks in concat_shell_fragments
      fills gaps with the fixed 2-byte string "\\\n".  When the original gap
      is wider (e.g. 4 bytes for "\   \n") the byte-offset arithmetic goes
      off, which can surface as a Tok.NoTokenLocation crash.  Stripping the
      trailing whitespace makes every continuation token exactly "\\\n".

   2. The "# escape=X" parser directive lets authors use an alternative
      character (commonly the backtick on Windows/PowerShell Dockerfiles) as
      the line-continuation marker.  tree-sitter's grammar hard-codes the
      backslash, so we replace each occurrence of X at the end of a line
      with '\' before handing off to tree-sitter.

   3. A comment line inside a multi-line continuation is transparent to the
      continuation: Docker removes it before execution, so

        RUN echo a \
        # comment
        b

      is equivalent to "RUN echo a b".  tree-sitter's extras mechanism
      already handles comments between tokens, but the OCaml post-processing
      code (concat_shell_fragments) relies on the gap between shell-fragment
      tokens to reconstruct positions.  A comment line in that gap does not
      carry a synthetic continuation, so the chain can break.  We replace
      comment lines with spaces of the same byte count and, when inside a
      continuation, append a '\' at the last position so tree-sitter sees an
      unbroken chain of line_continuation extras.

   Position safety: line_col_to_pos reads the *original* file and maps
   (line, col) pairs to byte offsets.  Our transforms only modify characters
   at or after the last real token on each line (trailing whitespace, comment
   text, the escape character itself).  The (line, col) of every real token
   is therefore unchanged between the original file and the preprocessed
   content, so the position table remains valid.  line_continuation tokens
   live in the tree-sitter extras bucket; the OCaml callback discards them
   via the `_extras` parameter and never calls conv on their positions, so
   the synthetic '\' we insert on replaced comment lines is also harmless.
*)

(* Matches "# escape=X" (case-insensitive, spaces optional around '=').
   Group 1 captures the single non-whitespace escape character. *)
let escape_directive_re =
  Pcre2_.regexp ~flags:[ `CASELESS ] {|^#\s*escape\s*=\s*(\S)|}

(* If line looks like "# escape=X", return Some X, otherwise None. *)
let parse_escape_directive (line : string) : char option =
  match Pcre2_.exec_noerr ~rex:escape_directive_re line with
  | None -> None
  | Some substrings -> Some (Pcre2.get_substring substrings 1).[0]

(* Return the index of the last non-whitespace character in s, or -1. *)
let last_nws_index (s : string) : int =
  let is_ws c = Char.equal c ' ' || Char.equal c '\t' in
  let rec go i = if i < 0 || not (is_ws s.[i]) then i else go (i - 1) in
  go (String.length s - 1)

type preprocess_state = {
  escape_char : char;
  in_header : bool;
  in_continuation : bool;
  (* Some '\'' or Some '"' when we are inside a shell quoted string that spans
   * multiple lines; None otherwise.  We track this so that we can insert a
   * Dockerfile line-continuation backslash at the end of lines that end
   * inside a quoted string, turning the embedded newlines into explicit
   * continuations that tree-sitter can handle.
   * Only meaningful when in_continuation = true (see process_line). *)
  in_quote : char option;
}

(* Scan [s] tracking shell quoting state, starting from [in_quote].
 * Returns Some c if the string ends inside a quote delimited by c, else None.
 *
 * Single-quoted strings ('...') have no escape sequences in POSIX shell, so
 * every ' unconditionally toggles the state.
 * Double-quoted strings ("...") treat backslash-quote as an escape so the
 * quote character does not close the string.  The guard [i + 1 < len] ensures
 * a backslash that is the last character of the trimmed line (a Dockerfile
 * line-continuation marker) is NOT treated as an escape, leaving the quote
 * open for the next continuation line.
 *
 * Note: this only fires when st.in_continuation is already true (see
 * process_line), so a quote that opens on a fresh instruction line and would
 * span to the next line without an explicit '\' is out of scope — that is an
 * outright shell error and not a pattern we need to recover from. *)
let ends_in_quote in_quote s =
  let len = String.length s in
  let rec go i in_quote =
    match in_quote with
    | _ when i >= len -> in_quote
    | None when Char.equal s.[i] '\'' || Char.equal s.[i] '"' -> go (i + 1) (Some s.[i])
    | Some '"' when Char.equal s.[i] '\\' && i + 1 < len ->
        go (i + 2) in_quote
    | Some c when Char.equal s.[i] c -> go (i + 1) None
    | _ -> go (i + 1) in_quote
  in
  go 0 in_quote

 (* Process one line (without its trailing '\n') and return the updated state
  * together with the transformed line. *)
let process_line (st : preprocess_state) (line : string) : preprocess_state * string =
  let len = String.length line in
  let lnws = last_nws_index line in

  if lnws < 0 then
    (* Blank / all-whitespace line: pass through verbatim, leave header zone.
    * A blank line can never be inside a single-quoted string at the
    *  Dockerfile level, so reset in_quote. *)
    ({ st with in_header = false; in_quote = None }, line)
  else if Char.equal line.[0] '#' then begin
    (* Comment line or parser directive.
     * in_quote is preserved: comment lines inside a continuation are
     * transparent to quoting state (same as Docker specifies for continuation
     * state). *)
    match if st.in_header then parse_escape_directive line else None with
    | Some c ->
        (* Parser directive: record new escape char and keep line as-is. *)
        ({ st with escape_char = c }, line)
    | None when st.in_continuation ->
        (* Comment inside a continuation: replace with spaces + backslash so
         * tree-sitter sees an unbroken continuation chain.
         * in_continuation is left unchanged: comment lines are transparent
         * to continuation state, just as Docker specifies. *)
        let out =
          if len >= 1 then String.make (len - 1) ' ' ^ "\\"
          else line
        in
        (st, out)
    | None ->
        (* Standalone comment or a '#'-line inside a heredoc body: leave as-is.
         * tree-sitter's 'comment' extra handles ordinary Dockerfile comments.
         * The heredoc external scanner handles '#!/bin/bash' etc. as
         * HEREDOC_LINE tokens (external scanner has priority over extras). *)
        (st, line)
  end else begin
    (* Regular instruction line. *)
    let bytes = Bytes.of_string line in

    (* Replace an alternative escape char at end of line with '\'. *)
    if (not (Char.equal st.escape_char '\\'))
       && Char.equal (Bytes.get bytes lnws) st.escape_char
    then Bytes.set bytes lnws '\\';

    (* Break a trailing "\\" pair so tree-sitter does not greedily consume it
     * as a shell_fragment before recognising the final '\' as
     * line_continuation. *)
    if lnws >= 1
       && Char.equal (Bytes.get bytes lnws) '\\'
       && Char.equal (Bytes.get bytes (lnws - 1)) '\\'
    then Bytes.set bytes (lnws - 1) ' ';

    (* Strip trailing whitespace: emit only up to the last non-ws char so the
     * continuation token is exactly "\\\n", matching combine_sparse_toks. *)
    let out = Bytes.sub_string bytes 0 (lnws + 1) in
    let continues = Char.equal out.[lnws] '\\' in

    (* Update the quote state within an existing continuation chain.
     * On a fresh instruction line (in_continuation = false) we reset to None:
     * e.g. "MAINTAINER Bob l'éponge" must not trigger continuation insertion,
     * and the same applies to a "..." value on a LABEL/ENV/ARG line. *)
    let new_sq =
      if st.in_continuation then ends_in_quote st.in_quote out
      else None
    in

    if Option.is_some new_sq && not continues then
      (* The line ends inside a quoted string and there is no explicit
       * continuation yet. Add one so that tree-sitter treats the next line
       * as part of the same instruction rather than as a parse error. *)
      ( { escape_char = st.escape_char; in_header = false;
          in_continuation = true; in_quote = new_sq },
        out ^ "\\" )
    else
      ( { escape_char = st.escape_char; in_header = false;
          in_continuation = continues; in_quote = new_sq },
        out )
  end

let preprocess_dockerfile (content : string) : string =
  let init = { escape_char = '\\'; in_header = true; in_continuation = false;
               in_quote = None } in
  let lines = String.split_on_char '\n' content in
  let _state, rev_lines =
    List.fold_left
      (fun (st, acc) line ->
        let st', out = process_line st line in
        (st', out :: acc))
      (init, [])
      lines
  in
  String.concat "\n" (List.rev rev_lines)

(* The errors of the shell programs of an instruction, in the order of the
   input *)
let rec instruction_shell_errors (instr : instruction) : Parse_bash.error list
    =
  let command_errors (cmd : command) : Parse_bash.error list =
    match cmd with
    | Sh_command (_, { errors; _ }) -> errors
    | Argv _
    | Other_shell_command _
    | Command_semgrep_ellipsis _
    | Command_semgrep_named_ellipsis _ ->
        []
  in
  match instr with
  | Run (_, _, _, cmd)
  | Cmd (_, _, _, cmd)
  | Entrypoint (_, _, cmd)
  | Healthcheck (_, _, Healthcheck_cmd (_, _, (_, _, _, cmd))) ->
      command_errors cmd
  | Onbuild (_, _, instr) -> instruction_shell_errors instr
  | Healthcheck
      ( _,
        _,
        ( Healthcheck_none _
        | Healthcheck_ellipsis _
        | Healthcheck_semgrep_metavar _ ) )
  | From _
  | Label _
  | Expose _
  | Env _
  | Add _
  | Copy _
  | Volume _
  | User _
  | Workdir _
  | Arg _
  | Stopsignal _
  | Shell _
  | Maintainer _
  | Cross_build_xxx _
  | Instr_semgrep_ellipsis _
  | Instr_semgrep_metavar _ ->
      []

let parse file =
  let text = UFile.read_file file in
  let parsed =
    H.wrap_parser
      (fun () ->
        let contents =
          text
          |> normalize_line_endings
          |> ensure_trailing_newline
          |> preprocess_dockerfile
        in
        Tree_sitter_dockerfile.Parse.string ~src_file:!!file contents)
      (fun cst _extras ->
        let env =
          {
            H.file;
            conv = H.line_col_to_pos file;
            extra =
              {
                input_kind = Program;
                shell = Sh;
                text;
                converters = Pos.full_converters_str text;
              };
          }
        in
        source_file env cst)
  in
  let errors =
    match parsed.program with
    | Some program -> List.concat_map instruction_shell_errors program
    | None -> []
  in
  (parsed, errors)

let parse_pattern str =
  let input_kind = AST_bash.Pattern in
  H.wrap_parser
    (fun () ->
      str
      |> ensure_trailing_newline
      |> preprocess_dockerfile
      |> Tree_sitter_dockerfile.Parse.string)
    (fun cst _extras ->
      let file = Fpath.v "<pattern>" in
      (* the positions of the pattern are its offsets, which the shell
         program of an instruction is read at *)
      let converters = Pos.full_converters_str str in
      let env =
        {
          H.file;
          conv = converters.linecol_to_bytepos_fun;
          extra =
            {
              input_kind;
              shell = Sh;
              text = str;
              converters;
            };
        }
      in
      source_file env cst)

(*
   The input can be a sequence of dockerfile instructions
   or a bash snippet.
*)
let parse_docker_or_bash_pattern str =
  let dockerfile_res = parse_pattern str in
  let any_opt =
    match dockerfile_res.program with
    | None -> None
    | Some program -> Some (Dockerfile_to_generic.any program)
  in
  let dockerfile_res = { dockerfile_res with program = any_opt } in
  if dockerfile_res.errors =*= [] then dockerfile_res
  else
    let src = Bash_source.of_string ~file:(Fpath.v "<pattern>") str in
    match parse_shell_pattern src with
    | Some program ->
        {
          dockerfile_res with
          program = Some (Bash_to_generic.any src program);
          errors = [];
        }
    | None -> dockerfile_res
