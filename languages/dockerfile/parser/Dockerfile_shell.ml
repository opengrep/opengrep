(* The shell programs of the instructions: the command of RUN, CMD,
   ENTRYPOINT and HEALTHCHECK in the string form, which the shell of the
   instruction runs, and the scripts of here-documents. The bash parser
   reads them in the source, through segments that skip the continuations
   and the comment and empty lines that docker build removes. *)

open AST_dockerfile
module Tree = Dockerfile_tree
module Source = Dockerfile_source
module Logical = Dockerfile_logical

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

(* The text without its leading and trailing blanks. *)
let trim_blanks (s : string) : string =
  let is_blank (c : char) : bool =
    Char.equal c ' ' || Char.equal c '\t' || Char.equal c '\r'
    || Char.equal c '\n'
  in
  let rec first (i : int) : int =
    if i < String.length s && is_blank s.[i] then first (i + 1) else i
  in
  let rec last (j : int) : int =
    if j > 0 && is_blank s.[j - 1] then last (j - 1) else j
  in
  let i = first 0 in
  let j = Int.max i (last (String.length s)) in
  String.sub s i (j - i)

(* A plain ellipsis such as '...' (not e.g. '...;') is identified so
   that we can treat it as special dockerfile syntax rather than bash
   syntax. *)
let is_plain_ellipsis (s : string) : bool = String.equal (trim_blanks s) "..."

(* A named ellipsis such as '$...ARGS'. See remarks for 'is_plain_ellipsis'. *)
let is_named_ellipsis (s : string) : bool =
  let s = trim_blanks s in
  String.length s > 4
  && String.starts_with ~prefix:"$..." s
  && (match s.[4] with
    | 'A' .. 'Z'
    | '_' ->
        true
    | _ -> false)
  && String.for_all
       (fun (c : char) ->
         match c with
         | 'A' .. 'Z'
         | '_'
         | '0' .. '9' ->
             true
         | _ -> false)
       (String.sub s 4 (String.length s - 4))

(* What docker build runs for a RUN with here-documents: when the command
   line is one here-document, as 'RUN <<EOT' or 'RUN 3<<EOT', its body, by
   the interpreter of its '#!' line if it has one, else by the shell;
   otherwise the command line and the bodies, which are here-documents of
   the shell. *)
type heredoc_role =
  (* the bodies are the input of the commands of the command line *)
  | Input
  (* the body is the script of the instruction's shell, which is then the
     program of the instruction; a shell of the command line that reads
     its script from a here-document, as 'RUN <<EOT bash', reads it as a
     here-document of the program (Bash_to_generic) *)
  | Script of Tree.here_document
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

(* The text of a here-document that the shell reads after the command line:
   from the newline that ends the command line, or the terminator of the
   here-document before, through the terminator. *)
let input_segment (src : Source.t) (doc : Tree.here_document) :
    Bash_source.segment =
  let start =
    if doc.body.start > 0 && Char.equal src.text.[doc.body.start - 1] '\n' then
      doc.body.start - 1
    else doc.body.start
  in
  let end_ =
    match doc.terminator with
    | Some t -> t.end_
    | None -> doc.body.end_
  in
  { start; end_ }

(* The text of the body of a here-document, without the leading tabs of its
   lines for '<<-' *)
let heredoc_body (src : Source.t) (op : Bash_token.redir_operator)
    (doc : Tree.here_document) : string =
  let { Bash_source.start; end_ } = doc.body in
  let body = String.sub src.text start (end_ - start) in
  match op with
  | DashHdoc -> String_.lstrip_tabs_of_lines ~first_line:true body
  | _ -> body

(* The role of the here-documents [docs] of an instruction whose command
   line is [command_line] *)
let heredoc_role (src : Source.t) (command_line : AST_bash.file)
    (docs : Tree.here_document list) : heredoc_role =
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
  match (command_line.stmts, docs) with
  | [ ({ cmd = None; redirs = [ redir ]; _ } as st) ], [ doc ]
    when plain st && is_heredoc redir -> (
      match shebang_program (heredoc_body src redir.op doc) with
      | None -> Script doc
      | Some program -> (
          match shell_of_program program with
          | Sh -> Script doc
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
let parse_shell (input_kind : AST_bash.input_kind) (src : Bash_source.t) :
    shell_program option =
  match input_kind with
  | Pattern ->
      parse_shell_pattern src
      |> Option.map (fun (program : AST_bash.file) ->
          { source = src; program; errors = [] })
  | Program -> (
      match Parse_bash.parse_source Program src with
      | { stmts = [] }, [] -> None
      | program, errors -> Some { source = src; program; errors })

type env = {
  src : Source.t;
  input_kind : AST_bash.input_kind;
  (* the current shell, which a SHELL instruction changes *)
  shell : shell_compatibility;
}

(* The token of the end of the last here-document. *)
let here_documents_end (src : Source.t) (docs : Tree.here_document list) :
    tok option =
  List_.last_opt docs
  |> Option.map (fun (doc : Tree.here_document) ->
      match doc.terminator with
      | Some t -> Source.token src t
      | None -> Source.empty_token src doc.body.end_)

(* The command in the string form [span] of the logical line, with the
   here-documents of its instruction. *)
let command (env : env) (line : Tree.logical_line) (span : Tree.span)
    (docs : Tree.here_document list) : command =
  let src = env.src in
  let ((contents, tok) as raw_shell_code) = Source.span_wrap src line span in
  match env.input_kind with
  | Pattern when is_plain_ellipsis contents -> Command_semgrep_ellipsis tok
  | Pattern when is_named_ellipsis contents ->
      Command_semgrep_named_ellipsis (trim_blanks contents, tok)
  | Pattern
  | Program -> (
      match env.shell with
      | (Cmd | Powershell | Other _) as shell ->
          Other_shell_command (shell, raw_shell_code)
      | Sh -> (
          (* the here-documents after one that runs to the end of the input
             are empty there, and add no segment *)
          let inputs =
            List.fold_left
              (fun ((acc, from) : Bash_source.segment list * int)
                   (doc : Tree.here_document) ->
                let seg = input_segment src doc in
                let seg = { seg with start = Int.max seg.start from } in
                if seg.end_ > seg.start then (seg :: acc, seg.end_)
                else (acc, from))
              ([], (Logical.source_range line span).end_)
              docs
            |> fst |> List.rev
          in
          let source =
            Source.bash_source src (Logical.source_segments line span @ inputs)
          in
          let in_shell (program : shell_program) : command =
            Sh_command
              ( (tok, Option.value ~default:tok (here_documents_end src docs)),
                program )
          in
          match (parse_shell env.input_kind source, docs) with
          | None, _ -> Other_shell_command (Sh, raw_shell_code)
          | Some program, [] -> in_shell program
          | Some ({ program; errors; _ } as command_line), _ :: _ -> (
              match heredoc_role src program docs with
              | Input -> in_shell command_line
              | Interpreted program ->
                  Other_shell_command (Other program, raw_shell_code)
              | Script doc -> (
                  let script = Source.bash_source src [ doc.body ] in
                  match parse_shell env.input_kind script with
                  | Some script ->
                      in_shell { script with errors = errors @ script.errors }
                  | None -> Other_shell_command (Sh, raw_shell_code)))))

(* The errors of the shell programs of an instruction, in the order of the
   input *)
let rec instruction_shell_errors (instr : instruction) : Parse_bash.error list =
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
        ( Healthcheck_none _ | Healthcheck_ellipsis _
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
