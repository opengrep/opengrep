open Cmdliner

(*************************************************************************)
(* Prelude *)
(*************************************************************************)
(*
   Shared CLI flags, CLI processing helpers, and help messages for the
   semgrep CLI.
*)

(*************************************************************************)
(* Types and constants *)
(*************************************************************************)

type conf = {
  (* mix of --debug, --quiet, --verbose *)
  logging_level : Logs.level option;
  (* osemgrep-only: pad poor's man profiling info for now *)
  profile : bool;
  (* osemgrep-only: --develop *)
  maturity : Maturity.t;
  (* the flags inherited from Semgrep that opengrep accepts but does not
   * support and warns about, as given on the command line *)
  unsupported_flags : string list;
}
[@@deriving show]

(*************************************************************************)
(* Verbosity options (mutually exclusive) *)
(*************************************************************************)

(* alt: we could use Logs_cli.level(), but by defining our own flags
 * we can give better ~doc:. We lose the --verbosity=Level though.
 * TODO: maybe "findings" below is to cli_scan specific
 *)
let o_quiet : bool Term.t =
  let info = Arg.info [ "q"; "quiet" ] ~doc:{|Only output findings.|} in
  Arg.value (Arg.flag info)

(* TODO: same, maybe we should take the doc as a parameter so each
 * cli_xxx command can give a different help
 *)
let o_verbose : bool Term.t =
  let info =
    Arg.info [ "v"; "verbose" ]
      ~doc:
        {|Show more details about what rules are running, which files
failed to parse, etc.
|}
  in
  Arg.value (Arg.flag info)

let o_debug : bool Term.t =
  let info =
    Arg.info [ "debug" ]
      ~doc:{|All of --verbose, but with additional debugging information.|}
  in
  Arg.value (Arg.flag info)

let o_logging : Logs.level option Term.t =
  let combine debug quiet verbose =
    match (verbose, debug, quiet) with
    | false, false, false -> (* default *) Some Logs.Warning
    | true, false, false -> (* --verbose *) Some Logs.Info
    | false, true, false -> (* --debug *) Some Logs.Debug
    | false, false, true -> (* --quiet *) None
    | _ ->
        (* TOPORT: list the possibilities *)
        Error.abort "mutually exclusive options --quiet/--verbose/--debug"
  in
  Term.(const combine $ o_debug $ o_quiet $ o_verbose)

(*************************************************************************)
(* Color options *)
(*************************************************************************)

(* alt: could use Fmt_cli.style_renderer, which supports --color=xxx but
 * better be backward compatible with how semgrep was doing it before
 *)
(* [default] is the force_color of the caller's default output
 * configuration; this library cannot name that record itself. *)
let o_force_color ~(default : bool) : bool Term.t =
  Cmdliner_.negatable_flag_with_env [ "force-color" ]
    ~neg_options:[ "no-force-color" ] ~default
      (* NO_COLOR (https://no-color.org/) and SEMGREP_FORCE_NO_COLOR are
       * handled in setup_logging below; forcing colour wins.
       *)
    ~env:"SEMGREP_FORCE_COLOR"
    ~doc:
      {|Always include ANSI color in the output, even if not writing to
a TTY; defaults to using the TTY status
|}

(* Writing the logs to a side file is a diagnostic convenience: when the path
 * cannot be created or opened we warn and carry on rather than stop the scan.
 *)
let create_log_file (file : Fpath.t) : (unit, string) result =
  try
    UFile.make_directories (Fpath.parent file);
    UFile.write_file ~file "";
    Ok ()
  with
  | Unix.Unix_error (err, _, (arg : string)) ->
      Error (Common.spf "%s: %s" arg (Unix.error_message err))
  | Sys_error (msg : string) -> Error msg

let setup_logging ~force_color
    ~(pp_message : (Logs.level -> string Fmt.t) option) (common : conf) =
  let level = common.logging_level in
  (* The file of $OPENGREP_LOG_FILE (or $SEMGREP_LOG_FILE) gets a copy of
   * the logs at the same level as stderr, so that it costs nothing unless
   * --verbose or --debug is passed too. pysemgrep wrote its own logs there
   * at the debug level whatever the console level, and to
   * ~/.semgrep/semgrep.log when the variable was not set.
   *)
  let copy_to_file, log_file_error =
    match Opengrep_env.getenv_with_name_opt "SEMGREP_LOG_FILE" with
    | None -> (None, None)
    | Some ((var : string), (value : string)) -> (
        let file = Fpath.v value in
        match create_log_file file with
        | Ok () -> (Some file, None)
        | Error (msg : string) -> (None, Some (var, msg)))
  in
  (* Colour is decided once for every output: --force-color (or
   * $SEMGREP_FORCE_COLOR) wins, then $NO_COLOR or $SEMGREP_FORCE_NO_COLOR
   * turns all styling off, otherwise the tty decides. Same precedence as
   * pysemgrep, which however applied it per piece of output.
   *)
  let highlight_setting : Console.highlight_setting =
    if force_color then On else if !Semgrep_envvars.v.no_color then Off else Auto
  in
  Log_semgrep.setup ?copy_to_file ~highlight_setting ~pp_message ~level ();
  log_file_error
  |> Option.iter (fun ((var : string), (msg : string)) ->
         Logs.warn (fun m ->
             m "cannot write the log file of $%s: %s; continuing without it"
               var msg));
  (* after Log_semgrep.setup, so that the skin applies and --quiet silences
   * these warnings like any other *)
  common.unsupported_flags
  |> List.iter (fun (flag : string) ->
         Logs.warn (fun m ->
             m "%s is not supported by opengrep and has no effect" flag));
  Logs.debug (fun m ->
      m "Logging setup for opengrep: force_color=%B level=%s" force_color
        (Logs.level_to_string level));
  Logs.debug (fun m ->
      m "Executed as: %s" (Sys.argv |> Array.to_list |> String.concat " "))

(*************************************************************************)
(* Profiling options *)
(*************************************************************************)

(* osemgrep-only:  *)
let o_profile : bool Term.t =
  let info = Arg.info [ "profile" ] ~doc:{|<undocumented>|} in
  Arg.value (Arg.flag info)

(*************************************************************************)
(* Nosemgrep options *)
(*************************************************************************)

(* shared by scan, ci and test; Test_CLI cannot depend on Scan_CLI *)
let o_opengrep_ignore_pattern : string option Term.t =
  let info =
    Arg.info [ "opengrep-ignore-pattern" ]
      ~doc:
        {|Add a custom prefix for comments to be ignored by opengrep, alongside the default 'nosem', 'nosemgrep' and 'noopengrep'.
          For example, '--opengrep-ignore-pattern=noscan' makes opengrep recognize lines with 'noscan' comments as well as the default ones.|}
  in
  Arg.value (Arg.opt Arg.(some string) None info)

let o_enable_interfile : bool Term.t =
  let info =
    Arg.info [ "enable-interfile" ]
      ~doc:
        ("Enable cross-file taint analysis for the taint rules whose options \
          set interfile or taint_interfile; without this flag those rules \
          run as if the option were absent. \
          When a file has sources but no sinks (or vice versa), companion \
          files are discovered from the project-wide interfile call graph, \
          parsed, and analysed together. Implies --taint-intrafile behaviour \
          for those rules.")
  in
  Arg.value (Arg.flag info)

(* coupling: the languages of Lang_config.supports_intrafile *)
let o_taint_intrafile : bool Term.t =
  let info =
    Arg.info [ "taint-intrafile" ]
      ~doc:
        "Enable intra-file inter-procedural taint analysis. Fully supported \
         languages: Apex, C, Clojure, C#, C++, Crystal, Dart, Elixir, Go, \
         Java, JavaScript, Julia, Kotlin, Lua, PHP, Python, Ruby, Rust, \
         Scala, Swift, TypeScript, Visual Basic. In other languages the \
         analysis runs, but its results may be incomplete."
  in
  Arg.value (Arg.flag info)

let o_disable_intrafile : bool Term.t =
  let info =
    Arg.info [ "disable-intrafile" ]
      ~doc:
        ("Disable intra-file inter-procedural taint analysis, even for rules \
          that enable it with the taint_intrafile option. Also disables \
          cross-file taint analysis.")
  in
  Arg.value (Arg.flag info)

let o_interfile_depth : int option Term.t =
  let info =
    Arg.info [ "interfile-depth" ]
      ~doc:
        (Common.spf
           "Maximum call chain depth for companion file discovery in \
            cross-file taint analysis; it has an effect only with \
            --enable-interfile. It overrides the taint_interfile_depth \
            option of every rule; without it, a rule's \
            taint_interfile_depth applies, or %d for a rule without one. \
            Use --interfile-depth=-1 to remove the limit."
           Limits_semgrep.taint_INTERFILE_DEPTH)
  in
  Arg.value (Arg.opt (Arg.some Arg.int) None info)

let o_no_taint_liveness : bool Term.t =
  let info =
    Arg.info [ "no-taint-liveness" ]
      ~doc:
        "Do not run the liveness analysis of the taint analysis: the \
         variables that no later statement reads stay in the taint \
         environments, which may affect time and memory. In a function whose \
         environments exceed the limit of tainted variables, findings can be \
         lost."
  in
  Arg.value (Arg.flag info)

(* --lang-ext, shared by 'scan', 'ci' and 'test' *)
let o_lang_ext : Lang.extra_exts Term.t =
  (* Parse and validate a single 'LANG:.ext[,.ext...]' token. Returning an
     [Error] here makes cmdliner reject the command and identify the option, so
     a mistake such as a glob ('php:*.module') cannot silently drop the files it
     was meant to add. *)
  let ( let* ) = Result.bind in
  let resolve_lang (lang_s : string) : (Lang.t, string) result =
    match Lang.of_string_opt lang_s with
    | Some lang -> Ok lang
    | None ->
        if
          Xlang.assoc
          |> List.exists (fun ((key : string), _) ->
                 String.equal key (String.lowercase_ascii lang_s))
        then
          Error
            (Common.spf
               "does not apply to %S: the regex and generic analyzers already \
                select every file"
               lang_s)
        else Error (Lang.unsupported_language_message lang_s)
  in
  (* An extension may contain only letters, digits and the punctuation that
     occurs in real extensions; this rejects globs and separators such as
     '*', '{', '}', ';', ':' and whitespace (a tab included). *)
  let valid_ext_char (c : char) : bool =
    match c with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '+' | '.' -> true
    | c -> Char.code c >= 0x80
  in
  (* An extension is a leading dot and one or more non-empty dot segments:
     '.module' and '.component.html' are fine, but '.', '..module', '.module.'
     and '...' have an empty segment and match no file. The leading dot the
     parse adds below is discounted so a value given without one ('module') is
     judged the same as '.module'. *)
  let has_empty_dot_segment (ext : string) : bool =
    let body =
      if String.starts_with ~prefix:"." ext then
        String.sub ext 1 (String.length ext - 1)
      else ext
    in
    String.equal body ""
    || List.exists (String.equal "") (String.split_on_char '.' body)
  in
  let parse (tok : string) : (Lang.t * string list, string) result =
    match String.index_opt tok ':' with
    | None -> Error (Common.spf "%S is not of the form LANG:.ext[,.ext...]" tok)
    | Some i ->
        let lang_s = String.sub tok 0 i in
        let exts_s = String.sub tok (i + 1) (String.length tok - i - 1) in
        let* lang = resolve_lang lang_s in
        let exts = String.split_on_char ',' exts_s |> List_.map String.trim in
        let* () =
          (* a bare 'php:' or an all-empty 'php:,' gives no extension at all *)
          match List.filter (fun (ext : string) -> not (String.equal ext "")) exts with
          | [] -> Error (Common.spf "no extensions given for language %S" lang_s)
          | _ :: _ -> Ok ()
        in
        let* () =
          (* An empty entry, such as the one a trailing comma in 'php:.module,'
             leaves, is rejected rather than dropped: a silently ignored value
             would select fewer files than the command line asks for. *)
          match
            List.find_opt
              (fun (ext : string) ->
                String.equal ext "" || has_empty_dot_segment ext
                || not (String.for_all valid_ext_char ext))
              exts
          with
          | Some bad ->
              Error
                (Common.spf
                   "%S is not a file extension; expected LANG:.ext[,.ext...]"
                   bad)
          | None -> Ok ()
        in
        (* Canonicalise to a leading dot here, the one place the option is
           parsed, so target selection and import resolution match files the
           same way. *)
        let exts =
          List_.map
            (fun (ext : string) ->
              if String.starts_with ~prefix:"." ext then ext else "." ^ ext)
            exts
        in
        Ok (lang, exts)
  in
  let print fmt ((lang, exts) : Lang.t * string list) =
    Format.fprintf fmt "%s:%s" (Lang.to_lowercase_alnum lang)
      (String.concat "," exts)
  in
  let converter = Arg.conv' (parse, print) in
  let info =
    Arg.info [ "lang-ext" ] ~docv:"LANG:.ext[,.ext...]"
      ~doc:
        {|Treat files with these extensions as LANG targets, in addition to
the extensions LANG has by default. Repeatable. Example:
'--lang-ext php:.module,.inc'.
|}
  in
  Arg.value (Arg.opt_all converter [] info)

(*************************************************************************)
(* Term for all common CLI flags *)
(*************************************************************************)

(* --experimental selects nothing; it is accepted without a warning *)
let o_experimental : unit Term.t =
  Term.(
    const (fun (_ : string list) -> ())
    $ Cmdliner_.hidden_flags [ "experimental" ])

let o_common ~(unsupported_flags : string list) : conf Term.t =
  let combine logging profile maturity (() : unit) (given : string list) =
    { logging_level = logging; profile; maturity; unsupported_flags = given }
  in
  Term.(
    const combine $ o_logging $ o_profile $ Maturity.o_maturity $ o_experimental
    $ Cmdliner_.hidden_flags unsupported_flags)

(*************************************************************************)
(* Misc *)
(*************************************************************************)

(* The exit codes opengrep really returns. Without them cmdliner documents its
 * own defaults (123, 124, 125), which no code path here ever produces.
 * coupling: Cli_json_output.exit_code_of_error_type
 *)
let exit_info (code : Exit_code.t) ~(doc : string) : Cmd.Exit.info =
  Cmd.Exit.info ~doc (Exit_code.to_int code)

let exit_ok =
  exit_info Exit_code.Value.ok ~doc:"on success, with nothing to report."

let exit_findings =
  exit_info Exit_code.Value.findings
    ~doc:"when findings are reported as errors, see $(b,--error)."

let exit_fatal =
  exit_info Exit_code.Value.fatal
    ~doc:"on a fatal error, including an error on the command line."

let exit_invalid_code =
  exit_info Exit_code.Value.invalid_code
    ~doc:"when a target file could not be parsed."

let exit_invalid_pattern =
  exit_info Exit_code.Value.invalid_pattern
    ~doc:"when a rule pattern could not be parsed."

let exit_unparseable_yaml =
  exit_info Exit_code.Value.unparseable_yaml
    ~doc:"when a rule file is not valid YAML."

let exit_missing_config =
  exit_info Exit_code.Value.missing_config
    ~doc:"when no valid configuration could be loaded."

let exit_invalid_language =
  exit_info Exit_code.Value.invalid_language
    ~doc:"when a rule names a language that is not supported."

(* CLI.safe_run gives it to every subcommand *)
let exit_broken_pipe =
  exit_info Exit_code.Value.broken_pipe
    ~doc:"when the reader of the output closed the pipe."

(* The rules the subcommand could not load: Core_error.error_of_rule_error
 * gives each one a type and Cli_json_output.exit_code_of_error_type its
 * code. *)
let exits_of_invalid_rules =
  [
    exit_invalid_pattern;
    exit_unparseable_yaml;
    exit_missing_config;
    exit_invalid_language;
  ]

(* a scan adds the parse errors of its targets to the codes above *)
let exits_scan : Cmd.Exit.info list =
  [ exit_ok; exit_findings; exit_fatal; exit_invalid_code ]
  @ exits_of_invalid_rules
  @ [ exit_broken_pipe ]

(* 'ci' returns the code of its scan; with --suppress-errors, the default,
 * any code other than 0 and 1 becomes 0 *)
let exits_ci : Cmd.Exit.info list = exits_scan

(* a failed check is a finding; a rule file that does not load makes the
 * configuration missing *)
let exits_test : Cmd.Exit.info list =
  [ exit_ok; exit_findings; exit_fatal; exit_missing_config; exit_broken_pipe ]

(* 'validate' parses its rules, as YAML and as targets of the metachecking
 * rules, whose matches are fatal *)
let exits_validate : Cmd.Exit.info list =
  [ exit_ok; exit_fatal; exit_invalid_code ]
  @ exits_of_invalid_rules
  @ [ exit_broken_pipe ]

let exits_show : Cmd.Exit.info list =
  [
    exit_ok;
    exit_fatal;
    exit_invalid_code;
    exit_invalid_pattern;
    exit_missing_config;
    exit_broken_pipe;
  ]

let exits_lsp : Cmd.Exit.info list = [ exit_ok; exit_fatal; exit_broken_pipe ]

let exits_install_ci : Cmd.Exit.info list =
  [ exit_ok; exit_fatal; exit_broken_pipe ]

let help_page_bottom =
  [
    `S Manpage.s_bugs;
    `P
      "If you encounter an issue, please report it at\n\
      \      https://github.com/opengrep/opengrep/issues";
  ]

(* Small wrapper around Cmdliner.Cmd.eval_value.
 * Note that I didn't put this helper function in Cmdliner_helpers.ml because
 * it's using Exit_code.ml and Error.ml which are semgrep-specific.
 *)
let eval_value ~argv cmd =
  (* the ~catch:false is to let non-cmdliner exn (e.g., Error.Semgrep_error)
   * to bubble up; those exns will then be caught in CLI.safe_run.
   *)
  (* ~env makes cmdliner honor the OPENGREP_* alias of every SEMGREP_* env var
   * referenced via Cmd.Env.info (e.g., SEMGREP_RULES, SEMGREP_BASELINE_COMMIT),
   * with the OPENGREP_* name taking precedence when both are set. *)
  match Cmd.eval_value ~catch:false ~env:Opengrep_env.getenv_opt ~argv cmd with
  (* alt: could define a new Exit_code for those kinds of errors *)
  | Error (`Term | `Parse) -> Error.exit_code_exn (Exit_code.fatal ~__LOC__)
  (* this should never happen, because of the ~catch:false above *)
  | Error `Exn -> assert false
  | Ok ok -> (
      match ok with
      | `Ok config -> config
      | `Version
      | `Help ->
          Error.exit_code_exn (Exit_code.ok ~__LOC__))
