open Common
open Fpath_.Operators
module Out = Semgrep_output_v1_j

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(*
   'semgrep scan' output.

   Partially translated from output.py

   We're using CapConsole.print() below, not Logs.app(), because we want to
   output findings on stdout (Logs.app uses stderr). That also mean semgrep will
   display findings even with --quiet.
*)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(* This is part of Scan_CLI.conf
 *
 * See also Out.format_context for the runtime params.
 *)
type conf = {
  (* Display options *)
  (* mix of --json, --emacs, --vim, etc. *)
  output_format : Output_format.t;
  (* destination of the primary output_format: file or URL set with
   * -o/--output (None means stdout), like output_destination in output.py *)
  output : string option;
  (* extra outputs set with --<format>-output=<destination>, like outputs in
   * output.py. Those flags always name a file, so the key is always Some;
   * the option is there to share the type with effective_outputs, where
   * None is stdout. *)
  outputs : (string option, Output_format.t) Map_.t;
  (* alt: maybe we should define an Output_option.t, or add a record to
   * Output_format.Text as those fields are only valid for Text output *)
  max_chars_per_line : int;
  max_lines_per_finding : int;
  force_color : bool;
  (* For Text and SARIF *)
  show_dataflow_traces : bool;
  (* TODO: why strict part of an output conf? *)
  strict : bool;
  (* a.k.a. dryrun in Scan_CLI.conf *)
  fixed_lines : bool;
  (* true when using --verbose or --debug in Scan_CLI.ml *)
  skipped_files : bool;
  (* alt: in CLI_common.conf *)
  max_log_list_entries : int;
  skin : Skin.name;
  (* true for 'opengrep ci': the Text format then keeps blocking and
   * non-blocking findings in separate groups and appends the
   * "RULES FIRED" sections (python: FormatContext.is_ci_invocation) *)
  is_ci_invocation : bool;
}
[@@deriving show]

let default : conf =
  {
    output_format = Output_format.Text;
    output = None;
    outputs = Map_.empty;
    force_color = false;
    max_chars_per_line = 160;
    max_lines_per_finding = 10;
    show_dataflow_traces = false;
    strict = false;
    fixed_lines = false;
    skipped_files = false;
    max_log_list_entries = 100;
    skin = Skin.default;
    is_ci_invocation = false;
  }

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let string_of_severity (severity : Out.match_severity) : string =
  Out.string_of_match_severity severity
  |> JSON.remove_enclosing_quotes_of_jstring

let start_time_from_profiler_opt (profiler : Profiler.t) : Timedesc.Timestamp.t option =
  match Hashtbl.find_opt profiler "total_time" with
  | Some (Profiler.Start t) -> Some (Timedesc.Timestamp.of_float_s t)
  | _ -> None

let is_interfile_rule_id (hrules : Rule.hrules) (id : Rule_ID.t) : bool =
  match Hashtbl.find_opt hrules id with
  | None -> false
  | Some (rule : Rule.rule) -> Interfile_dispatch.rule_is_interfile rule

let message_with_taint_source ~(is_interfile : Rule_ID.t -> bool)
    (m : Out.cli_match) : string =
  match
    ( is_interfile m.check_id,
      Option.bind m.extra.dataflow_trace Semgrep_output_utils.dataflow_source )
  with
  | true, Some (source : Out.match_dataflow_step) ->
      spf "%s [source %s:%d]" m.extra.message
        !!(source.location.path)
        source.location.start.line
  | _ -> m.extra.message

(*****************************************************************************)
(* Format dispatcher *)
(*****************************************************************************)

let format ~(profiler : Profiler.t) ~(is_interfile : Rule_ID.t -> bool)
    (kind : Output_format.t) (cli_output : Out.cli_output) : string list =
  match kind with
  | Text
  | Sarif
  | Files_with_matches
  | Incremental ->
      failwith (spf "format not supported here: %s" (Output_format.show kind))
  | Json ->
      [ Out.string_of_cli_output cli_output ]
  | Junit_xml -> [ Junit_xml_output.junit_xml_output cli_output ]
  | Gitlab_sast ->
      let start_time = start_time_from_profiler_opt profiler in
      let gitlab_sast_json = Gitlab_output.sast_output ?start_time cli_output.results in
      [ Yojson.Basic.to_string gitlab_sast_json ]
  | Gitlab_secrets ->
      let start_time = start_time_from_profiler_opt profiler in
      let gitlab_secrets_json =
        Gitlab_output.secrets_output ?start_time cli_output.results
      in
      [ Yojson.Basic.to_string gitlab_secrets_json ]
  | Vim ->
      cli_output.results
      |> List_.map (fun (m : Out.cli_match) ->
             match m with
             | { check_id; path; start; extra = { severity; _ }; _ } ->
                 let parts =
                   [
                     !!path;
                     spf "%d" start.line;
                     spf "%d" start.col;
                     (* TOPORT? restrict to just I|E|W ? *)
                     spf "%c" (string_of_severity severity).[0];
                     Rule_ID.to_string check_id;
                     message_with_taint_source ~is_interfile m;
                   ]
                 in
                 String.concat ":" parts)
  | Emacs ->
      (* TOPORT? sorted(rule_matches, key=lambda r: (r.path, r.rule_id)) *)
      cli_output.results
      |> UFile.map_with_file_lines
           (fun (m : Out.cli_match) -> m.path)
           (fun (file_lines : string array Lazy.t) (m : Out.cli_match) ->
             match m with
             | { check_id; path; start; end_; extra = { severity; _ }; _ } ->
                 let severity =
                   String.lowercase_ascii (string_of_severity severity)
                 in
                 let severity_and_ruleid =
                   if check_id =*= Rule_ID.dash_e then severity
                   else
                     match Rule_ID.last_elt_opt check_id with
                     | None -> severity
                     | Some x -> spf "%s(%s)" severity x
                 in
                 let line =
                   (* ugly: redoing the work done in cli_match_of_core_match.
                    * we can't use m.extra.lines because this field actually
                    * contains a string, not a string list.
                    * Reading the file again also means sanitising it again;
                    * see Cli_json_output.sanitize_cli_match.
                    *)
                   match
                     Semgrep_output_utils.lines_of_array_at_range_exn
                       (start, end_) path (Lazy.force file_lines)
                   with
                   | [] -> ""
                   | x :: _ -> Utf8.sanitize x (* TOPORT rstrip? *)
                 in
                 let parts =
                   [
                     !!path;
                     spf "%d" start.line;
                     spf "%d" start.col;
                     (* TOPORT? restrict to just I|E|W ? *)
                     severity_and_ruleid;
                     line;
                     message_with_taint_source ~is_interfile m;
                   ]
                 in
                 String.concat ":" parts)

(* a match a 'nosemgrep' comment did not suppress *)
let not_ignored (m : Out.cli_match) : bool =
  match m.extra.is_ignored with
  | Some true -> false
  | _ -> true

(* true when any of the requested outputs wants the nosem-ignored matches;
 * only SARIF does, as it labels them as suppressed rather than hiding them *)
let keeps_ignores (conf : conf) : bool =
  Output_format.keep_ignores conf.output_format
  || Map_.fold
       (fun _dest (kind : Output_format.t) (acc : bool) ->
         acc || Output_format.keep_ignores kind)
       conf.outputs false

(* The nosem-ignored matches are in the results as soon as one of the outputs
 * reports them (see keeps_ignores), so each destination drops them again
 * unless its own format is one that reports them. Without this, asking for a
 * SARIF file would add the suppressed findings to the text report too.
 *)
let for_output_format (conf : conf) (kind : Output_format.t)
    (cli_output : Out.cli_output) : Out.cli_output =
  if Output_format.keep_ignores kind || not (keeps_ignores conf) then cli_output
  else { cli_output with results = List.filter not_ignored cli_output.results }

let text_colour (conf : conf) ~(dest : string option) : bool =
  conf.force_color
  || Option.is_none dest
     && (not !Semgrep_envvars.v.no_color)
     && !ANSITerminal.isatty Unix.stdout

let setup_stdout (conf : conf) : unit =
  Fmt.set_style_renderer Format.std_formatter
    (if text_colour conf ~dest:None then `Ansi_tty else `None)

(* No colour setting: CLI_common.setup_logging sets the colours and the tty
 * once, for every output of the run. *)
let skin_ctx ?(interfile_dedup_by = Core_match.Sink)
    ?(is_interfile = fun (_ : Rule_ID.t) -> false) (conf : conf) : Skin.ctx =
  {
    Skin.width = Findings_layout.text_width;
    max_chars_per_line = conf.max_chars_per_line;
    max_lines_per_finding = conf.max_lines_per_finding;
    show_dataflow_traces = conf.show_dataflow_traces;
    is_ci_invocation = conf.is_ci_invocation;
    interfile_dedup_by;
    is_interfile;
  }

(* Render any output format to a string (without trailing newline).
 * Used for the file destinations of -o/--output and --<format>-output.
 * Returns None when there is nothing to output (e.g., Incremental, whose
 * matches have already been displayed in a file_match_results_hook).
 *)
let render (conf : conf) (profiler : Profiler.t)
    ~(hrules : Rule.hrules)
    ~(interfile_dedup_by : Core_match.interfile_dedup_by)
    ~(is_interfile : Rule_ID.t -> bool) ~(dest : string option)
    (kind : Output_format.t) (cli_output : Out.cli_output) : string option =
  match kind with
  | Incremental -> None
  | Text ->
      let module Sk = (val Skins.resolve conf.skin : Skin.S) in
      (* a buffer formatter has no style renderer, so a file receives no
         escapes *)
      Some
        (Fmt_.with_buffer_to_string (fun (ppf : Format.formatter) ->
             Fmt.set_style_renderer ppf
               (if text_colour conf ~dest then `Ansi_tty else `None);
             Sk.pp_findings
               (skin_ctx ~interfile_dedup_by ~is_interfile conf)
               ppf cli_output))
  | Sarif ->
      let sarif_json =
        Sarif_output.sarif_output hrules cli_output
          ~show_dataflow_traces:conf.show_dataflow_traces ~is_interfile
      in
      Some (Sarif.Sarif_v_2_1_0_j.string_of_sarif_json_schema sarif_json)
  | Files_with_matches ->
      Some
        (cli_output.results
        |> List_.map (fun (x : Out.cli_match) -> !!(x.path))
        |> Set_.of_list |> Set_.elements |> List_.sort |> String.concat "\n")
  | (Json | Junit_xml | Gitlab_sast | Gitlab_secrets | Vim | Emacs) as kind -> (
      match format ~profiler ~is_interfile kind cli_output with
      | [] -> None
      | xs -> Some (String.concat "\n" xs))

(* All the (destination, format) pairs to produce: the extra outputs
 * requested with --<format>-output, then the primary output_format going
 * to the -o destination (or stdout when there is no -o). The primary one
 * comes last, as it does in pysemgrep (output.py normalize() adds it to the
 * dict after the others), so that a file we cannot write aborts the run
 * before anything reaches stdout.
 * Aborts like pysemgrep (output.py normalize()) if the -o destination is
 * already used by a --<format>-output flag.
 *)
let effective_outputs (conf : conf) : (string option * Output_format.t) list =
  match conf.output with
  | Some dest when Map_.mem conf.output conf.outputs ->
      Error.abort
        (spf
           "Invalid output configuration: same output destination (%s) with \
            multiple formats."
           dest)
  | _else_ -> Map_.to_list conf.outputs @ [ (conf.output, conf.output_format) ]

(* A destination carrying a scheme is a URL rather than a path. Fpath makes
 * no such distinction: on Windows it reads any "<scheme>:" before a
 * separator as a volume, so http://h/x becomes an absolute path on a volume
 * named http:, and on other systems it becomes the relative http:/h/x.
 * The exception is a Windows drive letter, which is a volume and is always
 * a single letter. *)
let is_url (dest : string) : bool =
  match Uri.scheme (Uri.of_string dest) with
  | None -> false
  | Some scheme ->
      not (Platform.is_windows && Int.equal (String.length scheme) 1)

let check_destination (dest : string) : unit =
  (* the python wrapper POSTs the output to the URL *)
  if is_url dest then
    Error.abort
      (spf "Sending output to a URL (%s) is not supported yet by opengrep" dest);
  (* the scanned repository can ship a symlink here, and writing through it
   * would truncate whatever it resolves to; a hard link is the same file as
   * its other entries *)
  match UFile.entry (Fpath.v dest) with
  | UFile.Link -> Error.abort (spf "Output is symlink: %s" dest)
  | UFile.Reg { links; _ } when links > 1 ->
      Error.abort
        (spf "Cannot write output to %s: it has other hard links" dest)
  | UFile.Absent
  | UFile.Unreadable
  | UFile.Dir
  | UFile.Reg _
  | UFile.Special ->
      ()

(* A relative destination inside a scan target must resolve inside it: the
 * scanned files can hold a symbolic link to a directory elsewhere. The
 * missing directories of the destination are created later, below the
 * deepest existing one, which is the one resolved. *)
let check_destination_in_targets (targets : Scanning_root.t list)
    (dest : string) : unit =
  let cwd = Fpath.v (Sys.getcwd ()) in
  let dest_path = Fpath.v dest in
  let absolute (path : Fpath.t) : Fpath.t =
    Fpath.normalize (Fpath.append cwd path)
  in
  (* the deepest existing directory of [path] and the segments below it *)
  let rec deepest_existing (path : Fpath.t) (missing : string list) :
      Fpath.t * string list =
    let path = Fpath.rem_empty_seg path in
    match UFile.entry path with
    | UFile.Absent when not (Fpath.is_root path) ->
        let parent, base = Fpath.split_base path in
        deepest_existing parent (Fpath.to_string base :: missing)
    | _ -> (path, missing)
  in
  if Fpath.is_rel dest_path then
    targets
    |> List.iter (fun (root : Scanning_root.t) ->
           if
             UFile.is_dir_or_reg ~follow_symlinks:true
               (Scanning_root.to_fpath root)
           then
             let dir = Scanning_root.directory root in
             let inside =
               match
                 Fpath.relativize
                   ~root:(absolute dir.as_written)
                   (absolute dest_path)
               with
               | Some rel -> not (Fpath.is_parent_dir ~prefix:true rel)
               | None -> false
             in
             if inside then
               (* not normalised: a '..' after a symbolic link goes to the
                  parent of the link's target *)
               let existing, missing =
                 deepest_existing (Fpath.parent (Fpath.append cwd dest_path)) []
               in
               match Rpath.of_fpath existing with
               | Ok path
                 when Fpath.is_prefix
                        (Fpath.to_dir_path dir.canonical)
                        (* normalised: the missing directories do not exist
                           yet, so none of them is a symbolic link *)
                        (Fpath.to_dir_path
                           (Fpath.normalize
                              (List.fold_left Fpath.add_seg
                                 (Rpath.to_fpath path) missing))) ->
                   ()
               | Ok _
               | Error _ ->
                   Error.abort
                     (spf
                        "Cannot write output to %s: it resolves outside the \
                         scanned directory %s"
                        dest
                        (Fpath.to_string dir.as_written)))

(* Called before the scan, so that a destination we will not write to costs
 * nothing. Also aborts on the conflicts reported by effective_outputs. *)
let check_destinations ~(targets : Scanning_root.t list) (conf : conf) : unit =
  effective_outputs conf
  |> List.iter (fun ((dest : string option), (_kind : Output_format.t)) ->
         Option.iter
           (fun (dest : string) ->
             check_destination dest;
             check_destination_in_targets targets dest)
           dest)

(* the actual output on stdout, and the file destinations *)
let dispatch
    (caps : < Cap.stdout >)
    (profiler : Profiler.t)
    (conf : conf)
    (cli_output : Out.cli_output)
    (hrules : Rule.hrules)
    ~(interfile_dedup_by : Core_match.interfile_dedup_by)
    ~(is_interfile : Rule_ID.t -> bool) : unit =
  let print = CapConsole.print caps#stdout in
  let print_stdout (kind : Output_format.t) (cli_output : Out.cli_output) : unit
      =
    match kind with
    | Text ->
        let module Sk = (val Skins.resolve conf.skin : Skin.S) in
        (* nosemgrep: forbid-console *)
        Sk.pp_findings
          (skin_ctx ~interfile_dedup_by ~is_interfile conf)
          Format.std_formatter cli_output
    | kind -> (
        match
          render conf profiler ~hrules ~interfile_dedup_by ~is_interfile
            ~dest:None kind cli_output
        with
        | Some str -> print str
        | None -> ())
  in
  let write_to_file (dest : string) (kind : Output_format.t)
      (cli_output : Out.cli_output) : unit =
    match kind with
    (* the matches were printed as they were found *)
    | Incremental -> ()
    | kind ->
        (* a format with nothing to say still gets its file, so that a caller
         * reading the destination back does not meet an ENOENT after a scan
         * that simply found nothing *)
        let str =
          render conf profiler ~hrules ~interfile_dedup_by ~is_interfile
            ~dest:(Some dest) kind cli_output
          ||| ""
        in
        let file = Fpath.v dest in
        let parent = Fpath.parent file |> Fpath.rem_empty_seg in
        (* a destination we cannot write to is the user's mistake, not ours,
         * so report it without the backtrace of an unexpected exception.
         * The parent directory is created only when it is missing. The
         * message of a Unix error, from creating it or from opening the
         * destination, names no path, so the destination is added to it; a
         * Sys_error message already names the path. *)
        (try
           if not (Sys.file_exists !!parent) then UFile.make_directories parent;
           (* the entry is examined again here, after the scan *)
           match UFile.entry file with
           (* a device or a named pipe, such as /dev/null, is written by a
              plain open: it is neither truncated nor created. A directory
              fails in that open, with the system's message; an entry that
              cannot be examined is opened the same way. *)
           | UFile.Special
           | UFile.Dir
           | UFile.Unreadable ->
               UFile.write_file ~file str
           | expected ->
               if not (UFile.write_single_entry ~file ~expected str) then
                 Error.abort
                   (spf
                      "Cannot write output to %s: it is a symbolic link or \
                       has other hard links"
                      dest)
         with
        | Unix.Unix_error (err, _, _) ->
            Error.abort
              (spf "Cannot write output to %s: %s" dest
                 (Unix.error_message err))
        | Sys_error (msg : string) ->
            Error.abort (spf "Cannot write output: %s" msg))
  in
  effective_outputs conf
  |> List.iter (fun ((dest : string option), (kind : Output_format.t)) ->
         let cli_output = for_output_format conf kind cli_output in
         match dest with
         | None -> print_stdout kind cli_output
         | Some dest -> write_to_file dest kind cli_output)

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)

(* This function takes a core runner output and makes it suitable for the user,
 * by filtering out nosem, setting messages, adding fingerprinting etc.
 * TODO? remove this intermediate?
 *)
let preprocess_result ~fixed_lines ~keep_ignored (res : Core_runner.result) :
    Out.cli_output =
  let cli_output : Out.cli_output =
    Cli_json_output.cli_output_of_runner_result ~fixed_lines res.core res.hrules
      res.scanned
  in
  cli_output |> fun results ->
  {
    results with
    (* TODO? why not do that in cli_output_of_core_results? *)
    (* The index of a match-based id counts the nosem-ignored matches, as
       pysemgrep's RuleMatchSet.add assigned it before any suppression, so
       the ignored ones are dropped only after the indexing. *)
    results =
      Cli_json_output.index_match_based_ids
        ~interfile_dedup_by:res.interfile_dedup_by results.results
      |> List.filter (fun (m : Out.cli_match) ->
             keep_ignored || not_ignored m);
  }

(* python: mix of output.OutputSettings(), output.OutputHandler(), and
 * output.output() all at once.
 *)
let cli_output_of_result ~(keep_ignored : bool) (conf : conf)
    (profiler : Profiler.t) (res : Core_runner.result) : Out.cli_output =
  (* In theory, we should build the JSON CLI output only for the
   * Json conf.output_format, but cli_output contains lots of data-structures
   * that are useful for the other formats (e.g., Vim, Emacs), so we build
   * it here.
   *)
  let (cli_output : Out.cli_output) =
    Profiler.record profiler ~name:"ignores_time" (fun () ->
        preprocess_result ~fixed_lines:conf.fixed_lines ~keep_ignored res)
  in
  (* python: ProfileManager.dump_stats(), the times of the command itself
   * next to the engine's *)
  let cli_output =
    {
      cli_output with
      time =
        cli_output.time
        |> Option.map (fun (time : Out.profile) ->
               {
                 time with
                 profiling_times =
                   [ "config_time"; "core_time"; "ignores_time"; "total_time" ]
                   |> List_.filter_map (fun (name : string) ->
                          Profiler.elapsed profiler ~name
                          |> Option.map (fun (t : float) -> (name, t)));
               });
    }
  in
  let cli_output =
    if not conf.skipped_files then
      {
        cli_output with
        paths = { scanned = cli_output.paths.scanned; skipped = None };
      }
    else cli_output
  in
  cli_output

let output_result ~(keep_ignored : bool)
    (caps : < Cap.stdout >) (conf : conf) (profiler : Profiler.t)
    (res : Core_runner.result) : Out.cli_output =
  let cli_output = cli_output_of_result ~keep_ignored conf profiler res in
  dispatch caps profiler conf cli_output res.hrules
    ~interfile_dedup_by:res.interfile_dedup_by
    ~is_interfile:(is_interfile_rule_id res.hrules);
  (* we return cli_output as the caller might use it *)
  cli_output
[@@profiling]
