module OutJ = Semgrep_output_v1_t

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(*
  Partially translated from output.py
*)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

(* python: SemgrepError.format_for_terminal in error.py: the level label,
   then the message with its location. The label takes the colour the rest
   of the text output gives that severity. [pp_message], when given, prints
   the level and the message in place of the label in brackets. *)
let pp_cli_error ~(pp_message : (Logs.level -> string Fmt.t) option) ppf
    (error : OutJ.cli_error) : unit =
  (* A rule matching on the project's dependencies is skipped, which the user
     has to act on to get the findings that rule would report: the line is
     labelled a warning. The error itself keeps the info level, which is what
     the JSON output reports and what decides the exit code. *)
  let (level : OutJ.error_severity) =
    match error.type_ with
    | UnsupportedSupplyChainRule -> `Warning
    | _else_ -> error.level
  in
  let message = Option.value ~default:"" error.message in
  match pp_message with
  | Some (pp : Logs.level -> string Fmt.t) ->
      pp
        (match level with
        | `Error -> Logs.Error
        | `Warning -> Logs.Warning
        | `Info -> Logs.Info)
        ppf message
  | None ->
      let (label : string), (style : Fmt.style) =
        match level with
        | `Error -> ("[ERROR]", `Fg `Red)
        | `Warning -> ("[WARN]", `Fg `Yellow)
        | `Info -> ("[INFO]", `Fg `Green)
      in
      Fmt.pf ppf "%a %s" Fmt.(styled style string) label message

(* python: OutputHandler.handle_semgrep_errors, which reports a warning
   only with --verbose and leaves the timeouts and the rules needing a
   missing plugin to their own summary lines *)
let cli_errors_to_report ~(verbose : bool) (errors : OutJ.cli_error list) :
    OutJ.cli_error list =
  let has_own_line (error : OutJ.cli_error) : bool =
    match error.type_ with
    | Timeout
    | MissingPlugin ->
        true
    | _else_ -> false
  in
  let is_reported (error : OutJ.cli_error) : bool =
    match error.level with
    | `Warning -> verbose
    | `Error
    | `Info ->
        true
  in
  errors
  |> List.filter (fun (error : OutJ.cli_error) ->
         (not (has_own_line error)) && is_reported error)

(* [unplaced_warnings]: the warnings about the scan rather than a file,
   such as the targets the interfile graph leaves out; their text prints
   with --verbose. *)
let summary_of_skipped ~respect_gitignore ~is_git_repo
    ~(is_baseline_scan : bool) ~(maturity : Maturity.t) ~max_target_bytes
    ~skipped_groups ~(unplaced_warnings : int) () : Skin_model.Summary.t =
  let {
    Skipped_report.ignored = semgrep_ignored;
    include_ = include_ignored;
    exclude = exclude_ignored;
    size = file_size_ignored;
    always = always_ignored;
    permissions = permissions_ignored;
    other = other_ignored;
    errors;
  } =
    skipped_groups
  in

  (* python: the "limited" fragment of the block below; a baseline scan
     reports the commit it compares with rather than the git listing.
     The git fragment is printed whenever the targets came from a git listing
     and gitignore was respected, whether or not git left any file out.
     The wrapper's condition, quoted below, counts the scanning roots that
     are directories: with none, dir_targets and targets_not_in_git are both
     0 and the fragment is not printed. So a scan whose roots are all files,
     inside a git repository, prints the line here and did not in the
     wrapper. *)
  let limited : string option =
    if is_baseline_scan then
      Some "Scan was limited to files changed since baseline commit."
    else if respect_gitignore && is_git_repo then
      (* # Each target could be a git repo, and we respect the git ignore
         # of each target, so to be accurate with this print statement we
         # need to check if any target is a git repo and not just the cwd
         targets_not_in_git = 0
         dir_targets = 0
         for t in self.target_manager.targets:
             if t.path.is_dir():
                 dir_targets += 1
                 try:
                     t.files_from_git_ls()
                 except (subprocess.SubprocessError, FileNotFoundError):
                     targets_not_in_git += 1
                     continue
         if targets_not_in_git != dir_targets: *)
      Some "Scan was limited to files tracked by git."
    else None
  in
  let count_of (noun : string) = function
    | [] -> None
    | xs -> Some (List.length xs, noun)
  in
  let opt_msg noun xs =
    count_of noun xs
    |> Option.map (fun count -> { Skin_model.counts = [ count ]; suffix = "" })
  in
  (* the ignored directories, reported once each, count apart *)
  let semgrepignored =
    let dirs, files =
      List.partition
        (fun (x : OutJ.skipped_target) -> UFile.is_dir ~follow_symlinks:true x.path)
        semgrep_ignored
    in
    match
      List_.filter_map Fun.id
        [ count_of "files" files; count_of "directories" dirs ]
    with
    | [] -> None
    | counts ->
        Some
          { Skin_model.counts; suffix = "matching .semgrepignore patterns" }
  in
  let out_skipped =
    (* in bytes below one megabyte, so that a small limit reads plainly *)
    let size : string =
      if max_target_bytes < 1_000_000 then
        String_.unit_str max_target_bytes "byte"
      else Printf.sprintf "%g MB" (float_of_int max_target_bytes /. 1e6)
    in
    List_.filter_map Fun.id
      [
        opt_msg "files not matching --include patterns" include_ignored;
        opt_msg "files matching --exclude patterns" exclude_ignored;
        opt_msg "files without read permission" permissions_ignored;
        opt_msg "files never scanned by Opengrep" always_ignored;
        opt_msg ("files larger than " ^ size) file_size_ignored;
        semgrepignored;
        (match maturity with
        | Develop -> opt_msg "other files ignored" other_ignored
        | Default -> None);
      ]
  in
  let out_partial =
    opt_msg
      "files only partially analyzed due to a parsing or internal Opengrep error"
      (Skipped_report.group_errors_by_file errors)
  in
  { Skin_model.Summary.limited; skipped = out_skipped;
    partially_analyzed = out_partial; unplaced_warnings }

let pp_summary ppf (summary : Skin_model.Summary.t) : unit =
  let str = Skin_model.string_of_phrase in
  Fmt_.pp_heading ppf "Scan Summary";
  if Skin_model.Summary.is_empty summary then ()
  else (
    Fmt.pf ppf "Some files were skipped or only partially analyzed.@\n";
    Option.iter (fun txt -> Fmt.pf ppf "  %s@\n" txt) summary.limited;
    Option.iter
      (fun p -> Fmt.pf ppf "  Partially scanned: %s@\n" (str p))
      summary.partially_analyzed;
    if summary.unplaced_warnings > 0 then
      Fmt.pf ppf
        "  Analysis limited: %d warning%s about the scan; run with \
         --verbose to see %s.@\n"
        summary.unplaced_warnings
        (if summary.unplaced_warnings = 1 then "" else "s")
        (if summary.unplaced_warnings = 1 then "it" else "them");
    match summary.skipped with
    | [] -> ()
    | xs ->
        Fmt.pf ppf "  Scan skipped: %s@\n"
          (xs |> List_.map str |> String.concat ", ");
        Fmt.pf ppf
          "  For a full list of skipped files, run opengrep with the \
           --verbose flag.@\n")

(* python: OutputHandler._handle_semgrep_timeout_errors *)
let pp_timeout_warnings ~(timeout_threshold : int)
    ~(is_interfile : Rule_ID.t -> bool) ppf (errors : OutJ.cli_error list) :
    unit =
  let timeouts_by_file : (Fpath.t * Rule_ID.t list) list =
    errors
    |> List_.filter_map (fun (e : OutJ.cli_error) ->
           match (e.type_, e.path, e.rule_id) with
           | OutJ.Timeout, Some path, Some rule_id -> Some (path, rule_id)
           | _ -> None)
    |> Assoc.group_by fst
    |> List_.map (fun (path, xs) ->
           (path, xs |> List_.map snd |> List.sort Rule_ID.compare))
    (* Assoc.group_by returns its groups in Hashtbl.fold order, i.e. an
       arbitrary one; sorting by path makes the block reproducible. *)
    |> List.sort (fun ((p1 : Fpath.t), _) ((p2 : Fpath.t), _) ->
           Fpath.compare p1 p2)
  in
  (* --timeout-threshold counts the timeouts of intrafile rules only *)
  let num_intrafile (rule_ids : Rule_ID.t list) : int =
    rule_ids
    |> List.filter (fun (rule_id : Rule_ID.t) -> not (is_interfile rule_id))
    |> List.length
  in
  timeouts_by_file
  |> List.iter (fun ((path : Fpath.t), (rule_ids : Rule_ID.t list)) ->
         Fmt.pf ppf
           "%d timeout error(s) in %s when running the following rules: [%s]@\n"
           (List.length rule_ids) (Fpath.to_string path)
           (rule_ids |> List_.map Rule_ID.to_string |> String.concat ", ");
         let num_counted = num_intrafile rule_ids in
         if timeout_threshold > 0 && Int.equal num_counted timeout_threshold
         then
           Fmt.pf ppf
             "Opengrep stopped running rules on %s after %d timeout \
              error(s). See `--timeout-threshold` for more info.@\n"
             (Fpath.to_string path) num_counted);
  if
    Int.equal timeout_threshold 0
    && timeouts_by_file
       |> List.exists (fun ((_ : Fpath.t), (rule_ids : Rule_ID.t list)) ->
              num_intrafile rule_ids > 5)
  then
    Fmt.pf ppf
      "You can use the `--timeout-threshold` flag to set a number of \
       timeouts after which a file will be skipped.@\n"
