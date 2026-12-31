module Out = Semgrep_output_v1_j

(* Display options *)
type conf = {
  (* mix of --json, --emacs, --vim, etc. *)
  output_format : Output_format.t;
  (* destination of the primary output_format: file or URL set with
   * -o/--output (None means stdout) *)
  output : string option;
  (* extra outputs set with --<format>-output=<destination>. Those flags
   * always name a file, so the key is always Some; the option is there to
   * share the type with check_destinations, where None is stdout. *)
  outputs : (string option, Output_format.t) Map_.t;
  (* for Text *)
  max_chars_per_line : int;
  max_lines_per_finding : int;
  force_color : bool;
  (* for text and SARIF *)
  show_dataflow_traces : bool;
  (* misc *)
  strict : bool;
  (* a.k.a. dryrun in Scan_CLI.conf *)
  fixed_lines : bool;
  (* true when using --verbose or --debug in Scan_CLI.ml *)
  skipped_files : bool;
  (* Used when displaying rule ids or skipped files. If above the limit,
   * the entries will not be displayed and replaced by a <SKIPPED DATA>
   * in the log output.
   *)
  max_log_list_entries : int;
  skin : Skin.name;
  (* true for 'opengrep ci': the Text format then keeps blocking and
   * non-blocking findings in separate groups and appends the
   * "RULES FIRED" sections *)
  is_ci_invocation : bool;
  lang_extra_exts : Lang.extra_exts;
}
[@@deriving show]

val default : conf

(* The settings that a skin renders the text report with: the width and the
   options of the text format. *)
val skin_ctx :
  ?interfile_dedup_by:Core_match.interfile_dedup_by ->
  ?is_interfile:(Rule_ID.t -> bool) ->
  conf ->
  Skin.ctx


val is_interfile_rule_id : Rule.hrules -> Rule_ID.t -> bool

(* Aborts on a destination that is not written to: a URL, a symbolic link,
 * a file with other hard links, a relative path inside one of [targets]
 * that resolves outside it, or one given by both -o and a
 * --<format>-output flag. Called before the scan so that the scan does not
 * run first.
 *)
val check_destinations : targets:Scanning_root.t list -> conf -> unit

val setup_stdout : conf -> unit

(* Whether any of the outputs in conf wants the nosem-ignored matches, so
 * that they must be left in the results instead of being filtered out.
 * Only SARIF wants them, as it reports them as suppressed.
 *)
val keeps_ignores : conf -> bool

(* The findings and errors of a scan in the output format: nosem filtering,
   messages, fingerprints and profiling times. Independent of the terminal,
   so a caller can render it later. *)
val cli_output_of_result :
  keep_ignored:bool ->
  conf ->
  Profiler.t ->
  Core_runner.result ->
  Out.cli_output

(* Writes the output: the primary format on stdout (or its -o file), and
   every --<format>-output destination. *)
val dispatch :
  < Cap.stdout > ->
  Profiler.t ->
  conf ->
  Out.cli_output ->
  Rule.hrules ->
  interfile_dedup_by:Core_match.interfile_dedup_by ->
  is_interfile:(Rule_ID.t -> bool) ->
  unit

(* Output the core results on stdout (and in the files given by
 * -o/--output and --<format>-output) depending on flags in conf.
 *
 * The format_context are parameters that are determined at runtime
 * that can also affect the output. For example, if a user is not logged in,
 * then in the SARIF output format, we include a message to nudge the user
 * to log in and try Pro.
 *)
val output_result :
  keep_ignored:bool ->
  < Cap.stdout > ->
  conf ->
  Profiler.t ->
  Core_runner.result ->
  Out.cli_output

(* helper used in output_result() and other callsites.
 * This handles nosemgrep, interpolating messages, and more.
 * keep_ignored keeps the matches a 'nosemgrep' comment suppressed; they are
 * dropped after the match-based ids are indexed, so that the index counts
 * them as pysemgrep's did.
 *)
val preprocess_result :
  fixed_lines:bool -> keep_ignored:bool -> Core_runner.result -> Out.cli_output

