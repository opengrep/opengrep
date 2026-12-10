(* LATER: osemgrep: not needed after osemgrep migration done *)
type output_format =
  | Text
  (* In JSON mode, we might need to display intermediate '.' in the
   * output for pysemgrep to track progress as well as extra targets
   * found by extract-mode rules, hence the bool below.
   *)
  | Json of bool (* dots *)
  (* for osemgrep *)
  | NoOutput
[@@deriving show]

(*
   'Rule_file' is for the semgrep-core CLI.
   'Rules' is for osemgrep or when for some reason the rules had to be
    preparsed. The scan applies its taint flags (Rule.apply_taint_flags) to
    the rules of a 'Rule_file'; the rules of 'Rules' have them applied
    already.
*)
type rule_source = Rule_file of Fpath.t | Rules of Rule.t list

(* old: was [@@deriving show] but when using --config p/default
 * the logs were getting too big
 *)
let pp_rule_source (fmt : Format.formatter) (x : rule_source) : unit =
  match x with
  | Rule_file x -> Format.fprintf fmt "Rule_file (%a)" Fpath.pp x
  | Rules xs ->
      (* TODO: we should use Scan_CLI max_log_list_entries
       * and Skipped_report.too_much_data, but hard to pass that in
       *)
      if List.length xs > 100 then
        Format.fprintf fmt "<TOO MANY RULES TO DISPLAY (%d)>" (List.length xs)
      else Format.fprintf fmt "Rules (%a)" Rule.pp_rules xs

(*
   'Target_file' is for the semgrep-core CLI which gets a list of
   paths as an explicit list rather than by discovering files by scanning
   folders recursively.
   'Targets' is used by osemgrep, which also takes care of identifying
   targets but doesn't have to put them in a file since we stay in the
   same process and we bypass the semgrep-core CLI.
*)
type target_source = Target_file of Fpath.t | Targets of Target.t list
[@@deriving show]

(* The phases of a scan and its completed work items, for a caller that
 * reports progress. The counts come with [Scanning_started] because only
 * the engine computes the number of work items: a target that the language
 * jobs selected still drops out if no rule's [paths:] accepts it, and one
 * file is several work items when several analyzers select it.
 *
 * Targets and interfile rules are counted separately: they run in the same
 * pool, but one interfile rule can take longer than all targets together. *)
type progress =
  | Analyzing_targets
  | Building_interfile_graph
  | Scanning_started of { targets : int; interfile_rules : int }
  | Target_done
  | Interfile_rule_done

(* This is mostly the flags of the semgrep-core program.
 * LATER: should delete or merge with osemgrep Core_runner.conf
 *)
type t = {
  (* Main flags, input *)
  rule_source : rule_source;
  target_source : target_source;
  equivalences_file : Fpath.t option;
  (* output and result tweaking *)
  output_format : output_format;
  inline_metavariables : bool;
  report_time : bool;
  matching_explanations : bool;
  taint_intrafile : bool;
  effect_guards : bool;
  (* see Match_env.xconfig *)
  taint_liveness : bool;
  (* a rule runs interfile only when this is set and its own options set
   * taint_interfile; otherwise that option is ignored *)
  enable_interfile : bool;
  (* overrides taint_intrafile, enable_interfile and the rule options
   * taint_intrafile and taint_interfile *)
  disable_intrafile : bool;
  (* when set, overrides the rule option taint_interfile_depth; when None,
   * the rule's limit applies, or Limits_semgrep.taint_INTERFILE_DEPTH *)
  taint_interfile_depth : int option;
  interfile_dedup_by : Core_match.interfile_dedup_by;
  scanning_roots : Scanning_root.directory list;
  strict : bool;
  matching_conf : Match_patterns.matching_conf;
  (* respect or not the paths: directive in a rule. Useful to set to false
   * in a testing context as in `semgrep test`
   *)
  respect_rule_paths : bool;
  (* Hook to display match results incrementally, after a file has been fully
   * processed.
   * This is also now used in Runner_service.ml and Git_remote.ml.
   *)
  file_match_hook : (Fpath.t -> Core_result.matches_single_file -> unit) option;
  (* Called at each phase change and once per completed work item. A
   * completion is reported from the domain that finished the work item, so
   * the hook must be safe to call concurrently, and must not raise. *)
  progress_hook : (progress -> unit) option;
  (* Limits *)
  (* maximum time to spend running a rule on a single file *)
  timeout : float;
  dynamic_timeout : bool;
  dynamic_timeout_max_multiplier : int;
  dynamic_timeout_unit_kb : int;
  allow_rule_timeout_control : bool;
  (* maximum number of rules that can timeout on a file *)
  timeout_threshold : int;
  max_memory_mb : int;
  (* maximum time to spend on the interfile analysis of a rule *)
  interfile_timeout : int;
  max_match_per_file : int;
  ncores : int;
  (* a.k.a -fast (on by default) *)
  filter_irrelevant_rules : bool;
  (* Engine configuration for various features *)
  engine_config : Engine_config.t;
  (* The targeting conf used to discover targets, passed verbatim to
     [Opengrep_project_index] so its file universe matches Semgrep's target
     selection.  osemgrep's [Core_runner] overrides the default at scan time. *)
  targeting_conf : Find_targets.conf;
}
[@@deriving show]

(*
   Default values for all the semgrep-core command-line arguments and options.

   Its values can be inherited using the 'with' syntax:

    let my_config = {
      Runner_config.default with
      debug = true;
      ncores = 3;
    }
*)
let default =
  {
    (* Main flags *)
    rule_source = Rules [];
    target_source = Targets [];
    equivalences_file = None;
    (* alt: NoOutput but then would need a -text in Core_CLI.ml *)
    output_format = Text;
    inline_metavariables = false;
    report_time = false;
    matching_explanations = false;
    taint_intrafile = false;
    effect_guards = false;
    taint_liveness = true;
    enable_interfile = false;
    disable_intrafile = false;
    taint_interfile_depth = None;
    interfile_dedup_by = Core_match.Sink;
    scanning_roots = [];
    strict = false;
    matching_conf = Match_patterns.default_matching_conf;
    respect_rule_paths = true;
    file_match_hook = None;
    progress_hook = None;
    (* Limits *)
    (* maximum time to spend running a rule on a single file *)
    timeout = 0.;
    dynamic_timeout = false;
    dynamic_timeout_max_multiplier = 20;
    dynamic_timeout_unit_kb = 30;
    allow_rule_timeout_control = false;
    (* maximum number of rules that can timeout on a file *)
    timeout_threshold = 0;
    max_memory_mb = 0;
    (* maximum time to spend on the interfile analysis of a rule *)
    interfile_timeout = 0;
    max_match_per_file = 10_000;
    ncores = 1;
    (* a.k.a -fast, on by default *)
    filter_irrelevant_rules = true;
    (* Engine configuration *)
    engine_config = Engine_config.default;
    targeting_conf = Find_targets.default_conf;
  }
