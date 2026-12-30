open Common
module Env = Semgrep_envvars
module Out = Semgrep_output_v1_t

(*************************************************************************)
(* Prelude *)
(*************************************************************************)
(*
   Translated from core_runner.py and core_output.py

   LATER: we should remove this file and call directly Core_scan
   and not go through the intermediate semgrep-core JSON output.
*)

(*************************************************************************)
(* Types *)
(*************************************************************************)

(* input
 * LATER: ideally we can cleanup Core_scan_config.ml enough that we don't
 * need this extra type can can just reuse Core_scan_config.t as is.
 * TODO: At least factorize some of it like the opti/limits
 *)
type conf = {
  (* opti and limits *)
  num_jobs : int;
  optimizations : bool;
  max_memory_mb : int;
  max_match_per_file : int;
  timeout : float;
  dynamic_timeout : bool;
  dynamic_timeout_max_multiplier : int;
  dynamic_timeout_unit_kb : int;
  allow_rule_timeout_control: bool;
  timeout_threshold : int;
  (* time limit of the interfile analysis of a rule *)
  interfile_timeout : int;
  (* features *)
  (* TODO: move nosem in Scan_CLI.conf and handled it Scan_subcommand.ml.
   * Core_scan does not use nosem anymore, or more precisely it always
   * have nosem=true and return findings with ignore=false and assume
   * the caller will handle the ignored findings.
   *)
  nosem : bool;
  strict : bool;
  (* useful for debugging rules *)
  time_flag : bool;
  inline_metavariables : bool;
  matching_explanations : bool;
  (* TODO: actually seems like semgrep-core always return them,
   * even if it was not requested by the CLI
   *)
  dataflow_traces : bool;
  taint_intrafile : bool;
  effect_guards : bool;
  (* false with --no-taint-liveness *)
  taint_liveness : bool;
  (* a rule runs interfile only when this is set and its own options set
   * taint_interfile; otherwise that option is ignored *)
  enable_interfile : bool;
  taint_interfile_depth : int option;
  (* override taint_intrafile, enable_interfile and the rule options
   * taint_intrafile and taint_interfile *)
  disable_intrafile : bool;
  interfile_dedup_by : Core_match.interfile_dedup_by;
  (* Engine configuration for various features *)
  engine_config : Engine_config.t;
}
[@@deriving show]

(* output *)
(* LATER: ideally we should just return Core_result.t
   without the need for the intermediate Out.core_output.
*)
type result = {
  (* ocaml: not in original python implem, but just enough to get
   * Cli_json_output.cli_output_of_core_results to work
   *)
  core : Semgrep_output_v1_t.core_output;
  hrules : Rule.hrules;
  scanned : Fpath.t Set_.t;
  interfile_dedup_by : Core_match.interfile_dedup_by;
}

(* Type for the scan function, which can either be built by
   mk_core_run_for_osemgrep() or set in Scan_subcommand.hook_pro_scan_func

   This is a record in an attempt to produce clearer error messages than
   with a type alias.

   It doesn't scan the filesystem since it takes a list of target files,
   not scanning roots.
*)
type func = {
  run :
    ?file_match_hook:(Fpath.t -> Core_result.matches_single_file -> unit) ->
    ?on_plan:(Scan_plan.t -> unit) ->
    ?on_lang_jobs:(Lang_job.t list -> unit) ->
    ?progress_hook:(Core_scan_config.progress -> unit) ->
    ?content_path:(Fpath.t -> Fpath.t) ->
    git_repo:bool ->
    scanning_roots:Scanning_root.directory list ->
    conf ->
    Find_targets.conf ->
    Match_patterns.matching_conf ->
    Rule_error.rules_and_invalid ->
    (* Target files with their project roots (threaded from Find_targets
       for interfile path resolution), not scanning roots. *)
    Target_and_root.t list ->
    Core_result.result_or_exn;
}

let default_conf : conf =
  {
    (* Maxing out number of cores used to 16 if more not requested to
     * not overload on large machines.
     *)
    (* TODO: What if we are executing on a very large machine? The upper bound
     * should be configurable, especially since for very large repos we might
     * want to use all available cores. At least add environment variable or
     * a parameter on the CLI. Why not 50% of cores on a 64 or 128 core machine? *)
    num_jobs = Domainslib_.default_num_domains ();
    timeout = 5.0;
    dynamic_timeout = Core_scan_config.default.dynamic_timeout;
    dynamic_timeout_max_multiplier = Core_scan_config.default.dynamic_timeout_max_multiplier;
    dynamic_timeout_unit_kb = Core_scan_config.default.dynamic_timeout_unit_kb;
    allow_rule_timeout_control = Core_scan_config.default.allow_rule_timeout_control;
    (* ^ seconds, keep up-to-date with User_settings.ml and constants.py *)
    timeout_threshold = 3;
    max_memory_mb = 0;
    interfile_timeout = Core_scan_config.default.interfile_timeout;
    max_match_per_file = Core_scan_config.default.max_match_per_file;
    optimizations = true;
    dataflow_traces = false;
    matching_explanations = false;
    time_flag = false;
    inline_metavariables = false;
    taint_intrafile = false;
    effect_guards = false;
    taint_liveness = true;
    enable_interfile = false;
    taint_interfile_depth = None;
    disable_intrafile = false;
    interfile_dedup_by = Core_scan_config.default.interfile_dedup_by;
    nosem = true;
    strict = false;
    engine_config = Engine_config.default;
  }

let rules_run_per_file_without_enable_interfile ~(enable_interfile : bool)
    ~(disable_intrafile : bool) (rules : Rule.rules) : Rule_ID.t list =
  if enable_interfile || disable_intrafile then []
  else
    rules
    |> List.filter Interfile_dispatch.rule_is_interfile
    |> List_.map (fun (rule : Rule.t) -> fst rule.id)

(* A taint rule of [apply_taint_flags] that runs the cross-function
   analysis, under the scan setting of Core_scan.rule_options_of_config. *)
let runs_intrafile (conf : conf) (rule : Rule.t) : bool =
  (match rule.mode with
  | `Taint _ -> true
  | _ -> false)
  && Match_env.runs_intrafile
       ~scan_taint_intrafile:(conf.taint_intrafile && not conf.disable_intrafile)
       rule.options

let intrafile_unsupported_languages (conf : conf) (lang_jobs : Lang_job.t list)
    : Lang.t list =
  lang_jobs
  |> List.filter_map (fun (job : Lang_job.t) ->
         match (job.xlang, job.targets) with
         | _, [] -> None
         | Xlang.L (lang, _), _ :: _
           when (not (Lang_config.supports_intrafile lang))
                && List.exists (runs_intrafile conf) job.rules ->
             Some lang
         | _ -> None)

let apply_taint_flags (conf : conf) (rules : Rule.rules) : Rule.rules =
  List_.map
    (Rule.apply_taint_flags ~taint_intrafile:conf.taint_intrafile
       ~disable_intrafile:conf.disable_intrafile
       ~enable_interfile:conf.enable_interfile)
    rules

(*************************************************************************)
(* Extract mode *)
(*************************************************************************)

(* TODO? move to Xlang.ml? *)
module XlangSet = Set.Make (struct
  let compare
      (* This only compares the first language in the case of `L (lang :: _)`.
         That should be fine because for the use of Xlang in this file,
         `L _` should always be flattened out *)
        a b =
    String.compare (Xlang.to_string a) (Xlang.to_string b)

  type t = Xlang.t
end)

(* Extract mode: we need to make sure to include rules that will apply
   to targets that have been extracted. To do that, we'll detect the languages
   that targets might be extracted to and include them in the jobs *)
(* TODO it would be nicer to just extract the targets before splitting jobs,
   but that would cause us to change things for the Core_scan shared path *)
let detect_extract_languages all_rules =
  all_rules
  |> List.fold_left
       (fun acc { Rule.mode; _ } ->
         match mode with
         | `Extract { Rule.dst_lang; _ } -> XlangSet.add dst_lang acc
         | _ -> acc)
       XlangSet.empty

(*************************************************************************)
(* Targeting (Fpath.t -> Target.t) *)
(*************************************************************************)

(* The same rule may appear under multiple target languages because
   some patterns can be interpreted in multiple languages.
*)
let group_rules_by_target_language (rules : Rule.t list) :
    (Xlang.t * Rule.t list) list =
  (* target language -> rules, in the order the rules were given so that
     the scan runs them in that order (which --timeout-threshold depends on) *)
  rules
  |> List.concat_map (fun (rule : Rule.t) ->
         Xlang.flatten rule.target_analyzer
         |> List_.map (fun (lang : Xlang.t) -> (lang, rule)))
  |> Assoc.group_by fst
  |> List_.map (fun (lang, lang_rules) -> (lang, List_.map snd lang_rules))

(* If Javascript is one of the rule languages, we should also run on
   Typescript files. This implementation mimics the hack in `rule.py`.
   We could alternatively set this by changing lang.json, but we should
   be careful to do that without affecting other things like the docs
*)
let add_typescript_to_javascript_rules_hack (rules : Rule.t list) : Rule.t list
    =
  rules
  |> List_.map (fun r ->
         match r.Rule.target_analyzer with
         | LRegex
         | LSpacegrep
         | LAliengrep ->
             r
         | L (l, ls) ->
             let lset = Set_.of_list ls in
             let lset =
               if l =*= Language.Js || Set_.mem Language.Js lset then
                 Set_.add Language.Ts lset
               else lset
             in
             { r with Rule.target_analyzer = L (l, lset |> Set_.elements) })

(* The file a target's content is read from: [target_fpath], unless
   [content_path] maps it elsewhere (the baseline replay of a differential
   scan reads the file at the baseline commit). *)
let content_of ?(content_path : (Fpath.t -> Fpath.t) option)
    (target_fpath : Fpath.t) : Fpath.t =
  match content_path with
  | None -> target_fpath
  | Some (content_path : Fpath.t -> Fpath.t) -> content_path target_fpath

let split_jobs_by_language ?(content_path : (Fpath.t -> Fpath.t) option)
    (conf : Find_targets.conf) (rules : Rule.t list)
    (targets : Target_and_root.t list) : Lang_job.t list =
  let rules = add_typescript_to_javascript_rules_hack rules in
  let extract_languages = detect_extract_languages rules in
  rules |> group_rules_by_target_language
  |> List_.filter_map (fun (xlang, rules) ->
         let targets =
           targets
           |> List.filter (fun ({ Target_and_root.target_fpath; _ }) ->
                  let content = content_of ?content_path target_fpath in
                  (* bypass normal analyzer detection for explicit targets with
                     '--scan-unknown-extensions' *)
                  let bypass_language_detection =
                    conf.always_select_explicit_targets
                    && Find_targets.Explicit_targets.mem conf.explicit_targets
                         content
                  in
                  bypass_language_detection
                  || Filter_target.filter_target_for_xlang
                       ~extra_exts:conf.lang_extra_exts xlang content)
         in
         if List_.null targets && not (XlangSet.mem xlang extract_languages)
         then None
         else Some ({ xlang; targets; rules } : Lang_job.t))

let targets_of_lang_job ?(content_path : (Fpath.t -> Fpath.t) option)
    (x : Lang_job.t) : Target.t list =
  x.targets
  |> List_.map
       (fun ({ target_fpath; project_root; target_proj_path } : Target_and_root.t)
          : Target.t ->
         match content_path with
         | None ->
             Target.mk_target ?project_root ~target_proj_path x.xlang
               target_fpath
         | Some (content_path : Fpath.t -> Fpath.t) ->
             (* reported and matched by rule paths: as [target_fpath], read
                from [content] *)
             let content = content_path target_fpath in
             assert (UFile.is_reg ~follow_symlinks:true content);
             let regular =
               Target.mk_regular ?project_root ~target_proj_path x.xlang
                 Product.all (File target_fpath)
             in
             Regular
               {
                 regular with
                 path =
                   { origin = File target_fpath; internal_path_to_content = content };
               })

let targets_and_rules_of_lang_jobs ?(content_path : (Fpath.t -> Fpath.t) option)
    (lang_jobs : Lang_job.t list) : Target.t list * Rule.t list =
  let targets, rules =
    List_.fold_right
      (fun lang_job (acc_targets, acc_rules) ->
        let targets = targets_of_lang_job ?content_path lang_job in
        let rules = lang_job.rules in
        (List_.append targets acc_targets, List_.append rules acc_rules))
      lang_jobs ([], [])
  in
  (* The same Rule.t can appear in several [lang_jobs] (multi-language
     analyzer buckets); interfile dispatch would run each copy through its
     own subgraph, doubling work. Dedup by Rule_ID, keeping the first. *)
  let rules =
    let seen : (Rule_ID.t, unit) Hashtbl.t = Hashtbl.create 64 in
    List.filter (fun (r : Rule.t) ->
      let id = fst r.Rule.id in
      if Hashtbl.mem seen id then false
      else (Hashtbl.add seen id (); true))
      rules
  in
  (targets, rules)

(* used only in Test_subcommand.ml *)
let targets_and_rules_for_files
    ~(extra_exts : Lang.extra_exts) (files : Fpath.t list)
    (rules : Rule.t list) : Target.t list * Rule.t list =
  (* Test targets are explicit, like the files named on the command line of
   * a scan, and the rules are the ones a scan runs, a JavaScript rule taking
   * TypeScript targets too. A target whose extension belongs to no language
   * of the rules is analysed by every rule; --lang-ext extensions must count
   * as language extensions here too, or a '.module' PHP file would be run by
   * every rule, including a JavaScript one.
   *)
  let has_a_rule_language_extension (file : Fpath.t) : bool =
    add_typescript_to_javascript_rules_hack rules
    |> List.exists (fun (rule : Rule.t) ->
           Filter_target.filter_target_for_xlang ~extra_exts
             rule.target_analyzer file)
  in
  let conf =
    {
      Find_targets.default_conf with
      always_select_explicit_targets = true;
      lang_extra_exts = extra_exts;
      explicit_targets =
        files |> List_.exclude has_a_rule_language_extension
        |> Find_targets.Explicit_targets.of_list;
    }
  in
  let targets =
    List_.map
      (fun (fpath : Fpath.t) : Target_and_root.t ->
        { target_fpath = fpath; project_root = None;
          target_proj_path = Not_in_project })
      files
  in
  targets_and_rules_of_lang_jobs (split_jobs_by_language conf rules targets)

(*************************************************************************)
(* SCA targeting *)
(*************************************************************************)

(* TODO: port subproject_matchers.py
 * TODO(matthew): We'll ultimately need to do something different, because
 * right now if a lockfile is ignored by .semgrepignore, it should still
 * be possible to produce reachable findings that reference that lockfile,
 * though we won't produce any lockfile-only findings for it
 *)
let find_lockfiles (targets : Fpath.t list) : Lockfile.t list =
  targets
  |> List_.filter_map (fun (target : Fpath.t) ->
         let res =
           match Fpath.basename target with
           | "package-lock.json" ->
               Some (Lockfile.mk_lockfile Out.NpmPackageLockJson target)
           | _else_ -> None
         in
         res
         |> Option.iter (fun (lockfile : Lockfile.t) ->
                Logs.debug (fun m ->
                    m "found lockfile %s" (Lockfile.show lockfile)));
         res)

(* TODO: take just Target.regular instead
 * TODO: port subproject_matchers.py and more
 * TODO: we should use the path in the lockfile and the path in the
 *  target to associate the most precise lockfile.
 * TODO: the code below is wrong; it's just a v0 to get a demo working;
 * it will just attach the very first lockfile we found to every single
 * JS target.
 *)
let add_possibly_lockfile_to_regular_target (lockfiles : Lockfile.t list)
    (targets : Target.t list) : Target.t list =
  lockfiles
  |> List.fold_left
       (fun acc (lockfile : Lockfile.t) ->
         acc
         |> List_.map (fun (target : Target.t) ->
                match target with
                | Lockfile _ -> target
                | Regular
                    ({ analyzer = Xlang.L (Lang.Js, _); lockfile = None; _ } as
                     regular) ->
                    Regular { regular with lockfile = Some lockfile }
                | Regular _ -> target))
       targets

(*************************************************************************)
(* Input/output adapters to Core_scan input/output *)
(*************************************************************************)

(* input adapter to Core_scan.scan *)
let core_scan_config_of_conf (conf : conf) : Core_scan_config.t =
  match conf with
  | {
   num_jobs;
   timeout;
   dynamic_timeout;
   dynamic_timeout_max_multiplier;
   dynamic_timeout_unit_kb;
   allow_rule_timeout_control;
   timeout_threshold;
   max_memory_mb;
   interfile_timeout;
   max_match_per_file;
   optimizations;
   matching_explanations;
   taint_intrafile;
   effect_guards;
   taint_liveness;
   enable_interfile;
   taint_interfile_depth;
   disable_intrafile;
   interfile_dedup_by;
   nosem = _TODO;
   strict;
   time_flag;
   inline_metavariables;
   engine_config;
   (* TODO *)
   dataflow_traces = _;
  } ->
      (* We do our own output in osemgrep, no need for Core_scan.scan() output *)
      let output_format = Core_scan_config.NoOutput in
      let filter_irrelevant_rules = optimizations in
      {
        ncores = Domainslib_.num_domains_of_jobs num_jobs;
        output_format;
        inline_metavariables;
        timeout;
        dynamic_timeout;
        dynamic_timeout_max_multiplier;
        dynamic_timeout_unit_kb;
        allow_rule_timeout_control;
        timeout_threshold;
        max_memory_mb;
        interfile_timeout;
        filter_irrelevant_rules;
        matching_explanations;
        taint_intrafile;
        effect_guards;
        taint_liveness;
        enable_interfile;
        disable_intrafile;
        taint_interfile_depth;
        interfile_dedup_by;
        scanning_roots = [];
        strict;
        report_time = time_flag;
        (* set later in mk_core_run_for_osemgrep *)
        matching_conf = Match_patterns.default_matching_conf;
        target_source = Targets [];
        rule_source = Rules [];
        file_match_hook = None;
        progress_hook = None;
        engine_config = engine_config;
        (* same than in Core_scan_config.default
         * alt: we could use a 'Core_scan_config.default with ...' but better
         * to list all the fields.
         *)
        equivalences_file = None;
        respect_rule_paths = true;
        max_match_per_file;
        (* Overridden in [mk_core_run_for_osemgrep] with the scan's actual
           conf; the default keeps [core_scan_config_of_conf] usable alone. *)
        targeting_conf = Find_targets.default_conf;
      }

(* output adapter to Core_scan.scan.
 * LATER: we want to avoid this intermediate data structure but
 * for now that's what pysemgrep used to get so simpler to return it.
 *)
let mk_result ?(inline = false) ?(interfile_dedup_by = Core_match.Sink)
    (all_rules : Rule.rule list) (res : Core_result.t) : result =
  (* similar to Core_command.output_core_results code *)
  let scanned = res.scanned |> List_.map Target.internal_path |> Set_.of_list in
  let match_results =
    Core_json_output.core_output_of_matches_and_errors ~inline
      ~interfile_dedup_by res
  in
  (* TOPORT? or move in semgrep-core so get info ASAP
     if match_results.skipped_targets:
         for skip in match_results.skipped_targets:
             if skip.rule_id:
                 rule_info = f"rule {skip.rule_id}"
             else:
                 rule_info = "all rules"
             logger.verbose(
                 f"skipped '{skip.path}' [{rule_info}]: {skip.reason}: {skip.details}"
             )
  *)
  {
    core = match_results;
    hrules = Rule.hrules_of_rules all_rules;
    scanned;
    interfile_dedup_by;
  }

(*************************************************************************)
(* Entry point *)
(*************************************************************************)

(* Core_scan.core_scan_func adapter for osemgrep *)
let mk_core_run_for_osemgrep (core_scan_func : Core_scan.func) : func =
  let run ?file_match_hook ?(on_plan : (Scan_plan.t -> unit) option)
      ?(on_lang_jobs : (Lang_job.t list -> unit) option)
      ?(progress_hook : (Core_scan_config.progress -> unit) option)
      ?(content_path : (Fpath.t -> Fpath.t) option)
      ~(git_repo : bool)
      ~(scanning_roots : Scanning_root.directory list) (conf : conf)
      (targeting_conf : Find_targets.conf)
      (matching_conf : Match_patterns.matching_conf)
      (rules_and_invalid : Rule_error.rules_and_invalid)
      (targets : Target_and_root.t list) : Core_result.result_or_exn =
    (*
       At this point, we already have the full list of targets. These targets
       will populate the 'target_source' field of the config object
       (after splitting into "languages").
       This mode doesn't tolerate scanning roots. This is checked in
       Core_scan.ml.
    *)
    let valid_rules, invalid_rules = rules_and_invalid in
    (* Deduplicate rules for a correct rule count and avoid redundant
       work or findings.
       TODO: do this even earlier? *)
    let valid_rules =
      valid_rules
      |> List_.deduplicate_gen ~get_key:(fun r ->
             Rule_ID.to_string (fst r.Rule.id))
    in
    let rule_errors : Core_error.t list =
      invalid_rules |> List_.map Core_error.error_of_invalid_rule
    in
    (* LATER: Martin says there's no fundamental reason to split
       a scanning job by programming language. Several optimizations
       are possible based on target project structure, number and diversity
       of rules, presence of rule-specific include/exclude patterns etc.
       Right now we're constrained by the pysemgrep/semgrep-core interface
       that requires a split by "language". While this interface is still
       in use, bypassing it without removing it seems complicated.
       See https://www.notion.so/r2cdev/Osemgrep-scanning-algorithm-5962232bfd74433ba50f97c86bd1a0f3
    *)
    let lang_jobs =
      split_jobs_by_language ?content_path targeting_conf valid_rules targets
    in
    let rules_with_targets =
      lang_jobs |> List.concat_map (fun { Lang_job.rules; _ } -> rules)
    in
    on_lang_jobs
    |> Option.iter (fun (on_lang_jobs : Lang_job.t list -> unit) ->
           on_lang_jobs lang_jobs);
    (* the targets are those tracked by git only when git listed them and
       its exclusions were respected *)
    on_plan
    |> Option.iter (fun (on_plan : Scan_plan.t -> unit) ->
           on_plan
             (Scan_plan.of_lang_jobs ~rules:valid_rules
                ~num_targets:(List.length targets)
                ~tracked_by_git:(targeting_conf.respect_gitignore && git_repo)
                lang_jobs));
    let code_targets, applicable_rules =
      targets_and_rules_of_lang_jobs ?content_path lang_jobs
    in
    let target_fpaths =
      List_.map
        (fun ({ target_fpath; _ } : Target_and_root.t) ->
          content_of ?content_path target_fpath)
        targets
    in
    let lockfiles = find_lockfiles target_fpaths in
    let final_targets =
      add_possibly_lockfile_to_regular_target lockfiles code_targets
      @ (lockfiles |> List_.map (fun x -> Target.Lockfile x))
    in
    Logs.debug (fun m ->
        m "core runner: %i applicable rules of %i valid rules, %i invalid rules"
          (List.length applicable_rules)
          (List.length valid_rules)
          (List.length invalid_rules));
    let config : Core_scan_config.t =
      {
        (core_scan_config_of_conf conf) with
        file_match_hook;
        progress_hook;
        target_source = Targets final_targets;
        rule_source = Rules applicable_rules;
        matching_conf;
        (* Pass the scan's targeting conf so projidx (the interfile
           call-graph builder) sees the same file universe as targeting. *)
        targeting_conf;
        scanning_roots;
      }
    in
    (* !!!!Finally! this is where we branch to semgrep-core core scan fun!!! *)
    let/ res = core_scan_func config in
    (* Reinject rule errors *)
    let res =
      {
        res with
        errors = rule_errors @ res.errors;
        skipped_rules = invalid_rules @ res.skipped_rules;
        rules_with_targets;
      }
    in
    Ok res
  in
  { run }
[@@profiling]
