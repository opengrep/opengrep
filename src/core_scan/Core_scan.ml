(* Yoann Padioleau
 *
 * Copyright (C) 2020-2024 Semgrep Inc.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)
open Common
open Fpath_.Operators
module PM = Core_match
module E = Core_error
module ESet = Core_error.ErrorSet
module MR = Mini_rule
module R = Rule
module Out = Semgrep_output_v1_j
module TLS = Thread_local_storage

(*****************************************************************************)
(* Purpose *)
(*****************************************************************************)
(* A "Core" scan.
 *
 * ## pysemgrep vs semgrep-core
 *
 * When invoked by `pysemgrep`, `semgrep-core` will always be passed
 * `-rules` and `-targets`.
 * While the `rules` file is just the collection of rules, the `targets` file
 * describes the mapping of targets to rules.
 * `semgrep-core` follows the target-to-rulemappings without validation
 * or filtering.
 *
 * ## Performance
 *
 * The main components of performance can generally be broken down into:
 *
 * - rule parse time
 * - target parse time
 * - match time
 *   - pattern match time
 *   - formula evaluation time
 *
 * The `-json_time` output includes timings for the three broad components. In
 * general (at least at the time this was written), target parsing takes the
 * longest. Matching does not usually take long, though it can when there are
 * many general patterns (e.g. `$X`) that require going deep
 *(e.g. multiple `...` or `<... $X ...>`). Also, getting the range of a
 * large sub-AST can be slow because it requires collecting all the tokens in
 * that sub-AST. Most of the rules that take longest are generic rules,
 * however, because they run on every file.
 *
 * ## Memory usage
 *
 * Semgrep uses memory liberally. The main components of memory usage can
 * generally be broken down into:
 *
 * - rule parsing
 * - targets file parsing
 *   - in addition to saving the targets, we seem to keep around the
 *     buffer used to parse it
 * - running each target (this should not accumulate)
 *   - parsing the target
 *   - saving the pattern results
 *   - collecting the output for each target
 *   - other memory used while matching
 * - saving the output for each target
 * - some unknown accumulation that happens while running targets but goes
 *   away if we run `Gc.full_major` after each target
 * - creating the final output
 *
 * Of these, the memory used by rule parsing and targets file parsing has an
 * outsized impact on the memory used by multi-process runs because those two
 * structures are used by every process. (They are only read from, but they
 * end up getting copied into the process during garbage collection.) In
 * particular, the targets file is O(num_rules \* num_targets).
 *
 * If we need to reduce memory further, some options include:
 *
 * - Reduce memory used by rule parsing? (Have not investigated but from my
 *   personal profiling this seems too high)
 * - Further streamline the targets file and fix the problem with the buffer
 * - Investigate the unknown accumulation
 * - Compress non-necessary output (namely, `-json_time` is passed by default)
 * - Stream the outputs instead of collecting them and outputting them at the
 *   end
 *
 * For profiling, a useful module is `mem_usage`. See physical memory used in
 * total and by each object with:
 *
 * ```ocaml
 * let phys_mem () = Mem_usage.prettify_bytes (Mem_usage.((info ()).process_physical_memory))
 * let obj_size o = Mem_usage.prettify_bytes (Obj.reachable_words (Obj.repr o) * 8)
 * ```
 *
 * Note that `obj_size` may inadvertently prevent an object from being freed.
 *
 * Additionally, OCaml provides `Spacetime` for certain compilers.
 *It works best on Linux machines.
 *
 * We also have had stack overflows. OCaml <=4.14.0, we avoided this using
 * `List_.map`, which is tail-recursive, instead of `List.map`.
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(* The type of the semgrep core scan. We define it here so that
   semgrep and semgrep-proprietary use the same definition *)
type func = Core_scan_config.t -> Core_result.result_or_exn

(* TODO: stdout (sometimes) *)
type caps = < Cap.fork ; Cap.time_limit ; Cap.memory_limit >

(* Type of the per-target callback of a scan, given the target and the
   rules selected for it.

   A target handler returns (matches, was_scanned) where was_scanned indicates
   whether at least one rule applied to the target since the target could
   be excluded by all the rules via per-rule include/exclude patterns.
   alt: baking this flag into match_result type would lead to even worse
   complexity

   Remember that a target handler may run in another domain.
*)
type target_handler =
  Target.t -> Rule.t list -> Core_result.matches_single_file * bool

(* The rules that apply to a target: those a per-target job runs on it and
   those handled by interfile dispatch. A target with no per-target rule
   gets no job; it is reported as scanned when an interfile rule applies to
   it. *)
type target_rules = { per_target : Rule.t list; interfile : Rule.t list }

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(*****************************************************************************)
(* Pysemgrep progress bar *)
(*****************************************************************************)
(* LATER: remove once osegmrep is fully done *)

(* TODO: suspicious: this runs in a child process. Please explain how it's
   safe to write a dot on stdout in a child process and why it's mixed with
   JSON output.
*)
(* HACK: This sometimes fails with Domains. We get newlines, and sometimes .. then
 * newline with no dot. Exit code is 0 but because of this the scan fails. This
 * is a little weird since we flush on the string, but it seems it can be interleaved
 * so it does not always work. *)
let print_cli_progress (config : Core_scan_config.t) : unit =
  (* Print when each file is done so the Python progress bar knows *)
  match config.output_format with
  | Json true -> Mutex.protect Logs_.logs_mutex (fun () -> UConsole.print ".")
  | _ -> ()

(*****************************************************************************)
(* Timeout *)
(*****************************************************************************)

(* Certain patterns may be too general and match too many times on big files.
 * This does not cause a Timeout during parsing or matching, but returning
 * a huge number of matches can stress Core_json_output.
 * and anyway is probably a sign that the pattern should be rewritten.
 *)
let filter_files_with_too_many_matches_and_transform_as_timeout
    max_match_per_file matches =
  let per_files =
    matches
    |> List_.map (fun ({ pm; _ } as m : Core_result.processed_match) ->
           (pm.path.internal_path_to_content, m))
    |> Assoc.group_assoc_bykey_eff
  in

  let offending_file_list =
    per_files
    |> List_.filter_map (fun (file, xs) ->
           if List.length xs > max_match_per_file then Some file else None)
  in
  let offending_files = Hashtbl_.hashset_of_list offending_file_list in

  let per_files_offending_tbl =
    Hashtbl_.hash_of_list (List.filter
                             (Fun.compose (Hashtbl.mem offending_files) fst)
                             per_files)
  in

  let new_matches =
    matches
    |> List_.exclude (fun ({ pm; _ } : Core_result.processed_match) ->
           Hashtbl.mem offending_files pm.path.internal_path_to_content)
  in

  let new_errors, new_skipped =
    offending_file_list
    |> List_.map (fun (file : Fpath.t) ->
           (* logging useful info for rule writers *)
           Logs.warn (fun m ->
               m "too many matches on %s, generating exn for it" !!file);
           let sorted_offending_rules =
             let matches = Hashtbl.find per_files_offending_tbl file in
             matches
             |> List_.map (fun ({pm = m; _} : Core_result.processed_match) ->
                    let rule_id = m.rule_id in
                    ((rule_id.id, rule_id.pattern_string), m))
             |> Assoc.group_assoc_bykey_eff
             |> List_.map (fun (k, xs) -> (k, List.length xs))
             |> Assoc.sort_by_val_highfirst
             (* nosemgrep *)
           in
           let offending_rules = List.length sorted_offending_rules in
           let biggest_offending_rule =
             match sorted_offending_rules with
             | x :: _ -> x
             | _ -> assert false
           in
           let (id, pat), cnt = biggest_offending_rule in
           Logs.warn (fun m ->
               m "most offending rule: id = %s, matches = %d, pattern = %s"
                 (Rule_ID.to_string id) cnt pat);

           (* todo: we should maybe use a new error: TooManyMatches of int * string*)
           let loc = Tok.first_loc_of_file file in
           let error =
             E.mk_error ~rule_id:id
               ~msg:
                 (spf
                    "%d rules result in too many matches, most offending rule \
                     has %d: %s"
                    offending_rules cnt pat)
               ~loc Out.TooManyMatches
           in
           let skipped =
             sorted_offending_rules
             |> List_.map (fun (((rule_id : Rule_ID.t), _pat), n) ->
                    let details =
                      Some
                        (spf
                           "found %i matches for rule %s, which exceeds the \
                            maximum of %i matches."
                           n
                           (Rule_ID.to_string rule_id)
                           max_match_per_file)
                    in
                    {
                      Semgrep_output_v1_t.path = file;
                      reason = Too_many_matches;
                      details;
                      rule_id = Some rule_id;
                    })
           in
           (error, skipped))
    |> List_.split
  in
  (new_matches, new_errors, List_.flatten new_skipped)
[@@profiling "Run_semgrep.filter_too_many_matches"]

(*****************************************************************************)
(* File targeting *)
(*****************************************************************************)

(* In some context, a target passed in might have disappeared, or have been
 * encoded in the wrong way in the Inputs_to_core.atd (for example
 * in the case of filenames with special unicode bytes in it), in which case
 * Common2.filesize above would fail and crash the whole scan as the
 * raised exn is outside the handle_target_with_protection
 * big try. This is why it's better to filter those problematic targets
 * early on.
 *)
let filter_existing_targets (targets : Target.t list) :
    Target.t list * Out.skipped_target list =
  targets
  |> Either_.partition (fun (target : Target.t) ->
         let internal_path = Target.internal_path target in
         if Sys.file_exists !!internal_path then Left target
         else
           match Target.origin target with
           | File path ->
               Logs.warn (fun m -> m "skipping %s which does not exist" !!path);
               Right
                 {
                   Semgrep_output_v1_t.path;
                   reason = Nonexistent_file;
                   details = Some "File does not exist";
                   rule_id = None;
                 }
           | GitBlob { sha; _ } ->
               Right
                 {
                   Semgrep_output_v1_t.path = Target.internal_path target;
                   reason = Nonexistent_file;
                   details =
                     Some
                       (spf "Issue creating a target from git blob %s"
                          (Digestif.SHA1.to_hex sha));
                   rule_id = None;
                 })

(* Compute the set of targets, either by reading what was passed
 * in -targets or passed by osemgrep in Targets.
 *)
let targets_of_config (config : Core_scan_config.t) :
    Target.t list * Out.skipped_target list =
  match config.target_source with
  | Targets x -> x |> filter_existing_targets
  | Target_file target_file ->
      UFile.read_file target_file
      |> Out.targets_of_string
      |> List_.map Target.target_of_target
      |> filter_existing_targets

(*****************************************************************************)
(* Parsing *)
(*****************************************************************************)

let parse_and_resolve_name ~(mark_types_and_modules : bool) (lang : Lang.t)
    (fpath : Fpath.t) :
    AST_generic.program * Tok.location list =
  let { Parsing_result2.ast; skipped_tokens; _ } =
    Logs_.with_debug_trace ~__FUNCTION__ (fun () ->
        Logs.debug (fun m ->
            m "Parsing (and naming) %s (with lang %s)" !!fpath
              (Lang.to_string lang));
        Parse_target.parse_and_resolve_name ~mark_types_and_modules lang fpath)
  in
  (ast, skipped_tokens)

(* The set of all lang analyzers present in targets; used in rules_from_config
 * for filtering.
 *)
let mk_analyzer_set targets =
  let analyzer_set = Hashtbl.create 32 in
  List.iter
    (fun target ->
      let langs =
        Option.fold (Target.analyzer target) ~none:[] ~some:Xlang.to_langs
      in
      List.iter (fun lang -> Hashtbl.add analyzer_set lang ()) langs)
    targets;
  analyzer_set

(* Lang heuristic to determine if a rule is relevant or can be filtered out *)
let is_rule_used_by_targets analyzer_set (rule : Rule.t) =
  match rule.target_analyzer with
  | Xlang.L (l, ls) -> List.exists (Hashtbl.mem analyzer_set) (l :: ls)
  | _ -> true

(* Opt(rules): we observed in some traces that large rulesets (e.g p/default)
 * are live in the major heap from start of parsing till program exit, which
 * increases max-RSS. We can filter some irrelevant rules with a heuristic:
 *
 *  if a rule is for a language that isn't present in any of the targets (i.e
 *  a python rule for a javascript project), then that rule won't apply and we
 *  can get rid of it!
 *
 * TODO: currently, this is being done by extracting analyzers from our targets,
 * however we should instead filter by rule_ids (i.e if a rule_id isn't mapped
 * to any of the targets, then we can filter out the rule), but currently:
 * Target.t only has analyzer info attached to each code target; we should
 * probably augment Target.t to also carry rule_ids that we map to each target
 *
 * Reasoning: Due to excludes, we can still parse a rule that doesn't apply to
 * any file, however we won't be able to filter it as we only look at analyzers
 * as a proxy to figure out what rules will be run.
 *)
let filter_rules_by_targets_analyzers rules targets =
  let analyzer_set = mk_analyzer_set targets in
  let rules_filtered =
    List.filter (is_rule_used_by_targets analyzer_set) rules
  in
  rules_filtered

(* for -rules *)
let rules_of_config ~filter_by_targets (config : Core_scan_config.t) :
    Rule_error.rules_and_invalid =
  let rules, invalid_rules =
    match config.rule_source with
    | Core_scan_config.Rule_file file -> (
        Logs.info (fun m -> m "Parsing rules in %s" !!file);
        match Parse_rule.parse_and_filter_invalid_rules file with
        | Ok (rules, invalid_rules) ->
            ( List_.map
                (Rule.apply_taint_flags ~taint_intrafile:config.taint_intrafile
                   ~disable_intrafile:config.disable_intrafile
                   ~enable_interfile:config.enable_interfile)
                rules,
              invalid_rules )
        | Error e ->
            failwith ("Error in parsing: " ^ Rule_error.string_of_error e))
    | Core_scan_config.Rules rules -> (rules, [])
  in
  if not filter_by_targets then (rules, invalid_rules)
  else
    let targets, _ = targets_of_config config in
    (filter_rules_by_targets_analyzers rules targets, invalid_rules)
[@@trace]

(* TODO? this is currently deprecated, but pad still has hope the
 * feature can be resurrected.
 *)
let parse_equivalences equivalences_file =
  match equivalences_file with
  | None -> []
  | Some file -> Parse_equivalences.parse file
[@@profiling]

(*****************************************************************************)
(* logging/telemetry *)
(*****************************************************************************)

let log_scan_inputs (_config : Core_scan_config.t) ~targets ~skipped ~valid_rules
    ~invalid_rules =
  (* Add information to the trace *)
  let num_rules = List.length valid_rules in
  let num_targets = List.length targets in
  let num_skipped = List.length skipped in
  Logs.info (fun m ->
      m "scan: processing %d files (skipping %d), with %d rules (skipping %d )"
        num_targets num_skipped num_rules
        (List.length invalid_rules));
  ()

let log_scan_results (_config : Core_scan_config.t) (res : Core_result.t)
    ~scanned_targets ~skipped_targets =
  (* TODO: delete this comment and -stat_matches.
   * note: uncomment the following and use semgrep-core -stat_matches
   * to debug too-many-matches issues.
   * Common2.write_value matches "/tmp/debug_matches";
   *)
  let num_matches = List.length res.processed_matches in
  let num_errors = List.length res.errors in
  Logs.debug (fun m ->
      m "scan: found %d matches, %d errors (scanned %d targets, skipped %d)"
        num_matches num_errors
        (List.length scanned_targets)
        (List.length skipped_targets));
  ()

(* This is used to generate warnings in the logs
 * when we exceed or are close to exceed the memory limit.
 *)
let get_context_for_memory_limit target () =
  let origin = Target.origin target in
  match TLS.get_default ~default:(fun () -> None) Rule.last_matched_rule with
  | None -> Origin.to_string origin
  | Some rule_id ->
      spf "%s on %s" (Rule_ID.to_string rule_id) (Origin.to_string origin)

let log_critical_exn_and_last_rule () =
  (* TODO? why we use Match_patters.last_matched_rule here
     * and below Rule.last_matched_rule?
  *)
  (* The rule id is the one of Rule.last_matched_rule: the id of the mini
     rule of Match_patterns.last_matched_rule is the process-wide counter of
     the patterns, which means nothing to the user. *)
  (match TLS.get_default ~default:(fun () -> None) Rule.last_matched_rule with
  | None -> ()
  | Some rule_id ->
      Logs.warn (fun m ->
          m "critical exn while matching rule %s" (Rule_ID.to_string rule_id)));
  match (TLS.get_default ~default:(fun () -> None) Match_patterns.last_matched_rule) with
  | None -> ()
  | Some rule ->
      Logs.debug (fun m -> m "full pattern is: %s" rule.MR.pattern_string);
      ()

let errors_of_timeout_or_memory_exn (exn : exn) (target : Target.t) : ESet.t =
  let internal_path = Target.internal_path target in
  let origin = Target.origin target in
  let loc = Tok.first_loc_of_file internal_path in
  match exn with
  | Match_rules.File_timeout rule_ids ->
      (* the report of the scan states the timeouts *)
      Logs.info (fun m -> m "Timeout on %s" (Origin.to_string origin));
      (* TODO what happened here is several rules
         timed out while trying to scan a file.
         Which heuristically indicates that the
         file is probably the problem. Once we get
         rid of the python wrapper we should
         improve the error message displayed to
         clearly state that someone investigating
         should assume the timeout is due to the
          file
      *)
      rule_ids
      |> List_.map (fun error_rule_id ->
             E.mk_error ~rule_id:error_rule_id ~loc Out.Timeout)
      |> ESet.of_list
  | Out_of_memory ->
      Logs.warn (fun m -> m "OutOfMemory on %s" (Origin.to_string origin));
      ESet.singleton
        (E.mk_error ~msg:"Heap space exceeded"
           ?rule_id:(TLS.get_default ~default:(fun () -> None) Rule.last_matched_rule)
           ~loc Out.OutOfMemory)
  | Stack_overflow ->
      Logs.warn (fun m -> m "StackOverflow on %s" (Origin.to_string origin));
      ESet.singleton
        (E.mk_error ~msg:"Stack overflow"
           ?rule_id:(TLS.get_default ~default:(fun () -> None) Rule.last_matched_rule)
           ~loc Out.StackOverflow)
  | Memory_limit.ExceededMemoryLimit msg ->
      Logs.warn (fun m -> m "ExceededMemoryLimit on %s" (Origin.to_string origin));
      ESet.singleton
        (E.mk_error ~msg
           ?rule_id:(TLS.get_default ~default:(fun () -> None) Rule.last_matched_rule)
           ~loc Out.OutOfMemory)
  | _ -> raise Impossible

(*****************************************************************************)
(* Iteration helpers *)
(*****************************************************************************)

let handle_target_with_protection
    (caps : < Cap.memory_limit ; .. >)
    (config : Core_scan_config.t)
    (handle_target : target_handler)
    (target : Target.t)
    (rules_of_target : Target.t -> Rule.t list)
    : Core_profiling.file_profiling Core_result.match_result * Target.t option =
  let internal_path = Target.internal_path target in
  let noprof = Core_profiling.empty_partial_profiling internal_path in
  Logs.debug (fun m ->
      m "Core_scan analyzing %a" Target.pp_debug target);
  let (res, was_scanned), run_time =
    Core_profiling.with_time (fun () ->
        try
          Memory_limit.run_with_global_memory_limit
            (caps :> < Cap.memory_limit >)
            ~get_context:(get_context_for_memory_limit target)
            ~mem_limit_mb:config.max_memory_mb
            (fun () ->
              (* we used to call Time_limit.set_timeout() here, but
               * this is now done in Match_rules.check() because we
               * now timeout per rule, not per file since pysemgrep
               * passed all the rules to semgrep-core.
               *)
              (* an exception before any rule runs on this target,
                 e.g. while parsing it, must not be attributed to
                 the last rule of the previous target *)
              TLS.set Rule.last_matched_rule None;
              let res, was_scanned =
                handle_target target (rules_of_target target)
              in
              (* old: This was to test -max_memory, to give a chance
               * to Gc.create_alarm to run even if the program does
               * not even need to run the Gc. However, this has a
               * slow perf penality on small programs, which is why
               * it's better to keep guarded when you're
               * not testing -max_memory.
               * if config.test then Gc.full_major ();
               *)
              (res, was_scanned))
        with
        (* note that exn_to_error called further below already handles
         * Timeout and would generate a TimeoutError code for it,
         * but we intercept Timeout here to give a better diagnostic.
         *)
        | (Match_rules.File_timeout _ | Out_of_memory | Stack_overflow
          | Memory_limit.ExceededMemoryLimit _) as exn ->
            log_critical_exn_and_last_rule ();
            let errors = errors_of_timeout_or_memory_exn exn target in
            (* we got an exn on the target so definitely we tried to
             * process the target
             *)
            (Core_result.mk_match_result [] errors noprof, true)
        (* convert all other exns (e.g., a parse error in a target file)
         * in an empty match result with errors, so that one error in
         * one target file does not abort the whole scan and the
         * semgrep-core program.
         *)
        | exn when not !Flag_semgrep.fail_fast ->
            let e = Exception.catch exn in
            Logs.debug (fun m ->
                m "exception on %s (%s)" !!internal_path
                  (Exception.to_string e));
            let errors =
              ESet.singleton (E.exn_to_error ~file:internal_path e)
            in
            (Core_result.mk_match_result [] errors noprof, true))
  in
  let scanned_target = if was_scanned then Some target else None in
  (Core_result.add_run_time run_time res, scanned_target)

(*****************************************************************************)
(* Rule selection *)
(*****************************************************************************)

(* This is also used by semgrep-proprietary. *)
let rules_for_analyzer ~analyzer rules =
  rules
  |> List.filter (fun (r : Rule.t) ->
         (* Don't run a Python rule on a JavaScript target *)
         Xlang.is_compatible ~require:analyzer ~provide:r.target_analyzer)

(* This is also used by semgrep-proprietary. *)
(* TODO: reduce memory allocation by using only one call to List.filter?
   or something even better to reduce the time spent on each target in
   case we have a high number of rules and a high fraction of irrelevant
   rules? *)
let rules_for_target ~analyzer ~products ~(matched_paths : string list)
    ~respect_rule_paths rules =
  let rules = rules_for_analyzer ~analyzer rules in
  let rules =
    rules
    |> List.filter (fun r ->
           products |> List.exists (Out.equal_product r.Rule.product))
  in
  if respect_rule_paths then
    rules
    |> List.filter (fun (r : R.rule) ->
           (* Honor per-rule include/exclude.
              * Note that this also done in pysemgrep, but we need to do it
              * again here for osemgrep which use a different file targeting
              * strategy.
           *)
           Filter_target.rule_applies r.paths matched_paths)
  else rules

(*****************************************************************************)
(* SCA *)
(*****************************************************************************)

let lockfile_xtarget_resolve (manifest : Manifest.t option)
    (lockfile : Lockfile.t) : Lockfile_xtarget.t =
  Lockfile_xtarget.resolve Parse_lockfile.parse_manifest Parse_lockfile.parse
    lockfile manifest

let rules_for_lockfile_kind ~lockfile_kind rules =
  rules
  |> List_.filter_map (fun ({ Rule.dependency_formula; _ } as r) ->
         let* formula = dependency_formula in
         let* ecosystem = Lockfile.kind_to_ecosystem_opt lockfile_kind in
         if
           formula
           |> List.exists (fun SCA_pattern.{ ecosystem = rule_ecosystem; _ } ->
                  Semgrep_output_v1_t.equal_ecosystem rule_ecosystem ecosystem)
         then Some (r, formula)
         else None)

let supply_chain_rules ~lockfile_kind ~respect_rule_paths
    ~(matched_paths : string list) rules =
  let rules = rules_for_lockfile_kind ~lockfile_kind rules in
  if respect_rule_paths then
    rules
    |> List.filter (fun ((r : R.rule), _) ->
           Filter_target.rule_applies r.paths matched_paths)
  else rules

let sca_rules_filtering (target : Target.regular) (rules : Rule.t list) :
    Rule.t list * Match_SCA_mode.dependency_match_table =
  let lockfile_xtarget_opt =
    target.lockfile |> Option.map (lockfile_xtarget_resolve None)
  in
  (* If a rule tried to a find a dependency match and failed, then it will
     never produce any matches of any kind *)
  let _skipped_supply_chain, rules_with_dep_matches =
    match lockfile_xtarget_opt with
    | None -> ([], rules |> List_.map (fun x -> (x, None)))
    | Some lockfile_target ->
        rules
        |> Match_SCA_mode.match_all_dependencies lockfile_target
        |> Either_.partition (function
             | rule, Some [] -> Left rule
             | x -> Right x)
  in
  let dependency_match_table =
    rules_with_dep_matches
    |> List_.filter_map (function
         | _, None -> None
         | rule, Some dep_matches -> Some (fst rule.R.id, dep_matches))
    |> Hashtbl_.hash_of_list
  in

  let rules = rules_with_dep_matches |> List_.map fst in
  (rules, dependency_match_table)

(* The options of the scan flags, which
   Match_env.adjust_xconfig_with_rule_options merges with the options of
   each rule. *)
let rule_options_of_config (config : Core_scan_config.t) : Rule_options.t =
  {
    Rule_options.default with
    taint_intrafile = config.taint_intrafile && not config.disable_intrafile;
    effect_guards = config.effect_guards;
    taint_interfile_depth = config.taint_interfile_depth;
  }

let interfile_xconfig (config : Core_scan_config.t)
    ~(equivs : Equivalence.equivalences)
    : Match_env.xconfig =
  { Match_env.config = rule_options_of_config config;
    equivs;
    nested_formula = false;
    matching_conf = config.matching_conf;
    matching_explanations = false;
    filter_irrelevant_rules = NoPrefiltering;
    taint_liveness = config.taint_liveness;
  }

(*****************************************************************************)
(* a "core" scan *)
(*****************************************************************************)

(* build the per-target callback *)
let mk_target_handler (caps : < Cap.time_limit >) (config : Core_scan_config.t)
    ~equivs
    (prefilter_cache_opt : Match_env.prefilter_config) : target_handler =
 fun target rules ->
  match target with
  | Lockfile ({ path; kind } as lockfile) ->
      (* TODO: (sca) we always pass None as the manifest target here, but this
       * code path only applies to Supply Chain scans in the core which we
       * never use. We should pass the real manifest here.
       *)
      let lockfile_xtarget = lockfile_xtarget_resolve None lockfile in
      (* a lockfile carries no project path: its rules are matched against
         its path *)
      let matched_paths =
        Filter_target.matched_paths Target_and_root.Not_in_project
          (Origin.File path)
      in
      (* only rules with a dependency formula run here, so a dispatched
         interfile rule is never matched against a lockfile *)
      let rules =
        supply_chain_rules ~lockfile_kind:kind ~matched_paths
          ~respect_rule_paths:config.respect_rule_paths rules
      in
      let dep_matches =
        rules
        |> List_.map (fun (rule, dep_formula) ->
               Match_SCA_mode.check_rule rule lockfile_xtarget dep_formula)
      in
      let was_scanned = not (List_.null rules) in
      (* TODO: run all the right hooks *)
      (Core_result.collate_rule_results path dep_matches, was_scanned)
  | Regular ({ path = { internal_path_to_content = file; _ }; _ } as target) ->
      let was_scanned = not (List_.null rules) in

      (* TODO: can we skip all of this if there are no applicable
         rules? In particular, can we skip print_cli_progress? *)
      (* the marks of types and modules are read by the taint engine only *)
      let mark_types_and_modules =
        List.exists
          (fun (rule : Rule.t) ->
            match rule.mode with
            | `Taint _
            | `Steps _ ->
                true
            | `Search _
            | `Extract _
            | `SCA _ ->
                false)
          rules
      in
      let xtarget =
        Xtarget.resolve (parse_and_resolve_name ~mark_types_and_modules) target
      in
      let match_hook _ = () in
      let xconf =
        {
          Match_env.config = rule_options_of_config config;
          equivs;
          nested_formula = false;
          matching_conf = config.matching_conf;
          matching_explanations = config.matching_explanations;
          filter_irrelevant_rules = prefilter_cache_opt;
          taint_liveness = config.taint_liveness;
        }
      in
      let rules, dependency_match_table = sca_rules_filtering target rules in
      let timeout =
        let caps = (caps :> < Cap.time_limit >) in
        Some
          Match_rules.
            {
              timeout = config.timeout;
              allow_rule_timeout_control = config.allow_rule_timeout_control;
              dynamic_timeout = config.dynamic_timeout;
              dynamic_timeout_max_multiplier = config.dynamic_timeout_max_multiplier;
              dynamic_timeout_unit_kb = config.dynamic_timeout_unit_kb;
              threshold = config.timeout_threshold;
              caps;
            }
      in
      let matches : Core_result.matches_single_file =
        (* !!Calling Match_rules!! Calling the matching engine!! *)
        Match_rules.check ~match_hook ~timeout ~dependency_match_table xconf
          rules xtarget
      in
      (* So we can display matches incrementally in osemgrep!
       * Note that this is run in one of the domains, so the hook should
       * not rely on shared memory unless if done in a thread-safe way.
       *)
      config.file_match_hook |> Option.iter (fun hook -> hook file matches);
      print_cli_progress config;
      (matches, was_scanned)

module DLS = Domain.DLS

(* A target carries the size the scheduling took for it: that is the byte
   count --time reports, without a system call of its own. It does not carry
   the target's rules: the parallel map holds every item until the last one
   is done, so a list per item would stay live for the whole scan. The
   errors are those of the interfile parse of the target: the per-target
   rules parse it only when one of them passes its prefilter. *)
type scan_work_item =
  | Per_target of Target.t * int (* size in bytes *) * ESet.t
  | Interfile_rule of Interfile_dispatch.rule_state

(* The signatures of an interfile rule, with the time limit that its
   signature fixpoint and its chunks share under [--interfile-timeout]. *)
type interfile_rule_run = {
  sigs : Interfile_dispatch.rule_signatures;
  limit : Time_limit.shared_limit option;
}

type scan_work_result =
  | Target_result of
      Core_profiling.file_profiling Core_result.match_result * Target.t option
  | Interfile_signatures of interfile_rule_run option * E.t list

type scan_work_error =
  | Target_error of Target.t * ESet.t
  | Interfile_error of Rule_ID.t * Core_error.t

let report_progress (config : Core_scan_config.t)
    (p : Core_scan_config.progress) : unit =
  match config.progress_hook with
  | Some (hook : Core_scan_config.progress -> unit) -> hook p
  | None -> ()

(* [f] is one task of an interfile rule: its signature fixpoint or the
   analysis of a chunk of its files. None when the rule's time limit runs
   out. *)
let with_interfile_limits
    (caps : < Cap.memory_limit ; Cap.time_limit ; .. >)
    (config : Core_scan_config.t) (limit : Time_limit.shared_limit option)
    (rule_id : Rule_ID.t) (f : unit -> 'a) : 'a option =
  (* Run under the global memory limit so [--max-memory] applies to
     interfile dispatch too, and under the rule's [--interfile-timeout],
     which bounds the time during which at least one task of the rule runs;
     the per-target [--timeout] does not apply here. *)
  Memory_limit.run_with_global_memory_limit
    (caps :> < Cap.memory_limit >)
    ~get_context:(fun () ->
      spf "interfile rule %s" (Rule_ID.to_string rule_id))
    ~mem_limit_mb:config.max_memory_mb
    (fun () ->
      match limit with
      | None -> Some (f ())
      | Some limit ->
          Time_limit.with_shared_limit
            (caps :> < Cap.time_limit >)
            ~name:"Core_scan.interfile_timeout_function" limit f)

(* The findings of an interfile rule, reported through the match hook. *)
let stream_interfile_matches (config : Core_scan_config.t) (matches : PM.t list)
    : unit =
  (* Stream these like per-target matches.  [Output_format.Incremental] skips
     the final render on the assumption everything was already emitted through
     this hook, so an interfile match that never reaches it is counted in the
     totals and the exit code but never printed.  Grouped by file because the
     hook is documented per-file, even though the emitting rule spans several. *)
  config.file_match_hook
  |> Option.iter (fun hook ->
      matches
      |> Assoc.group_by (fun (pm : PM.t) ->
           pm.PM.path.Target.internal_path_to_content)
      |> List.iter (fun (file, pms) ->
          hook file
            (Core_result.mk_match_result pms ESet.empty
               (Core_profiling.empty_partial_profiling file))))

let handle_work_item
    (caps : < Cap.memory_limit ; Cap.time_limit ; .. >)
    (config : Core_scan_config.t)
    (target_handler : target_handler)
    ~(rules_of_target : Target.t -> Rule.t list)
    (item : scan_work_item) : scan_work_result =
  match item with
  | Per_target (target, file_size, interfile_parse_errors) ->
    (* Counted here rather than in [file_match_hook]: a target that raises
       or is skipped never reaches that hook, and interfile matches reach it
       for files that are not work items. *)
    let result, target_opt =
      Common.protect
        ~finally:(fun () -> report_progress config Core_scan_config.Target_done)
        (fun () ->
          handle_target_with_protection caps config target_handler target
            rules_of_target)
    in
    let result =
      Core_result.map_profiling
        (fun (p : Core_profiling.file_profiling) ->
          { p with file_size_bytes = Some file_size })
        result
    in
    let result =
      { result with
        Core_result.errors =
          ESet.union result.Core_result.errors interfile_parse_errors }
    in
    Target_result (result, target_opt)
  | Interfile_rule rs ->
    let rule_id = Interfile_dispatch.rule_id_of rs in
    let limit =
      if config.interfile_timeout > 0 then
        Some
          (Time_limit.create_shared_limit
             (float_of_int config.interfile_timeout))
      else None
    in
    (match
       with_interfile_limits caps config limit rule_id (fun () ->
           Interfile_dispatch.signature_fixpoint rs)
     with
     | Some sigs -> Interfile_signatures (Some { sigs; limit }, [])
     | None ->
         Interfile_signatures
           (None, [ Interfile_dispatch.rule_timeout_error rule_id ]))

let unified_exception_handler (item : scan_work_item) (e : Exception.t)
    : scan_work_error =
  match item with
  | Per_target (target, _size, interfile_parse_errors) ->
    let internal_path = Target.internal_path target in
    Logs.debug (fun m ->
        m "exception on %s (%s)" !!internal_path (Exception.to_string e));
    Target_error
      ( target,
        ESet.add (E.exn_to_error ~file:internal_path e) interfile_parse_errors
      )
  | Interfile_rule rs ->
    let rule_id = Interfile_dispatch.rule_id_of rs in
    Logs.debug (fun m ->
        m "interfile dispatch: exception on rule %s: %s"
          (Rule_ID.to_string rule_id)
          (Exception.to_string e));
    Interfile_error (rule_id, Interfile_dispatch.rule_error rule_id e)

let iter_unified_and_get_matches_and_exn_to_errors
    (caps : < Cap.fork ; Cap.memory_limit ; Cap.time_limit ; .. >)
    (config : Core_scan_config.t)
    (target_handler : target_handler)
    ~(interfile_rule_states : Interfile_dispatch.rule_state list)
    ~(skipped_tokens_of_target : Fpath.t -> Tok.location list)
    ~(target_rules : Target.t -> target_rules)
    (targets : Target.t list)
    : Core_profiling.file_profiling Core_result.match_result list
      * Target.t list
      * PM.t list
      * E.t list =
  let to_run, dispatched =
    targets
    |> List.fold_left
         (fun ((to_run : (Target.t * int * ESet.t) list),
               (dispatched : (Target.t * int * ESet.t) list))
              (target : Target.t) ->
           match target_rules target with
           | { per_target = []; interfile = [] } -> (to_run, dispatched)
           | { per_target; interfile } ->
               let path = Target.internal_path target in
               let interfile_parse_errors =
                 if List_.null interfile then ESet.empty
                 else
                   Parse_target.errors_from_skipped_tokens
                     (skipped_tokens_of_target path)
               in
               let item =
                 (target, UFile.filesize path, interfile_parse_errors)
               in
               if List_.null per_target then (to_run, item :: dispatched)
               else (item :: to_run, dispatched))
         ([], [])
  in
  (* Interfile tasks first (heaviest), then targets by decreasing size
     for greedy scheduling. *)
  let work_items =
    let interfile_items =
      List.map (fun (rs : Interfile_dispatch.rule_state) ->
        Interfile_rule rs)
        interfile_rule_states
    in
    let target_items =
      to_run
      |> List_.sort_by_key (fun (_, size, _) -> size) (Fun.flip Int.compare)
      |> List_.map
           (fun ((target : Target.t), (size : int),
                 (interfile_parse_errors : ESet.t)) ->
             Per_target (target, size, interfile_parse_errors))
    in
    interfile_items @ target_items
  in
  report_progress config
    (Core_scan_config.Scanning_started
       { targets = List.length to_run;
         interfile_rules = List.length interfile_rule_states });
  let dispatched_results =
    dispatched
    |> List_.map
         (fun ((target : Target.t), (size : int),
               (interfile_parse_errors : ESet.t)) ->
           let path = Target.internal_path target in
           Core_result.mk_match_result [] interfile_parse_errors
             (Core_profiling.empty_partial_profiling path)
           |> Core_result.add_run_time 0.0
           |> Core_result.map_profiling
                (fun (p : Core_profiling.file_profiling) ->
                  { p with file_size_bytes = Some size }))
  in
  (* Called in the worker, under the target's memory limit and error
     handling. [Per_target] does not carry the rules, for the memory reason
     given at [scan_work_item], so they are computed a second time after the
     classification above. *)
  let rules_of_target (target : Target.t) : Rule.t list =
    (target_rules target).per_target
  in
  let work_results =
    Parallel_targets.map_work_items
      (caps :> < Cap.fork >)
      config.ncores
      ~exception_handler:unified_exception_handler
      (handle_work_item
         (caps :> < Cap.memory_limit ; Cap.time_limit >) config target_handler
         ~rules_of_target)
      work_items
  in
  let file_results, scanned_targets, rev_interfile_signatures,
      interfile_rule_errors =
    List.fold_left
      (fun ((files :
               Core_profiling.file_profiling Core_result.match_result list),
            (scanned : Target.t list),
            (interfile : interfile_rule_run list),
            (rule_errors : E.t list))
        (result : (scan_work_result, scan_work_error) result) ->
        match result with
        | Ok (Target_result (res, target_opt)) ->
          let scanned' =
            match target_opt with
            | Some t -> t :: scanned
            | None -> scanned
          in
          (res :: files, scanned', interfile, rule_errors)
        | Ok (Interfile_signatures (Some run, errors)) ->
          (files, scanned, run :: interfile,
           List.rev_append errors rule_errors)
        | Ok (Interfile_signatures (None, errors)) ->
          report_progress config Core_scan_config.Interfile_rule_done;
          (files, scanned, interfile, List.rev_append errors rule_errors)
        | Error (Target_error (target, errors)) ->
          let internal_path = Target.internal_path target in
          let noprof =
            Core_profiling.empty_partial_profiling internal_path
          in
          let match_result =
            Core_result.mk_match_result [] errors noprof
          in
          (Core_result.add_run_time 0.0 match_result :: files,
           target :: scanned, interfile, rule_errors)
        | Error (Interfile_error (rule_id, err)) ->
          (* Surface the failure as an error rather than silently dropping
             findings. A rule spans many files, so the error carries the
             rule id and no path, and goes with the scan's errors rather
             than through a per-target result. *)
          Logs.warn (fun m ->
              m "interfile: rule %s failed; surfacing as error"
                (Rule_ID.to_string rule_id));
          report_progress config Core_scan_config.Interfile_rule_done;
          (files, scanned, interfile, err :: rule_errors))
      ( dispatched_results,
        List_.map
          (fun ((target : Target.t), (_ : int), (_ : ESet.t)) -> target)
          dispatched,
        [], [] )
      work_results
  in
  let interfile_signatures = List.rev rev_interfile_signatures in
  let interfile_matches, interfile_rule_errors =
    Interfile_dispatch.findings_of_rules
      (caps :> < Cap.fork >)
      ~ncores:config.ncores
      ~limit:
        {
          run =
            (fun (limit : Time_limit.shared_limit option)
                 (rule_id : Rule_ID.t) f ->
              with_interfile_limits
                (caps :> < Cap.memory_limit ; Cap.time_limit >)
                config limit rule_id f);
        }
      ~on_findings:(stream_interfile_matches config)
      (List_.map
         (fun (run : interfile_rule_run) -> (run.sigs, run.limit))
         interfile_signatures)
    |> List.fold_left
         (fun ((matches_acc, errors_acc) : PM.t list * E.t list)
              ((_rule_id, result) : Rule_ID.t * (PM.t list, E.t) result) ->
           report_progress config Core_scan_config.Interfile_rule_done;
           match result with
           | Error err -> (matches_acc, err :: errors_acc)
           | Ok matches -> (List.rev_append matches matches_acc, errors_acc))
         ([], interfile_rule_errors)
  in
  (List.rev file_results, List.rev scanned_targets, interfile_matches,
   interfile_rule_errors)

(* coupling: with Deep_scan.scan_aux() *)
let scan_exn (caps : < caps ; .. >) (config : Core_scan_config.t)
    (rules : Rule_error.rules_and_invalid * float) : Core_result.t =
  Logs.debug (fun m -> m "Core_scan.scan_exn %s" (Core_scan_config.show config));
  (* the rules *)
  let (valid_rules, invalid_rules), rules_parse_time = rules in
  Logs.debug (fun m ->
      m "core scan: %i valid rules, %i invalid rules" (List.length valid_rules)
        (List.length invalid_rules));

  let (rule_errors : E.t list) =
    invalid_rules |> List_.map E.error_of_invalid_rule
  in
  (* the targets *)
  let targets, skipped = targets_of_config config in

  (* !!Let's go!! *)
  log_scan_inputs config ~targets ~skipped ~valid_rules ~invalid_rules;
  let prefilter_cache_opt =
    if config.filter_irrelevant_rules then
      (* NOTE: In the fork based Parmap model, this is not really shared between
       * cores, but is shared on a per-core basis. Now it's shared between all cores,
       * but it's a DLS key, so each core will get another value for the cache. *)
      begin
        (* NOTE: This DLS key is created once, before we enter the parallel map path.
         * For baseline scanning, it does not need to be reset, because each invocation
         * of scan_exn gets a new key.
         *)
        let cache_dls = DLS.new_key (fun () -> Hashtbl.create (List.length valid_rules))
        in
        Match_env.PrefilterWithCache cache_dls
      end
    else NoPrefiltering
  in
  let equivs = parse_equivalences config.equivalences_file in
  let report_progress = report_progress config in
  (* The graph build runs before any target and can take most of the scan on
     a large project. Reported only when there is a graph to build, so that
     the phase does not change twice with nothing in between. *)
  let interfile_rule_ids =
    Interfile_dispatch.interfile_taint_rule_ids valid_rules
  in
  let has_interfile_work = not (List_.null interfile_rule_ids) in
  if has_interfile_work then
    report_progress Core_scan_config.Building_interfile_graph;
  let interfile_rule_states, interfile_languages_used, interfile_errors,
      skipped_tokens_of_target =
    Interfile_dispatch.build_rule_states
      (caps :> < Cap.fork ; Cap.time_limit ; Cap.memory_limit >)
      ~ncores:config.ncores
      ~max_memory_mb:config.max_memory_mb
      ~valid_rules ~targets
      ~respect_rule_paths:config.respect_rule_paths
      ~targeting_conf:config.targeting_conf
      ~scanning_roots:config.scanning_roots
      ~xconf:(interfile_xconfig config ~equivs)
  in
  if has_interfile_work then
    report_progress Core_scan_config.Analyzing_targets;
  (* An interfile rule runs in its interfile task only, never per target. *)
  let interfile_rule_id_set : (Rule_ID.t, unit) Hashtbl.t =
    Hashtbl.create (List.length interfile_rule_ids)
  in
  List.iter
    (fun (rid : Rule_ID.t) -> Hashtbl.replace interfile_rule_id_set rid ())
    interfile_rule_ids;
  let runs_per_target (rule : R.t) : bool =
    not (Hashtbl.mem interfile_rule_id_set (fst rule.id))
  in
  (* A lockfile takes every rule; its handler keeps those with a
     dependency formula. *)
  let target_rules (target : Target.t) : target_rules =
    match target with
    | Lockfile _ -> { per_target = valid_rules; interfile = [] }
    | Regular { analyzer; products; path = { origin; _ }; target_proj_path; _ }
      ->
        let matched_paths = Filter_target.matched_paths target_proj_path origin in
        let per_target, interfile =
          rules_for_target ~analyzer ~products ~matched_paths
            ~respect_rule_paths:config.respect_rule_paths valid_rules
          |> List.partition runs_per_target
        in
        { per_target; interfile }
  in
  let file_results, scanned_targets, interfile_matches, interfile_rule_errors =
    iter_unified_and_get_matches_and_exn_to_errors
      (caps :> < Cap.fork ; Cap.memory_limit ; Cap.time_limit >)
      config
      (mk_target_handler (caps :> < Cap.time_limit >) config ~equivs
         prefilter_cache_opt)
      ~interfile_rule_states
      ~skipped_tokens_of_target
      ~target_rules
      targets
  in

  (* TODO: Delete any lockfile-only findings whose rule produced a code+lockfile
     finding in that lockfile in scanned_targets?
  *)

  let (res : Core_result.t) =
    Core_result.mk_result file_results valid_rules invalid_rules
      scanned_targets interfile_languages_used ~rules_parse_time
  in
  let all_processed_matches =
    let interfile_processed =
      List_.map Core_result.mk_processed_match interfile_matches
    in
    interfile_processed @ res.processed_matches
  in
  let processed_matches, new_errors, new_skipped =
    filter_files_with_too_many_matches_and_transform_as_timeout
      config.max_match_per_file all_processed_matches
  in
  (* concatenate all errors *)
  let errors =
    interfile_errors @ interfile_rule_errors @ rule_errors @ new_errors
    @ res.errors
  in
  (* Concatenate all the skipped targets *)
  let skipped_targets = skipped @ new_skipped @ res.skipped_targets in

  (* TODO? should probably remove ~skipped_targets and apply to latest res *)
  log_scan_results config res ~scanned_targets ~skipped_targets;
  (* TODO: returning, or not skipped_targets does not seem to have any impact
   * on our testsuite, weird. We need to add more tests. Maybe because
   * both pysemgrep and osemgrep do their own skip targets management.
   *)
  { res with processed_matches; errors; skipped_targets }

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

(* This is the main function used by pysemgrep right now.
 * This is also now called from osemgrep.
 * It takes a set of rules and a set of targets and iteratively process those
 * targets.
 * coupling: If you modify this function, you probably need also to modify
 * Deep_scan.scan() in semgrep-pro which is mostly a copy-paste of this file.
 *)
(* NOTE: Where new and old cli meet, to invoke scan. *)
let scan (caps : < caps ; .. >) (config : Core_scan_config.t) :
    Core_result.result_or_exn =
  try
    let timed_rules =
      Common.with_time (fun () ->
          rules_of_config ~filter_by_targets:true config)
    in
    (* The pre and post processors hook here is currently used
       for the secrets post processor in Pro, and for the autofix
       and nosemgrep post processors in OSS; it is easy to
       hook any pre or post processing step that needs to look at rules and
       results. *)
    Ok
      (Pre_post_core_scan.call_with_pre_and_post_processor
         (scan_exn caps) config timed_rules)
  with
  | exn when not !Flag_semgrep.fail_fast ->
      let e = Exception.catch exn in
      Logs.err (fun m ->
          m "Uncaught exn in Core_scan.scan: %s" (Exception.to_string e));
      Error e
