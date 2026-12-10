(* Yoann Padioleau
 *
 * Copyright (C) 2019-2023 Semgrep Inc.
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
module E = Core_error
module Out = Semgrep_output_v1_t
module PM = Core_match

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(* Id of a single pattern in a formula. This will be used to generate
 * mini rules with this id, and later when we evaluate the formula, find
 * the matching results corresponding to this id.
 *)
type pattern_id = Xpattern.pattern_id
type id_to_match_results = (pattern_id, Core_match.t list ref) Hashtbl.t

(* alt: prefilter_cache option *)
type prefilter_config =
  | PrefilterWithCache of Analyze_rule.prefilter_cache
  | NoPrefiltering

(* eXtended config.
 * less: we might want to get rid of equivalences at some point as
 * they are not exposed to the user anymore.
 *)
type xconfig = {
  config : Rule_options.t; (* corresponds to rule `options` key *)
  equivs : Equivalence.equivalences;
  nested_formula : bool;
  matching_conf : Match_patterns.matching_conf;
  (* ^^^ i.e. we are evaluating a nested formula within `metavariable-pattern`. *)
  (* Fields coming from Runner_config.t used by the engine.
   * We could just include the whole Runner_config.t, but it's
   * cleaner to explicitly state what the engine depends on
   * (there's lots of fields in Runner_config.t).
   *)
  matching_explanations : bool;
  filter_irrelevant_rules : prefilter_config;
  (* whether the taint analysis computes the liveness of the temporaries of
     its CFGs, for all the rules: in the interfile analysis the CFGs of a
     file are shared by the rules *)
  taint_liveness : bool;
}

type env = {
  xconf : xconfig;
  pattern_matches : id_to_match_results;
  (* used by metavariable-pattern to recursively call evaluate_formula *)
  xtarget : Xtarget.t;
  rule : Rule.t;
  (* as-metavariable: This is here so we can easily pass down
     `has_as_metavariable` to `evaluate_formula`, which will dictate
     whether  we should set the `ast_node` field when focusing, as this is
     only needed for rules  making use of the `as-metavariable` feature.
  *)
  has_as_metavariable : bool;
  (* problems found during evaluation, one day these may be caught earlier by
   * the meta-checker *)
  errors : Core_error.ErrorSet.t ref;
}

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* Report errors during evaluation to the user rather than just logging them
 * as we did before. *)
let error (env : env) msg =
  (* We are not supposed to report errors in the config file for several reasons
   * (one being that it's often a temporary file anyways), so we report them on
   * the target file. *)
  let loc = Tok.first_loc_of_file env.xtarget.path.internal_path_to_content in
  (* TODO: warning or error? MatchingError or ... ? *)
  let err = E.mk_error ~rule_id:(fst env.rule.id) ~msg ~loc Out.MatchingError in
  env.errors := Core_error.ErrorSet.add err !(env.errors)

(* this will be adjusted later in range_to_pattern_match_adjusted *)
let fake_rule_id (id, str) =
  {
    PM.id = Rule_ID.of_string_exn (string_of_int id);
    pattern_string = str;
    message = "";
    metadata = None;
    fix = None;
    fix_regexp = None;
    langs = [];
    options = None;
  }

(* Whether a rule runs the cross-function (intrafile) taint analysis: under
   the scan's setting, or by its own taint_intrafile option, or by its
   taint_interfile option. taint_interfile implies taint_intrafile: interfile
   builds on the intrafile per-function dataflow, the signature machinery
   gates on taint_intrafile, and interfile dispatch instantiates nothing
   without it. *)
let runs_intrafile ~(scan_taint_intrafile : bool)
    (options : Rule_options.t option) : bool =
  scan_taint_intrafile
  ||
  match options with
  | Some (opts : Rule_options.t) -> opts.taint_intrafile || opts.taint_interfile
  | None -> false

let adjust_xconfig_with_rule_options xconf options =
  (* When rule options are present, we need to merge them with the existing config
   * rather than replace it entirely. This preserves command-line flags like
   * --taint-intrafile which are set in xconf.config. *)
  let config =
    match options with
    | None -> xconf.config
    | Some (rule_opts : Rule_options.t) ->
        (* Merge rule options with existing config, preserving command-line taint settings. *)
        { rule_opts with
          taint_intrafile =
            runs_intrafile ~scan_taint_intrafile:xconf.config.taint_intrafile
              (Some rule_opts);
          effect_guards = xconf.config.effect_guards || rule_opts.effect_guards;
          (* a depth set by the scan wins; without one, the rule's limit
             applies *)
          taint_interfile_depth =
            (match xconf.config.taint_interfile_depth with
             | Some _ as depth -> depth
             | None -> rule_opts.taint_interfile_depth);
        }
  in
  { xconf with config }

let default_xconfig =
  {
    config = Rule_options.default;
    equivs = [];
    nested_formula = false;
    matching_conf = Match_patterns.default_matching_conf;
    matching_explanations = false;
    (* TODO: set to true by default?
     * Anyway it's set to true in Runner_config.default so it will default to
     * true when running as part of the regular code path (not testing code)
     *)
    filter_irrelevant_rules = NoPrefiltering;
    taint_liveness = true;
  }
