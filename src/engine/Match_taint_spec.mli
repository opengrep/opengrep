type propagator_match = {
  id : Taint_rule_inst.var;
      (** An unique identifier for the propagator match. This is used as an
   * auxiliary variable to store the taints flowing from `from` to `to`. *)
  rwm : Range_with_metavars.t;
  from : Range.t;  (** The range matched by the `from` metavariable. *)
  to_ : Range.t;  (** The range matched by the `to` metavariable. *)
  spec : Rule.taint_propagator;
}
(** Taint will flow from `from` to `to_` through the axiliary variable `id`. *)

type source_sink_matches = {
  sources : (Range_with_metavars.t * Rule.taint_source) list;
  sinks : (Range_with_metavars.t * Rule.taint_sink) list;
  source_explanations : Matching_explanation.t list;
  sink_explanations : Matching_explanation.t list;
}
(** The matches of `pattern-sources:` and `pattern-sinks:` alone. *)

type spec_matches = {
  sources : (Range_with_metavars.t * Rule.taint_source) list;
      (** Ranges matched by `pattern-sources:` *)
  propagators : propagator_match list;
      (** Ranges matched by `pattern-propagators:` *)
  sanitizers : (Range_with_metavars.t * Rule.taint_sanitizer) list;
      (** Ranges matched by `pattern-sanitizers:` *)
  sinks : (Range_with_metavars.t * Rule.taint_sink) list;
      (** Ranges matched by `pattern-sinks:` *)
}

(* It could be a private function, but it is also used by Deep Semgrep. *)
(* This [formula_cache] argument is exposed here because this function is also
   a subroutine but the cache itself should be created outside of the any main
   loop which runs over rules. This cache is only safe to share with if
   [taint_config_of_rule] is used on the same file!
*)
val taint_config_of_rule :
  per_file_formula_cache:Formula_cache.t ->
  lazy_linecol:Pos.bytepos_linecol_converters Lazy.t ->
  ?handle_effects:Taint_rule_inst.effects_handler
    (** Use 'handle_effects' to e.g. apply hash-consing (see 'Deep_tainting'), or
        to do some side-effect if needed.

        old: In the past one had to use 'handle_effects' to record taint effects
          by side-effect (no pun intended), however this is not needed now because
          'Dataflow_tainting.fixpoint' already returns the set of taint effects. *) ->
  ?allow_partial:bool
    (** [true] returns [Some] with only sources or only sinks (both empty
        still [None]).  Default [false]. *) ->
  Match_env.xconfig ->
  Lang.t ->
  Fpath.t ->
  AST_generic.program * Tok.location list ->
  Rule.taint_rule ->
  (Taint_rule_inst.t * spec_matches * Matching_explanation.t list) option

(* The second half of [taint_config_of_rule]: the instance from spec
   matches computed earlier (by [spec_matches_of_taint_rule]) for the same
   rule and file bytes, so a caller that already matched the specs need
   not match them again.  Same emptiness gating as [taint_config_of_rule]. *)
val taint_config_of_spec_matches :
  ?handle_effects:Taint_rule_inst.effects_handler ->
  ?allow_partial:bool ->
  Match_env.xconfig ->
  Lang.t ->
  Fpath.t ->
  Rule.taint_rule ->
  spec_matches ->
  Taint_rule_inst.t option

(* The target of a rule's spec matching: the file, its AST and its bytes,
   read when a pattern needs them. Both halves of the spec matching of a file
   take the same target. *)
val xtarget_of_file :
  lazy_linecol:Pos.bytepos_linecol_converters Lazy.t ->
  Fpath.t ->
  AST_generic.program * Tok.location list ->
  Rule.taint_rule ->
  Xtarget.t

(* The first half of [spec_matches_of_taint_rule]: the matches of the
   sources and sinks, which decide whether a file takes part in the rule. *)
val source_sink_matches_of_taint_rule :
  ?skip_sinks_without_sources:bool ->
  per_file_formula_cache:Formula_cache.t ->
  Match_env.xconfig ->
  Xtarget.t ->
  Rule.taint_rule ->
  source_sink_matches

(* The second half of [spec_matches_of_taint_rule]: the propagators and the
   sanitizers of the same rule and file bytes, added to their sources and
   sinks. *)
val complete_spec_matches :
  per_file_formula_cache:Formula_cache.t ->
  Match_env.xconfig ->
  Xtarget.t ->
  Rule.taint_rule ->
  source_sink_matches ->
  spec_matches * Matching_explanation.t list

(* The raw spec matches, ungated: unlike [taint_config_of_rule] it applies
   no source/sink emptiness rule and builds no [Taint_rule_inst.t]. *)
val spec_matches_of_taint_rule :
  per_file_formula_cache:Formula_cache.t ->
  lazy_linecol:Pos.bytepos_linecol_converters Lazy.t ->
  Match_env.xconfig ->
  string ->
  AST_generic.program * Tok.location list ->
  Rule.taint_rule ->
  spec_matches * Matching_explanation.t list

(* Exposed for Pro *)

val range_of_any : AST_generic.any -> Range.t option
val overlap_with : match_range:Range.t -> Range.t -> float

val mk_propagator_match :
  Rule.rule ->
  propagator_match ->
  string ->
  [ `From | `To ] ->
  Range.t ->
  Taint_rule_inst.a_propagator Taint_spec_match.t
