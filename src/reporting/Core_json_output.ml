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
open Common
open Fpath_.Operators
open AST_generic
module E = Core_error
module J = JSON
module MV = Metavariable
module MR = Metavar_replacement
module RP = Core_result
module PM = Core_match
open Core_match
module Out = Semgrep_output_v1_j
module OutUtils = Semgrep_output_utils
module Log = Log_reporting.Log

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)
let engine = "Opengrep"

let rec propagate fn : J.t -> J.t  = function
  | Object xs -> Object (xs |> List_.map (fun (s, t) -> (s, propagate fn t)))
  | Array xs -> Array (xs |> List_.map (propagate fn))
  | String s -> String (fn s)
  | Int i -> Int i
  | Bool b -> Bool b
  | Float f -> Float f
  | Null -> Null

let range_of_any_opt startp_of_match_range any =
  let empty_range = (startp_of_match_range, startp_of_match_range) in
  match any with
  (* those are ok and we don't want to generate a NoTokenLocation for those.
   * alt: change Semgrep.atd to make optional startp/endp for metavar_value.
   *)
  | Ss []
  | Params []
  | Args []
  | Xmls [] ->
      Some empty_range
  (* TODO? Flds [] ? Pr []? *)
  | Ss _
  | Params _
  | Args _
  | Xmls _
  | E _
  | S _
  | T _
  | P _
  | At _
  | XmlAt _
  | Fld _
  | Flds _
  | Partial _
  | Name _
  | Raw _
  | I _
  | Str _
  | Def _
  | Dir _
  | Pr _
  | Tk _
  | Punct _
  | TodoK _
  | Ar _
  | Pa _
  | Tp _
  | Ta _
  | Modn _
  | Ce _
  | Cs _
  | ForOrIfComp _
  | ModDk _
  | En _
  | Dk _
  | Di _
  | Lbli _
  | Anys _ ->
      let* min_loc, max_loc = AST_generic_helpers.range_of_any_opt any in
      let startp, endp = OutUtils.position_range min_loc max_loc in
      Some (startp, endp)

(*****************************************************************************)
(* Deduplication *)
(*****************************************************************************)

(* The actual type here isn't super important. We just feed it into Hashtbl
 * which uses polymorphic hash and equals. It just needs to have a consistent
 * representation and include anything relevant for deduplication. *)
type key = string * string * int * int * string option * string option
[@@deriving show]

(* This is a port of the original pysemgrep cli_unique_key. This used to be in the CLI,
   but has since been moved to core.
*)
let core_unique_key ~(interfile_dedup_by : Core_match.interfile_dedup_by)
    (rule_options : Core_match.rule_id_options Rule_ID.Map.t)
    (c : Out.core_match) : key =
  let name = Rule_ID.to_string c.check_id in
  let path =
    match c.extra.historical_info with
    | Some { git_blob = Some sha; _ } -> ATD_string_wrap.Sha1.unwrap sha
    | _ -> Fpath.to_string c.path
  in
  let interfile =
    match Rule_ID.Map.find_opt c.check_id rule_options with
    | Some o -> o.Core_match.taint_interfile
    | None -> false
  in
  let source_in_key =
    interfile
    &&
    match interfile_dedup_by with
    | Core_match.Sink -> false
    | Core_match.Source_sink -> true
  in
  ( name,
    path,
    c.start.offset,
    c.end_.offset,
    c.extra.message,
    (if not source_in_key then None
     else
       let* trace = c.extra.dataflow_trace in
       let* source = OutUtils.dataflow_source trace in
       Some (Semgrep_output_v1_j.string_of_match_dataflow_step source))
    (* NOTE: previously, we considered self.match.extra.validation_state
       here, but since in some cases (e.g., with `anywhere`) we generate
       many matches in certain cases, we want to consider secrets
       matches unique under the above set of things, but with a priority
       associated with the validation state; i.e., a match with a
       confirmed valid state should replace all matches equal under the
       above key. We can't do that just by not considering validation
       state since we would pick one arbitrarily, and if we added it
       below then we would report _both_ valid and invalid (but we only
       want to report valid, if a valid one is present and unique per
       above fields). See also `should_report_instead`.
    *) )

let process_matches_with_rule_options
    (rule_options: Core_match.rule_id_options Rule_ID.Map.t)
    (matches: Out.core_match list) : Out.core_match list =

  let restrict_matches_using_options options matches =
    match options with
    | Some Core_match.{max_match_per_file = Some limit; _}
      when List.length matches > limit ->
      List_.take (max limit 0) (OutUtils.sort_core_matches matches)
    | _ -> matches
  in

  matches
  |> Assoc.group_by (fun (Out.{path; check_id; _} : Out.core_match) -> (path, check_id))
  |> List_.map
    (fun ((_path, rid), ms) ->
       restrict_matches_using_options
         (Rule_ID.Map.find_opt rid rule_options)
         ms)
  |> List.concat

(*
 # Sort results so as to guarantee the same results across different
 # runs. Results may arrive in a different order due to parallelism
 # (-j option).
*)
let dedup_and_sort
    ~(interfile_dedup_by : Core_match.interfile_dedup_by)
    (rule_options: Core_match.rule_id_options Rule_ID.Map.t)
    (xs : Out.core_match list) : Out.core_match list =
  (* Whether we prefer to report match x over match y.
     This is currently only used for Secrets findings, which prefer a
     finding with a confirmed validation status.
  *)
  let should_report_instead ((x : Out.core_match), (y : Out.core_match)) =
    match (x, y) with
    | { Out.extra = { validation_state = None; _ }; _ }, _ -> false
    | _, { Out.extra = { validation_state = None; _ }; _ } -> true
    | { Out.extra = { validation_state = Some `Confirmed_valid; _ }; _ }, _ -> (
        match y with
        | { Out.extra = { validation_state = Some `Confirmed_valid; _ }; _ } ->
            false
        | _ -> true)
    | _ -> false
  in
  let seen = Hashtbl.create 101 in
  xs |> OutUtils.sort_core_matches
  (* This deduplication logic used to live in Pysemgrep, which would assume that
     the matches had already been sorted via sort_core_matches.
     If you run through this deduplication logic without that assumption, you'll
     keep undesirable matches, such as those with less metavariables.
  *)
  |> List.iter (fun x ->
         let key =
           core_unique_key ~interfile_dedup_by rule_options x
         in
         match Hashtbl.find_opt seen key with
         | None -> Hashtbl.add seen key x
         | Some y when should_report_instead (x, y) ->
             Hashtbl.replace seen key x
         | _ -> ());
  (* Here, we must sort again, though.
     This is because we yet again need to enforce that when Pysemgrep receives these
     matches, that they are sorted via sort_core_matches.
     If we don't do this, then stuff like test_baseline will start breaking.
     So we end up sorting twice.
     LATER: Can optimize if necessary.
  *)
  Hashtbl.to_seq_values seen
  |> List.of_seq
  |> process_matches_with_rule_options rule_options
  |> OutUtils.sort_core_matches

(*****************************************************************************)
(* Converters *)
(*****************************************************************************)

let get_propagated_value default_start mvalue =
  let any_to_svalue_value any =
    match range_of_any_opt default_start any with
    | Some (start, end_) ->
        Some
          Out.
            {
              svalue_start = Some start;
              svalue_end = Some end_;
              svalue_abstract_content = MR.metavar_string_of_any any;
            }
    | None ->
        Some
          Out.
            {
              svalue_start = None;
              svalue_end = None;
              svalue_abstract_content = MR.metavar_string_of_any any;
            }
  in
  match mvalue with
  | E { e = N (Id (_, id_info)); _ } -> (
      match !(id_info.id_svalue) with
      | Some (Lit x) ->
          let any = E (L x |> e) in
          any_to_svalue_value any
      | Some (Sym x) -> any_to_svalue_value (E x)
      | Some (Cst _) -> None
      | Some NotCst -> None
      | None -> None)
  | __else__ -> None

let metavars startp_of_match_range (s, mval) =
  let any = MV.mvalue_to_any mval in
  match range_of_any_opt startp_of_match_range any with
  | None ->
      raise
        (Tok.NoTokenLocation
           (spf "NoTokenLocation with metavar %s, close location = %s" s
              (Out.string_of_position startp_of_match_range)))
  | Some (startp, endp) ->
      ( s,
        Out.
          {
            start = startp;
            end_ = endp;
            abstract_content = MR.metavar_string_of_any any;
            propagated_value = get_propagated_value startp_of_match_range any;
          } )

(* TODO! semgrep-core used to have its own format for taint traces
 * (called core_match_call_trace), but with osemgrep we want to merge
 * things gradually, but the cli_match_dataflow_trace has those
 * strings attached to location that we ultimately need to generate
 * directly from semgrep-core (to avoid some boilerplate code in
 * pysemgrep).
 *)
let content_request (loc : Out.location) : File_snippets.request =
  (loc.path, (loc.start.offset, loc.end_.offset))

let location_of_token token : Out.location option =
  match token with
  (* HACK: This is just for clojure... to avoid polluting text / json / sarif
   * output with fake intermediate variables that are the result of macroexpansion.
   * Such variables are (re)using real tokens whose content has nothing to do with
   * the actual fake variables, simply because we need real tokens. The output we
   * get as intermediate variable is irrelevant and simply wrong for tooling that
   * consumes intermediate variables. 
   * Tried to make the tokens Faketok / ExpandedTok earlier in the pipeline but
   * unfortunately it messed up tainting results. This hack, however ugly as it may
   * be, is not on a critical path so it should be otherwise harmless while doing
   * a specific job for us.
   * TODO: At least make the condition str =*= AST_generic.fake_ident and then
   * other places can use it. *)
  | Tok.OriginTok {str;_ } when str =*= "G__1111" || str =*= "" -> None
  | _ -> OutUtils.tokens_to_single_loc [ token ]

(* A step of a dataflow trace before its content is cut out of the file of
   its location, for all the matches of an output step at once, by
   with_contents. *)
type located_step = {
  kind : Out.match_dataflow_step_kind;
  location : Out.location;
  children : located_step list;
}

let step ?(children : located_step list = [])
    (kind : Out.match_dataflow_step_kind) (location : Out.location) :
    located_step =
  { kind; location; children }

(* The pieces of files that the contents of the steps of [steps] are, each
   step before the steps under it. *)
let rec content_requests (steps : located_step list) :
    File_snippets.request list =
  steps
  |> List.concat_map (fun (step : located_step) ->
         content_request step.location :: content_requests step.children)

(* The contents of the steps of [traces], each file read once, in the order
   of the steps. *)
let trace_contents (traces : located_step list option list) :
    string File_snippets.t =
  traces
  |> List.concat_map (fun (trace : located_step list option) ->
         trace |> Option.to_list |> List.concat_map content_requests)
  |> File_snippets.collect ~read:File_snippets.read_bytes
       ~cut:(fun (_ : Fpath.t) (pieces : File_snippets.pieces) ->
         File_snippets.bytes_of pieces)

(* Returns the text between the positions; start inclusive, end exclusive.
 * TOPORT: It is recommended to open the fd with `open(path, errors="replace")
 * to ignore non-utf8 bytes.
 * See https://stackoverflow.com/a/56441652.
 *)
let content_of (contents : string File_snippets.t) (loc : Out.location) :
    (string, Out.location) result =
  let path, range = content_request loc in
  match File_snippets.find contents path range with
  | File_snippets.Snippet (content : string) -> Ok content
  | File_snippets.Range_not_in_file -> Error loc
  | File_snippets.Unreadable (error : Exception.t) -> Exception.reraise error

(* The steps with their contents, or Error with the location of the first
   step whose range is not in its file *)
let rec with_contents (contents : string File_snippets.t)
    (steps : located_step list) :
    (Out.match_dataflow_trace, Out.location) result =
  match steps with
  | [] -> Ok []
  | { kind; location; children } :: rest ->
      Result.bind (content_of contents location) (fun (content : string) ->
          Result.bind (with_contents contents children)
            (fun (children : Out.match_dataflow_trace) ->
              Result.map
                (fun (rest : Out.match_dataflow_trace) ->
                  ({ kind; location; content; children }
                    : Out.match_dataflow_step)
                  :: rest)
                (with_contents contents rest)))

let location_not_in_file_message (rule_id : Rule_ID.t) (loc : Out.location) :
    string =
  spf
    "rule %s: a step of the dataflow trace of a match, at bytes %d to %d of \
     %s, is not in the file. If the file changed during the scan, scan it \
     again."
    (Rule_ID.to_string rule_id) loc.start.offset loc.end_.offset !!(loc.path)

(* The steps of [path]. A call that the taint goes through is a step with
   the path inside the function under it. [roles] is false in the path
   inside a call without a name, which has no parameter or return. *)
let rec steps_of_path ~(roles : bool) (path : Taint_trace.tainted_tokens) :
    located_step list =
  let at (kind : Out.match_dataflow_step_kind) (tok : Tok.t) :
      located_step list =
    location_of_token tok |> Option.map (step kind) |> Option.to_list
  in
  let rest_steps (rest : Taint_trace.tainted_tokens) : located_step list =
    steps_of_path ~roles rest
  in
  match path with
  | Taint_trace.Nil -> []
  | Taint_trace.Variable (tok, rest) -> at Through tok @ rest_steps rest
  | Taint_trace.Parameter (tok, rest) ->
      at (if roles then Parameter else Through) tok @ rest_steps rest
  | Taint_trace.Return (tok, rest) ->
      (if roles then at Return tok else []) @ rest_steps rest
  | Taint_trace.Through_call ({ callee; inside; size = _ }, rest) ->
      (match Option.bind callee location_of_token with
      | Some (location : Out.location) ->
          [ step ThroughCall location ~children:(steps_of_path ~roles:true inside) ]
      (* a call without a name has no step of its own: the path inside it
         is part of the path of the caller, with no parameter or return *)
      | None -> steps_of_path ~roles:false inside)
      @ rest_steps rest

(* The step that leads to the source, if [source], or to the sink. *)
let rec call_trace_step ~(source : bool) (trace : Taint_trace.call_trace) :
    located_step option =
  match trace with
  | Toks toks ->
      let* loc = OutUtils.tokens_to_single_loc toks in
      Some (step (if source then Source else Sink) loc)
  | Call { call_trace; intermediate_vars; call_toks } ->
      let* loc = OutUtils.tokens_to_single_loc call_toks in
      let vars = steps_of_path ~roles:true intermediate_vars in
      let* inner = call_trace_step ~source call_trace in
      Some
        (step
           (if source then SourceInCall else SinkInCall)
           loc
           ~children:
             (* in the function called, the taint goes from the source to
                the return, or from the parameter to the sink *)
             (if source then inner :: vars else vars @ [ inner ]))

let located_trace_of_taint_trace (traces : Taint_trace.item list) :
    located_step list =
  (* Here, we ignore all but the first taint trace, for source or sink.
     This is because we added support for multiple sources/sinks in a single
     trace, but only internally to semgrep-core. Externally, our CLI dataflow
     trace datatype still has only one trace per finding. To fit into that
     type, we have to pick one arbitrarily.

     This is fine to do, because we previously only emitted one finding per
     taint sink, due to deduplication, so we shouldn't get more or less
     findings. It's possible that this could change the dataflow trace of
     an existing finding though.
  *)
  let source_call_trace, tokens, sink_call_trace =
    match traces with
    | [] -> raise Common.Impossible
    | { Taint_trace.source_trace; tokens; sink_trace } :: _ ->
        (source_trace, tokens, sink_trace)
  in
  Option.to_list (call_trace_step ~source:true source_call_trace)
  @ steps_of_path ~roles:true tokens
  @ Option.to_list (call_trace_step ~source:false sink_call_trace)

(* The dataflow trace of a match, before the contents of its steps are
   read. *)
let located_trace (x : Core_result.processed_match) : located_step list option
    =
  Option.map
    (function
      | (lazy trace) -> located_trace_of_taint_trace trace)
    x.pm.taint_trace

(* [dataflow_trace] is the trace of the match, with the contents of its
   steps. *)
let unsafe_match_to_match ?(inline = false)
    ~(dataflow_trace : Out.match_dataflow_trace option)
    ({ pm = x; is_ignored; autofix_edit } : Core_result.processed_match) :
    Out.core_match =
  let min_loc, max_loc = x.range_loc in
  let startp, endp = OutUtils.position_range min_loc max_loc in
  let metavars = x.env |> List_.map (metavars startp) in
  let bindings =  Metavar_replacement.(of_bindings x.env) in
  let replacement_fn st =
    Metavar_replacement.(interpolate_metavars st bindings)
  in
  let metadata =
    let* json = x.rule_id.metadata in
    let json = if inline then json |> (propagate replacement_fn) else json in
    let rule_metadata = JSON.to_yojson json in
    match x.metadata_override with
    | Some metadata_override ->
        Some (JSON.update rule_metadata (JSON.to_yojson metadata_override))
    | None -> Some rule_metadata
  in
  (* message where the metavars have been interpolated *)
  (* TODO(secrets): apply masking logic here *)
  let message =
    Metavar_replacement.(interpolate_metavars x.rule_id.message bindings)
  in
  let enclosing_context =
    x.enclosure |>
    Option.map
      (List.map
        (fun d ->
          let locs = Option.map (uncurry OutUtils.position_range) d.Enclosure.range in
          ({name = d.Enclosure.name;
            kind = Enclosure.delimiter_kind_for_output d.Enclosure.kind;
            start = Option.map fst locs;
            end_ = Option.map snd locs} : Out.enclosing_context_elem)))
  in
  let path, historical_info =
    match x.path.origin with
    (* We need to do this, because in Terraform, we may end up with a `file` which
       does not correspond to the actual location of the tokens. This `file` is
       erroneous, and should be replaced by the location of the code of the match,
       if possible. Not if it's fake, though.
       In other languages, this should hopefully not happen.
    *)
    | File path ->
        if
          (path <> min_loc.pos.file || path <> max_loc.pos.file)
          && not (Fpath_.is_fake_file min_loc.pos.file)
        then (min_loc.pos.file, None)
        else (path, None)
    (* TODO(cooper): if we can have a uri or something more general than a
     * file path here then we can stop doing this hack. *)
    | GitBlob { sha; paths } -> (
        match paths with
        | [] -> (x.path.internal_path_to_content (* no better path *), None)
        | (commit, path) :: _ ->
            let git_commit = Git_wrapper.commit_digest commit in
            let timestamp, offset = (Git_wrapper.commit_author commit).date in
            let offset =
              Option.value offset
                ~default:{ sign = `Plus; hours = 0; minutes = 0 }
            in
            ( path,
              Some
                ({
                   git_commit;
                   git_blob = Some sha;
                   git_commit_timestamp =
                     Datetime_.of_unix_int_time timestamp offset.sign
                       offset.hours offset.minutes;
                 }
                  : Out.historical_info) ))
  in
  {
    check_id = x.rule_id.id;
    (* inherited location *)
    path;
    start = startp;
    end_ = endp;
    (* end inherited location *)
    extra =
      {
        message = Some message;
        severity = x.severity_override;
        metadata;
        metavars;
        dataflow_trace;
        fix =
          Option.map (fun edit -> edit.Textedit.replacement_text) autofix_edit;
        is_ignored;
        engine_kind = engine;
        validation_state = Some x.validation_state;
        historical_info;
        extra_extra = None;
        (* TODO: use pm.sca_match! *)
        sca_match = None;
        enclosing_context;
      };
  }

let match_to_match ?(inline = false)
    ~(dataflow_trace : Out.match_dataflow_trace option)
    (x : Core_result.processed_match) : (Out.core_match, Core_error.t) result =
  try
    Ok
      (Logs_.with_debug_trace ~__FUNCTION__ ~src:Log_reporting.src
         ~pp_input:(fun _ ->
           "target: "
           ^ !!(x.pm.path.internal_path_to_content)
           ^ "\nruleid: "
           ^ (x.pm.rule_id.id |> Rule_ID.to_string))
         (fun () -> unsafe_match_to_match ~inline ~dataflow_trace x))
    (* raised by min_max_ii_by_pos in range_of_any when the AST of the
     * pattern in x.code or the metavar does not contain any token
     *)
  with
  | Tok.NoTokenLocation s ->
      let loc = Tok.first_loc_of_file x.pm.path.internal_path_to_content in
      let s =
        spf "NoTokenLocation with pattern %s, %s" x.pm.rule_id.pattern_string s
      in
      let err =
        E.mk_error ~rule_id:x.pm.rule_id.id ~msg:s ~loc Out.MatchingError
      in
      Error err
[@@profiling]

type trace_with_contents =
  (Out.match_dataflow_trace option, Out.location) result

(* [f] of the dataflow trace of each match, with the contents of its steps,
   or of the location of a step that is not in its file, and of the match,
   in the order of [xs]. The contents of the steps of all the traces are
   read before [f] is applied, each file once. *)
let map_with_dataflow_traces
    (f : trace_with_contents -> Core_result.processed_match -> 'a)
    (xs : Core_result.processed_match list) : 'a list =
  let traces = List_.map located_trace xs in
  let contents = trace_contents traces in
  List.combine xs traces
  |> List_.map
       (fun
         ((x : Core_result.processed_match), (trace : located_step list option))
       ->
         let dataflow_trace =
           match trace with
           | None -> Ok None
           | Some (steps : located_step list) ->
               Result.map Option.some (with_contents contents steps)
         in
         f dataflow_trace x)

let matches_to_matches ?(inline : bool option)
    (xs : Core_result.processed_match list) :
    (Out.core_match, Core_error.t) result list =
  map_with_dataflow_traces
    (fun (dataflow_trace : trace_with_contents)
         (x : Core_result.processed_match) ->
      match dataflow_trace with
      | Ok (dataflow_trace : Out.match_dataflow_trace option) ->
          match_to_match ?inline ~dataflow_trace x
      | Error (loc : Out.location) ->
          Error
            (E.mk_error ~rule_id:x.pm.rule_id.id
               ~msg:(location_not_in_file_message x.pm.rule_id.id loc)
               ~loc:(fst x.pm.range_loc) Out.SemgrepWarning))
    xs

(* This raises Common.ErrorOnFile for a match whose dataflow trace has a step
   that is not in its file. *)
let unsafe_matches_to_matches (pms : Core_match.t list) : Out.core_match list
    =
  pms
  |> List_.map Core_result.mk_processed_match
  |> map_with_dataflow_traces
       (fun (dataflow_trace : trace_with_contents)
            (x : Core_result.processed_match) ->
         match dataflow_trace with
         | Ok (dataflow_trace : Out.match_dataflow_trace option) ->
             unsafe_match_to_match ~dataflow_trace x
         | Error (loc : Out.location) ->
             raise
               (Common.ErrorOnFile
                  ( location_not_in_file_message x.pm.rule_id.id loc,
                    loc.path )))

(* less: Semgrep_error_code should be defined fully Output_from_core.atd
 * so we would not need those conversions
 *)
let error_to_error (err : Core_error.t) : Out.core_error =
  let location =
    let* loc = err.loc in
    let file = loc.pos.file in
    let startp, endp = OutUtils.position_range loc loc in
    Some { Out.path = file; start = startp; end_ = endp }
  in
  let rule_id = err.rule_id in
  let error_type = err.typ in
  let severity = E.severity_of_error err.typ in
  let message = err.msg in
  let details = err.details in
  { error_type; rule_id; severity; location; message; details }

let extra_to_extra (extra : Matching_explanation.extra) :
    Out.matching_explanation_extra =
  {
    before_negation_matches =
      extra.before_negation_matches |> Option.map unsafe_matches_to_matches;
    before_filter_matches =
      extra.before_filter_matches |> Option.map unsafe_matches_to_matches;
  }

let rec explanation_to_explanation (exp : Matching_explanation.t) :
    Out.matching_explanation =
  let { Matching_explanation.op; matches; pos; children; extra } = exp in
  let tloc = Tok.unsafe_loc_of_tok pos in
  {
    op;
    children = children |> List_.map explanation_to_explanation;
    matches = unsafe_matches_to_matches matches;
    loc = OutUtils.location_of_token_location tloc;
    extra = Option.map extra_to_extra extra;
  }

let profiling_to_profiling (profiling_data : Core_profiling.t) : Out.profile =
  let rule_ids : Rule_ID.t list =
    profiling_data.rules |> List_.map (fun (rule : Rule.t) -> fst rule.id)
  in
  {
    targets =
      profiling_data.file_times
      |> List_.map
           (fun { Core_profiling.file = target; rule_times; run_time; file_size_bytes } ->
             (* Match times: only store (rule_id, time) for rules that ran. *)
             let match_times : (Rule_ID.t * float) list =
               rule_times
               |> List_.filter_map (fun (rp : Core_profiling.rule_profiling) ->
                    (* Only include rules with non-zero match time *)
                    if rp.rule_match_time > 0.0 then
                      Some (rp.rule_id, rp.rule_match_time)
                    else None)
             in
             (* The target is parsed once, by the first rule that needs its
              * AST; the other rules record no parse time. The run time also
              * covers what is neither parsing nor matching, such as the
              * prefiltering. *)
             let parse_time : float =
               rule_times
               |> List_.map (fun (rp : Core_profiling.rule_profiling) ->
                    rp.rule_parse_time)
               |> List.fold_left ( +. ) 0.0
             in
             Out.
               {
                 path = target;
                 match_times;
                 parse_time;
                 num_bytes = Option.value ~default:0 file_size_bytes;
                 run_time;
               });
    rules = rule_ids;
    rules_parse_time = profiling_data.rules_parse_time;
    max_memory_bytes = Some profiling_data.max_memory_bytes;
    (* TODO: does it cover all targets or just the relevant target we actually
     * parsed for matching?
     *)
    total_bytes =
      profiling_data.file_times
      |> List_.map (fun { Core_profiling.file_size_bytes; _ } ->
             Option.value ~default:0 file_size_bytes)
      |> Common2.sum_int;
    (* those are filled later in pysemgrep from the Profiler class *)
    profiling_times = [];
  }

(* TODO: We used to return some stats, should we generalize
   that and return what is currently in parsing_data.py instead?
   nfiles below was probably redundant anyway and could be
   set to List.length res.scanned

   old code:
    module StrSet = Common2.StringSet
    let core_output_of_matches_and_errors render_fix nfiles res =
      ...
     let files_with_errors =
       errs
       |> List.fold_left
            (fun acc err -> StrSet.add err.E.loc.pos.file acc)
            StrSet.empty
     in
       let count_errors = StrSet.cardinal files_with_errors in
       let count_ok = nfiles - count_errors in

       stats = { okfiles = count_ok; errorfiles = count_errors };
*)

(*****************************************************************************)
(* Final semgrep-core output *)
(*****************************************************************************)

let core_output_of_matches_and_errors ?(inline = false)
    ?(interfile_dedup_by = Core_match.Sink) (res : Core_result.t) :
    Out.core_output =
  let matches, new_errs =
    matches_to_matches ~inline res.processed_matches |> Result_.partition Fun.id
  in
  let errs = new_errs @ res.errors in
  {
    results = matches
              |> dedup_and_sort
                ~interfile_dedup_by
                (Core_match.to_rule_id_options_map
                   List_.(map (fun (Core_result.{pm; _}) -> pm) res.processed_matches));
    errors = errs |> List_.map error_to_error;
    paths =
      {
        (* It seems that we have two separate paths, one for osemgrep
            (Cli_json_output.ml) and another for pysemgrep here. We
            should update this section to output the results
            specifically for pysemgrep. *)
        skipped = None;
        scanned = res.scanned |> List_.map Target.internal_path;
      };
    skipped_rules =
      res.skipped_rules
      |> List_.map (fun ((kind, rule_id, tk) : Rule_error.invalid_rule) ->
             let loc = Tok.unsafe_loc_of_tok tk in
             Out.
               {
                 rule_id;
                 details = Rule_error.string_of_invalid_rule_kind kind;
                 position = OutUtils.position_of_token_location loc;
               });
    time = res.profiling |> Option.map profiling_to_profiling;
    explanations =
      res.explanations |> Option.map (List_.map explanation_to_explanation);
    rules_by_engine =
      Some
        (List_.map
           (fun (rule : Rule.rule) -> (fst rule.Rule.id, engine))
           res.valid_rules);
    interfile_languages_used =
      Some (List_.map (fun l -> Xlang.to_string l) res.interfile_languages_used);
    engine_requested = Some engine;
    version = Version.version;
  }
[@@profiling]

(******************************************************************************)
(* Exposed for testing *)
(******************************************************************************)

let test_core_unique_key c =
  core_unique_key ~interfile_dedup_by:Core_match.Sink
    Rule_ID.Map.empty c
