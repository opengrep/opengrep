(* Per-rule interfile taint dispatch: rules run in parallel (no shared
   mutable state), each computing the signatures of its subgraph in topo
   order (leaves first), then analysing its files in chunks, in parallel,
   against those signatures.  Formula_cache.t is per-file, not thread-safe. *)

module Log = Log_tainting.Log
module R = Rule
module E = Core_error
module Out = Semgrep_output_v1_j
module G = AST_generic
module PM = Core_match
module Effect = Shape_and_sig.Effect
module Effects = Shape_and_sig.Effects
module FunctionMap = Shape_and_sig.FunctionMap
module Lval_env = Taint_lval_env

module FpathMap = Map.Make (Fpath)
module FpathSet = Set.Make (Fpath)
module FidSet = Set.Make (Function_id)

(* A target path and, for a relative path, its root. Findings report this
   path and fingerprint it. *)
type path_with_root = { path : Fpath.t; root : Fpath.t option }

(* Wall-clock time of one phase of the interfile run, at info level under
   one tag so a log grep gives the phase table. *)
let timed (name : string) (f : unit -> 'a) : 'a =
  let res, secs = Common.with_time f in
  Log_interfile_timing.Log.info (fun m ->
      m "[interfile timing] %s: %.2fs" name secs);
  res

let parse_file (lang : Lang.t) (file : Fpath.t)
    : G.program * Tok.location list =
  let { Parsing_result2.ast; skipped_tokens; _ } =
    Parse_target.parse_and_resolve_name lang file
  in
  (ast, skipped_tokens)

type file_env = {
  ast : G.program;
  taint_inst : Taint_rule_inst.t;
  glob_env : Lval_env.t;
  glob_effects : Effects.t;
}

type rule_state = {
  rule : R.taint_rule;
  lang : Lang.t;
  relevant_graph : Call_graph.G.t;
  topo_order : Function_id.t list;  (* leaves first, callers last *)
  info_map : Match_tainting_mode.fun_info FunctionMap.t;
  file_envs : file_env FpathMap.t;
  builtin_signature_db : Shape_and_sig.builtin_signature_database option;
  match_on : [ `Sink | `Source ];
  target_root_map : path_with_root FpathMap.t;  (* by canonical path *)
  scanning_roots : Scanning_root.directory list;
  sccs : Function_id.t list list;  (* of [relevant_graph], callees first *)
  recursive_fids : FidSet.t;
      (* members of a recursive component: an SCC of several functions,
         or one that calls itself *)
}

type interfile_target = {
  abs_path : Fpath.t;
  path_root : Fpath.t option;  (* base for absolutifying token paths; None if abs *)
  matched_paths : string list;  (* what a rule's paths: are matched against *)
}

type lang_context = {
  lc_lang : Lang.t;
  lc_rules : R.taint_rule list;
  lc_interfile_graph : Interfile_graph.interfile_graph;
  lc_matching_targets : interfile_target list;
}

let file_of_fid (fid : Function_id.t) : Fpath.t option =
  Option.map Fpath.normalize (Function_id.file_of fid)

(* A taint rule whose options turn interfile on. *)
let rule_is_interfile (rule : R.rule) : bool =
  (match rule.R.mode with
   | `Taint _ -> true
   | _ -> false)
  &&
  match rule.R.options with
  | Some opts -> opts.taint_interfile
  | None -> false

let interfile_taint_rules_by_lang
    (valid_rules : R.rule list)
    : (Lang.t * R.taint_rule list) list =
  let tbl : (Lang.t, R.taint_rule list) Hashtbl.t = Hashtbl.create 4 in
  List.iter (fun (rule : R.rule) ->
    match rule.R.mode with
    | `Taint _ as mode ->
      if rule_is_interfile rule then begin
        (* [to_langs] not [to_lang]: a JS rule [L (Js,[Ts])] must register
           under Ts too, else TS targets get zero findings. *)
        let taint_rule : R.taint_rule = { rule with mode } in
        List.iter (fun (lang : Lang.t) ->
          let existing =
            match Hashtbl.find_opt tbl lang with
            | Some prev -> prev | None -> []
          in
          Hashtbl.replace tbl lang (taint_rule :: existing))
          (Xlang.to_langs rule.R.target_analyzer)
      end
    | _ -> ()
  ) valid_rules;
  Hashtbl.fold (fun (lang : Lang.t) (rules : R.taint_rule list)
    (acc : (Lang.t * R.taint_rule list) list) ->
    (lang, rules) :: acc) tbl []

let interfile_taint_rule_ids
    (valid_rules : R.rule list)
    : Rule_ID.t list =
  List.filter_map (fun (rule : R.rule) ->
    match rule.R.mode with
    | `Taint _ ->
      if rule_is_interfile rule then Some (fst rule.R.id)
      else None
    | _ -> None
  ) valid_rules

let interfile_file_set (graph : Call_graph.G.t) : (Fpath.t, bool) Hashtbl.t =
  (* The vertex count bounds the file count. *)
  let tbl = Hashtbl.create (Call_graph.G.nb_vertex graph) in
  Call_graph.G.iter_vertex (fun (vertex : Function_id.t) ->
    match Function_id.file_of vertex with
    | Some fp -> Hashtbl.replace tbl fp true
    | None -> ()
  ) graph;
  tbl

(* A target's identity in the graph is its canonical path, the one the
   index keys its files by: the path the scan was given may go through
   a symlink, on the root or below it. A path that cannot be resolved (a
   file that is not there) keeps its absolute form. Relative paths
   are against [cwd], not project_root. *)
let canonical_path ~(cwd : Fpath.t) (path : Fpath.t)
    : Fpath.t * path_with_root =
  let abs, root = Fpath_.absolutify ~cwd path in
  let canon =
    match Rpath.of_fpath abs with
    | Ok r -> Rpath.to_fpath r
    | Error _ -> abs
  in
  (canon, { path; root })

let targets_in_interfile_graph
    ~(lang : Lang.t)
    ~(cwd : Fpath.t)
    ~(interfile_files : (Fpath.t, bool) Hashtbl.t)
    (targets : Target.t list)
    : interfile_target list =
  List.filter_map (fun (target : Target.t) ->
    match target with
    | Regular
        ({ analyzer; path = { internal_path_to_content; origin };
           target_proj_path; _ }) ->
      (match Xlang.to_lang analyzer with
       | Ok target_lang when Lang.equal target_lang lang ->
         let abs_path, (path_with_root : path_with_root) =
           canonical_path ~cwd internal_path_to_content
         in
         if Hashtbl.mem interfile_files abs_path then
           Some { abs_path; path_root = path_with_root.root;
                  matched_paths =
                    Filter_target.matched_paths target_proj_path origin }
         else begin
           Log.warn (fun m ->
               m "interfile preprocess: target %s (abs: %s) not found in \
                  interfile graph (%d files); interfile taint analysis \
                  will not cover this file"
                 (Fpath.to_string internal_path_to_content)
                 (Fpath.to_string abs_path)
                 (Hashtbl.length interfile_files));
           None
         end
       | _ -> None)
    | Lockfile _ -> None
  ) targets

(* An exception on a file, of a rule when one is involved, as a per-target
   failure reports it. *)
let file_error ?(rule_id : Rule_ID.t option) ~(file : Fpath.t)
    (exn : Exception.t) : E.t =
  { (E.exn_to_error ~file exn) with E.rule_id }

(* An exception of a rule, which spans many files: the error carries the rule
   and no file. *)
let rule_error (rule_id : Rule_ID.t) (exn : Exception.t) : E.t =
  { (E.exn_to_error exn) with E.rule_id = Some rule_id }

(* For the union of two maps: a key bound in both keeps its earlier binding. *)
let keep_earlier (_key : 'k) (earlier : 'a) (_later : 'a) : 'a option =
  Some earlier

(* A rule whose analysis raised reports the exception as its error. *)
let rule_failure (rule_id : Rule_ID.t) (exn : Exception.t) : E.t =
  Log.warn (fun m ->
      m "interfile: rule %s failed (%s); surfacing as error"
        (Rule_ID.to_string rule_id) (Exception.to_string exn));
  rule_error rule_id exn

(* A rule whose time limit ran out reports an Out.Timeout error, as
   [Match_rules] reports a per-rule timeout. *)
let rule_timeout_error (rule_id : Rule_ID.t) : E.t =
  Log.err (fun m ->
      m "timeout for rule %s in interfile analysis"
        (Rule_ID.to_string rule_id));
  E.mk_error ~rule_id Out.Timeout

(* The source/sink matching of a rule on a file. *)
type file_extraction =
  | Extracted of Match_taint_spec.source_sink_matches
  | Extraction_timeout
      (* the extraction exceeded the rule's [--timeout] on the file *)

type rule_specs = {
  rs_rule : R.taint_rule;
  rs_sources : Function_id.t list;
  rs_sinks : Function_id.t list;
  rs_errors : E.t list;  (* targets whose extraction failed or timed out *)
  rs_target_files : FpathSet.t;
      (* the rule's targets: the scan's, less what its paths: excludes *)
  rs_spec_matches : (Fpath.t, file_extraction) Hashtbl.t;
      (* the source/sink matches of extraction, by normalized absolute
         path, so [init_file] does not match them on the file a second time;
         [init_file] matches the propagators and sanitizers, which only the
         files of the rule's subgraph need.  Matching is positional, and the
         extraction and dispatch read the same AST (see [stamped_files]),
         so the matches hold for dispatch.  A file whose extraction timed
         out is matched no further. *)
}

(* The names that the matcher tries for an identifier besides its text. *)
let resolved_names (info : G.id_info) : string list list =
  match !(info.G.id_resolved) with
  | Some ((G.ImportedEntity canonical | G.ImportedModule canonical), _) ->
      [ canonical ]
  | Some (G.GlobalName (canonical, alternates), _) -> canonical :: alternates
  | _ -> []

exception Value_text_unavailable

(* The texts in which the matcher finds an identifier of a pattern and that
   the text of [file] need not contain: a resolved name, and the text of a
   [Sym] value that lies in another file, followed as far as
   [Generic_vs_generic.m_with_symbolic_propagation] follows it. A [Sym]
   value that lies in [file] is a node of [ast]. One text per line. [None]
   when a [Sym] value has no range or [text_at] has no text for it. *)
let value_texts
    ~(text_at : Fpath.t -> Range.t -> string option)
    (file : Fpath.t)
    (ast : G.program) : string option =
  let texts : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let entered : (Fpath.t * int * int, unit) Hashtbl.t = Hashtbl.create 16 in
  let visitor =
    object (self)
      inherit [_] G.iter_no_id_info as super

      method! visit_id_info (_depth : int) (info : G.id_info) =
        List.iter
          (fun (name : string list) ->
            Hashtbl.replace texts (String.concat "." name) ())
          (resolved_names info)

      method! visit_expr (depth : int) (e : G.expr) =
        (match e.G.e with
        | G.N (G.Id (_, { G.id_svalue = { contents = Some (G.Sym value) }; _ }))
          when depth < Generic_vs_generic.max_NESTED_SYMBOLIC_PROPAGATION -> (
            match AST_generic_helpers.range_of_any_opt (G.E value) with
            | None -> raise Value_text_unavailable
            | Some ((first : Tok.location), (last : Tok.location)) ->
                let key =
                  (first.pos.file, first.pos.bytepos, last.pos.bytepos)
                in
                if
                  (not (Fpath.equal first.pos.file file))
                  && not (Hashtbl.mem entered key)
                then (
                  Hashtbl.replace entered key ();
                  (match
                     text_at first.pos.file
                       (Range.range_of_token_locations first last)
                   with
                  | Some text -> Hashtbl.replace texts text ()
                  | None -> raise Value_text_unavailable);
                  self#visit_expr (depth + 1) value))
        | _ -> ());
        super#visit_expr depth e
    end
  in
  match visitor#visit_program 0 ast with
  | () ->
      Some
        (Hashtbl.fold
           (fun (text : string) () (acc : string list) -> text :: acc)
           texts []
        |> String.concat "\n")
  | exception Value_text_unavailable -> None

(* Formula cache is per-file to avoid byte-position collisions. *)
let extract_specs_for_rule
    ~(lang : Lang.t)
    ~(xconf : Match_env.xconfig)
    ~(timeout : Match_rules.timeout_config option)
    ~prefilter
    ~(contents : (Fpath.t, string) Hashtbl.t)
    ~(value_texts : (Fpath.t, string) Hashtbl.t)
    ~(stamped_files : (Fpath.t, unit) Hashtbl.t)
    ~(ast_table : (Fpath.t, G.program) Hashtbl.t)
    ~(matching_targets : interfile_target list)
    (rule : R.taint_rule)
    : rule_specs =
  let rule_id = fst rule.R.id in
  (* Rule options can change what counts as a source/sink. *)
  let xconf =
    Match_env.adjust_xconfig_with_rule_options xconf rule.R.options
  in
  (* [prefilter] is the rule's source-OR-sink prefilter (not the stock
     same-file AND), so a source-only file still seeds the subgraph;
     compiled once per rule and [contents] read once per file, both
     shared across every (rule, chunk) item. A file with no cached
     content is kept (conservative), and so is a file with no entry in
     [value_texts]. *)
  let file_is_relevant (path : Fpath.t) : bool =
    match prefilter with
    | None -> true
    | Some (_formula, func) -> (
        match
          (Hashtbl.find_opt contents path, Hashtbl.find_opt value_texts path)
        with
        | Some content, Some value_texts -> func ~value_texts content
        | _ -> true)
  in
  let spec_matches_by_file : (Fpath.t, file_extraction) Hashtbl.t =
    Hashtbl.create (List.length matching_targets)
  in
  let sources, sinks, errors =
    List.fold_left
      (fun ((src_acc : Function_id.t list),
            (snk_acc : Function_id.t list),
            (err_acc : E.t list))
        (target : interfile_target) ->
        match Hashtbl.find_opt ast_table target.abs_path with
        | None -> (src_acc, snk_acc, err_acc)
        | Some _ when not (file_is_relevant target.abs_path) ->
            (src_acc, snk_acc, err_acc)
        | Some ast ->
          let formula_cache =
            Formula_cache.mk_specialized_formula_cache [rule]
          in
          let resolve_ranges (ranges : Range.t list)
              : Function_id.t list =
            if List_.null ranges then []
            else
              let fids =
                Graph_from_AST.find_functions_containing_ranges
                  ~lang ~file:target.abs_path ast ranges
              in
              List.map (fun (fid : Function_id.t) ->
                (Interfile_graph.absolutify_fid
                           target.path_root fid)
              ) fids
          in
          match
            Match_rules.timeout_function (rule :> R.rule) target.abs_path
              timeout (fun () ->
                let spec_matches =
                  Match_taint_spec.source_sink_matches_of_taint_rule
                    ~per_file_formula_cache:formula_cache xconf
                    (Match_taint_spec.xtarget_of_file
                       ~lazy_linecol:
                         (lazy (Pos.full_converters_large target.abs_path))
                       target.abs_path (ast, []) rule)
                    rule
                in
                let source_ranges =
                  spec_matches.Match_taint_spec.sources
                  |> List.map
                       (fun ((rwm : Range_with_metavars.t),
                             (_src : R.taint_source)) ->
                         rwm.Range_with_metavars.r)
                in
                let sink_ranges =
                  spec_matches.Match_taint_spec.sinks
                  |> List.map
                       (fun ((rwm : Range_with_metavars.t),
                             (_snk : R.taint_sink)) ->
                         rwm.Range_with_metavars.r)
                in
                (spec_matches, resolve_ranges source_ranges,
                 resolve_ranges sink_ranges))
          with
          | exception exn ->
            (* contained to the file: its sources and sinks are missing *)
            let exn = Exception.catch exn in
            Log.warn (fun m ->
                m "interfile spec_extract: %s on %s, skipping the file"
                  (Exception.to_string exn)
                  (Fpath.to_string target.abs_path));
            (src_acc, snk_acc,
             file_error ~rule_id ~file:target.abs_path exn :: err_acc)
          | None ->
            Hashtbl.replace spec_matches_by_file
              (Fpath.normalize target.abs_path) Extraction_timeout;
            (src_acc, snk_acc,
             Match_rules.timeout_error rule_id target.abs_path :: err_acc)
          | Some
              ((spec_matches, source_fids, sink_fids) :
                 Match_taint_spec.source_sink_matches
                 * Function_id.t list
                 * Function_id.t list) ->
          Hashtbl.replace spec_matches_by_file
            (Fpath.normalize target.abs_path) (Extracted spec_matches);
          if not (List_.null source_fids) then
            Log.info (fun m ->
                m "interfile preprocess: %s: %d sources for rule %s"
                  (Fpath.to_string target.abs_path)
                  (List.length source_fids)
                  (Rule_ID.to_string rule_id));
          if not (List_.null sink_fids) then
            Log.info (fun m ->
                m "interfile preprocess: %s: %d sinks for rule %s"
                  (Fpath.to_string target.abs_path)
                  (List.length sink_fids)
                  (Rule_ID.to_string rule_id));
          (List.rev_append source_fids src_acc,
           List.rev_append sink_fids snk_acc,
           err_acc))
      ([], [], []) matching_targets
  in
  (* Counted before logging: the reporter's mutex is not re-entrant, so a
     message closure must not do work that can log (the prefilter does). *)
  let n_all = List.length matching_targets in
  let n_stamped =
    List.length
      (List.filter
         (fun (t : interfile_target) -> Hashtbl.mem stamped_files t.abs_path)
         matching_targets)
  in
  let n_matched, n_hits, n_timed_out =
    Hashtbl.fold
      (fun (_ : Fpath.t) (extraction : file_extraction)
           ((matched, hits, timed_out) : int * int * int) ->
        match extraction with
        | Extraction_timeout -> (matched, hits, timed_out + 1)
        | Extracted { Match_taint_spec.sources = []; sinks = []; _ } ->
          (matched + 1, hits, timed_out)
        | Extracted _ -> (matched + 1, hits + 1, timed_out))
      spec_matches_by_file (0, 0, 0)
  in
  Log_interfile_timing.Log.info (fun m ->
      m "[interfile timing] rule %s: spec extraction chunk detail: %d files, \
         %d stamped, %d past the prefilter and matched, %d with a source or \
         sink, %d timed out"
        (Rule_ID.to_string rule_id) n_all n_stamped n_matched n_hits
        n_timed_out);
  { rs_rule = rule;
    rs_sources = sources;
    rs_sinks = sinks;
    rs_errors = errors;
    rs_target_files =
      FpathSet.of_list
        (List.map (fun (t : interfile_target) -> t.abs_path) matching_targets);
    rs_spec_matches = spec_matches_by_file }


type file_init_acc = {
  fi_info_map : Match_tainting_mode.fun_info FunctionMap.t;
  fi_file_envs : file_env FpathMap.t;
  fi_errors : E.t list;  (* files whose init failed or timed out *)
}

(* [fid_set] filters which functions get IL+CFG construction. *)
let init_file
    ~(lang : Lang.t)
    ~(rule : R.taint_rule)
    ~(xconf : Match_env.xconfig)
    ~(timeout : Match_rules.timeout_config option)
    ~(path_root : Fpath.t option)
    ~(fid_set : FidSet.t)
    ~(ast_table : (Fpath.t, G.program) Hashtbl.t)
    ~(function_maps :
        (Fpath.t, Match_tainting_mode.fun_info FunctionMap.t) Hashtbl.t)
    ~(spec_matches : (Fpath.t, file_extraction) Hashtbl.t)
    ~(file_path : Fpath.t)
    (acc : file_init_acc)
    : file_init_acc =
  let abs_file = Fpath.normalize file_path in
  match Hashtbl.find_opt ast_table file_path with
  | None ->
    Log.err (fun m ->
        m "interfile dispatch: file %s not in ast_table"
          (Fpath.to_string file_path));
    acc
  | Some ast ->
  (* Per-file cache: Range.t is byte-position only and would collide
     across files. *)
  let formula_cache =
    Formula_cache.mk_specialized_formula_cache [rule]
  in
  let xconf' =
    Match_env.adjust_xconfig_with_rule_options xconf rule.R.options
  in
  let lazy_linecol = lazy (Pos.full_converters_large file_path) in
  let taint_inst_of (inst_opt : Taint_rule_inst.t option) : Taint_rule_inst.t =
    match inst_opt with
    | Some ti ->
      { ti with Taint_rule_inst.project_root = path_root }
    | None ->
      let empty_preds : Taint_rule_inst.spec_predicates = {
        is_source = (fun _any -> []);
        is_propagator = (fun _any -> []);
        is_sanitizer = (fun _any -> []);
        is_sink = (fun _any -> []);
      } in
      Taint_rule_inst.{
        lang;
        file = file_path;
        project_root = path_root;
        rule_id = fst rule.R.id;
        options = xconf'.Match_env.config;
        track_control = false;
        preds = empty_preds;
        handle_effects = (fun _fn_name effects -> effects);
        recursive = false;
        java_props_cache = Hashtbl.create 0;
        constructor_instance_vars = Hashtbl.create 16;
        taint_liveness = xconf'.Match_env.taint_liveness;
      }
  in
  let fid_filter (fid : Function_id.t) : bool =
    FidSet.mem (Interfile_graph.absolutify_fid path_root fid) fid_set
  in
  (* The file's functions were lowered once for every rule's subgraph; this
     rule keeps its own. A file absent from the table is lowered with the
     rule's matching, under its time limit. *)
  let shared_info_map : Match_tainting_mode.fun_info FunctionMap.t option =
    Hashtbl.find_opt function_maps abs_file
    |> Option.map
         (FunctionMap.filter
            (fun (fid : Function_id.t) (_ : Match_tainting_mode.fun_info) ->
              fid_filter fid))
  in
  (* Without predicates no global is tainted and no initialiser reaches a
     sink, so the global environment is empty. *)
  let file_setup (inst_opt : Taint_rule_inst.t option) :
      file_env * Match_tainting_mode.fun_info FunctionMap.t =
    let taint_inst = taint_inst_of inst_opt in
    let glob_env, glob_effects =
      match inst_opt with
      | Some _ -> Taint_input_env.mk_file_env taint_inst ast
      | None -> (Lval_env.empty, Effects.empty)
    in
    let info_map =
      match shared_info_map with
      | Some info_map -> info_map
      | None ->
        Match_tainting_mode.build_info_map ~lang
          ~taint_liveness:taint_inst.taint_liveness ~fid_filter ast
    in
    ({ ast; taint_inst; glob_env; glob_effects }, info_map)
  in
  let without_predicates () :
      file_env * Match_tainting_mode.fun_info FunctionMap.t =
    ( { ast; taint_inst = taint_inst_of None; glob_env = Lval_env.empty;
        glob_effects = Effects.empty },
      Option.value shared_info_map ~default:FunctionMap.empty )
  in
  let within_timeout (f : unit -> Taint_rule_inst.t option) :
      (file_env * Match_tainting_mode.fun_info FunctionMap.t) * E.t list =
    match
      Match_rules.timeout_function (rule :> R.rule) file_path timeout
        (fun () -> file_setup (f ()))
    with
    | Some setup -> (setup, [])
    | None ->
      (without_predicates (),
       [ Match_rules.timeout_error (fst rule.R.id) file_path ])
  in
  (* Extraction already matched the rule's sources and sinks on this file:
     reuse them and match the rest. A file without them (a companion, or
     one the extraction prefilter skipped) is matched here, as before.
     A file whose setup exceeds the time limit gets no predicates, not even
     the sources and sinks extraction found: its functions stay in the
     rule's analysis, as those of a file where no pattern of the rule
     matches, if the shared lowering lowered them, and are missing from it
     otherwise. *)
  let (file_env, raw_info_map), timeout_errors =
    match Hashtbl.find_opt spec_matches abs_file with
    | Some (Extracted source_sink_matches) ->
      within_timeout (fun () ->
          Match_taint_spec.complete_spec_matches
            ~per_file_formula_cache:formula_cache xconf'
            (Match_taint_spec.xtarget_of_file ~lazy_linecol file_path
               (ast, []) rule)
            rule source_sink_matches
          |> fst
          |> Match_taint_spec.taint_config_of_spec_matches ~allow_partial:true
               xconf' lang file_path rule)
    (* the extraction reported the timeout *)
    | Some Extraction_timeout -> (fst (within_timeout (fun () -> None)), [])
    | None ->
      within_timeout (fun () ->
          Match_taint_spec.taint_config_of_rule
            ~per_file_formula_cache:formula_cache ~lazy_linecol
            ~allow_partial:true
            xconf' lang file_path (ast, []) rule
          |> Option.map (fun (ti, _spec_matches, _expls) -> ti))
  in
  let taint_inst = file_env.taint_inst in
  let enriched_map =
    FunctionMap.map
      (fun (info : Match_tainting_mode.fun_info) ->
         { info with
           file_ast = Some ast;
           taint_inst = Some taint_inst;
           name = IL.absolutify_name path_root info.name })
      raw_info_map
  in
  (* Re-key by absolutified fid to match graph vertex ids. *)
  let resolved_map =
    FunctionMap.fold
      (fun (fid : Function_id.t)
        (info : Match_tainting_mode.fun_info)
        (map_acc : Match_tainting_mode.fun_info FunctionMap.t) ->
        let abs_fid = Interfile_graph.absolutify_fid path_root fid in
        FunctionMap.add abs_fid info map_acc)
      enriched_map FunctionMap.empty
  in
  { fi_info_map =
      FunctionMap.union keep_earlier acc.fi_info_map resolved_map;
    fi_file_envs =
      FpathMap.add abs_file file_env acc.fi_file_envs;
    fi_errors = List.rev_append timeout_errors acc.fi_errors;
  }

let fid_set_of_graph (graph : Call_graph.G.t) : FidSet.t =
  Call_graph.G.fold_vertex FidSet.add graph FidSet.empty

(* Base path for absolutifying a target's token paths: cwd if its internal
   path is relative, None if already absolute. *)
let build_target_root_map ~(cwd : Fpath.t) (targets : Target.t list)
    : path_with_root FpathMap.t =
  List.fold_left (fun (acc : path_with_root FpathMap.t) (target : Target.t) ->
      match target with
      | Regular ({ path = { internal_path_to_content; _ }; _ }) ->
        let abs_path, path_with_root = canonical_path ~cwd internal_path_to_content in
        FpathMap.add abs_path path_with_root acc
      | Lockfile _ -> acc)
    FpathMap.empty targets

(* None for non-target subgraph files (already absolute; absolutify is a no-op). *)
let path_root_for_file
    (target_root_map : path_with_root FpathMap.t)
    (file_path : Fpath.t) : Fpath.t option =
  match FpathMap.find_opt (Fpath.normalize file_path) target_root_map with
  | Some { root; _ } -> root
  | None -> None

let is_target_file
    (target_root_map : path_with_root FpathMap.t)
    (file_path : Fpath.t) : bool =
  FpathMap.mem (Fpath.normalize file_path) target_root_map

type rule_subgraph = {
  rsg_lang_context : lang_context;
  rsg_specs : rule_specs;
  rsg_xconf : Match_env.xconfig;
  rsg_relevant_graph : Call_graph.G.t;
  rsg_topo_order : Function_id.t list;
  rsg_files : Fpath.t list;
  rsg_fid_set : FidSet.t;
  rsg_reached_depth_bound : int option;
      (* the depth at which a search stopped with calls beyond it *)
}

(* Break direct impl→interface cycles so impls precede interfaces in the
   topo fold.  Only direct cycles; indirect ones survive as SCCs and are
   iterated to a fixpoint by [Sig_engine]. *)
let prune_impl_interface_cycles (graph : Call_graph.G.t) : int =
  let to_remove =
    Call_graph.G.fold_edges_e
      (fun (dispatch_e : Call_graph.G.E.t) (acc : Call_graph.G.E.t list) ->
         let label = Call_graph.G.E.label dispatch_e in
         match label.Call_graph.kind with
         | Call_graph.Dispatch ->
             let impl = Call_graph.G.E.src dispatch_e in
             let iface = Call_graph.G.E.dst dispatch_e in
             Call_graph.G.fold_succ_e
               (fun (call_e : Call_graph.G.E.t)
                    (inner_acc : Call_graph.G.E.t list) ->
                  let call_label = Call_graph.G.E.label call_e in
                  if Call_graph.equal_edge_kind call_label.Call_graph.kind
                       Call_graph.Call
                     && Function_id.equal (Call_graph.G.E.dst call_e) impl
                  then call_e :: inner_acc
                  else inner_acc)
               graph iface acc
         | Call_graph.Call -> acc)
      graph []
  in
  List.iter (Call_graph.G.remove_edge_e graph) to_remove;
  List.length to_remove

(* None when sources/sinks or the resulting subgraph are empty. *)
let compute_rule_subgraph
    ~(xconf : Match_env.xconfig)
    ~(lc : lang_context)
    ~(specs : rule_specs)
    : rule_subgraph option =
  let rule = specs.rs_rule in
  let sources = specs.rs_sources in
  let sinks = specs.rs_sinks in
  if List_.null sources && List_.null sinks then begin
    Log.info (fun m ->
        m "interfile dispatch: rule %s has no sources or sinks, skipping"
          (Rule_ID.to_string (fst rule.R.id)));
    None
  end else
    let xconf' =
      Match_env.adjust_xconfig_with_rule_options xconf rule.R.options
    in
    let interfile_graph = lc.lc_interfile_graph in
    (* the default applies when neither the scan nor the rule sets a depth *)
    let interfile_depth =
      Some
        (Option.value ~default:Limits_semgrep.taint_INTERFILE_DEPTH
           xconf'.Match_env.config.taint_interfile_depth)
    in
    let src_in = List.filter (Call_graph.G.mem_vertex interfile_graph) sources in
    let snk_in = List.filter (Call_graph.G.mem_vertex interfile_graph) sinks in
    Log.info (fun m ->
        m "interfile dispatch: rule %s: %d sources, %d sinks, \
           sources_in_graph=%d sinks_in_graph=%d"
          (Rule_ID.to_string (fst rule.R.id))
          (List.length sources) (List.length sinks)
          (List.length src_in) (List.length snk_in));
    (* An empty side only proves there is no flow when the scan covered every
       file the graph knows about; on a partial scan the counterpart may sit in
       a file that was never a target and so never had its specs extracted. *)
    let scan_is_partial =
      Interfile_graph.files_of_graph interfile_graph
      |> List.exists (fun f ->
             not (FpathSet.mem (Fpath.normalize f) specs.rs_target_files))
    in
    let relevant_graph, depth_bound_reached =
      match sources, sinks with
      | [], seeds
      | seeds, [] when scan_is_partial ->
        Graph_reachability.compute_seeded_subgraph ?depth:interfile_depth
          ~g_global:interfile_graph
          (Call_graph.G.create ()) ~seeds
      | _ ->
        Graph_reachability.compute_relevant_subgraph ?depth:interfile_depth
          ~g_global:interfile_graph
          (Call_graph.G.create ()) ~sources ~sinks
    in
    Log.info (fun m ->
        m "interfile dispatch: rule %s: relevant subgraph %d vertices, %d edges"
          (Rule_ID.to_string (fst rule.R.id))
          (Call_graph.G.nb_vertex relevant_graph)
          (Call_graph.G.nb_edges relevant_graph));
    let _n_pruned = prune_impl_interface_cycles relevant_graph in
    let topo_order =
      Call_graph.Topo.fold
        (fun (fn : Function_id.t) (acc : Function_id.t list) -> fn :: acc)
        relevant_graph []
      |> List.rev
    in
    let subgraph_files = Interfile_graph.files_of_graph relevant_graph in
    let graph_fid_set = fid_set_of_graph relevant_graph in
    (* Include target files with source/sink matches but no subgraph
       vertices, so their epilogue still runs. *)
    let source_sink_files =
      List.filter_map Function_id.file_of (sources @ sinks)
      |> List.map Fpath.normalize
      |> List.sort_uniq Fpath.compare
    in
    let files =
      let subgraph_file_set = FpathSet.of_list subgraph_files in
      let extra =
        List.filter (fun fp -> not (FpathSet.mem fp subgraph_file_set))
          source_sink_files
      in
      if extra <> [] then
        Log.info (fun m ->
            m "interfile dispatch: rule %s: including %d target files \
               with source/sink matches but no subgraph vertices"
              (Rule_ID.to_string (fst rule.R.id))
              (List.length extra));
      subgraph_files @ extra
    in
    (* Source/sink functions not in the graph; appended (no edges). *)
    let orphan_fids =
      List.filter
        (fun fid -> not (FidSet.mem fid graph_fid_set))
        (sources @ sinks)
    in
    if orphan_fids <> [] then
      Log.info (fun m ->
          m "interfile dispatch: rule %s: appending %d orphan \
             source/sink fids to topo order"
            (Rule_ID.to_string (fst rule.R.id))
            (List.length orphan_fids));
    let topo_order = topo_order @ orphan_fids in
    let fid_set = FidSet.union graph_fid_set (FidSet.of_list orphan_fids) in
    if List_.null files then None
    else
      Some {
        rsg_lang_context = lc;
        rsg_specs = specs;
        rsg_xconf = xconf';
        rsg_relevant_graph = relevant_graph;
        rsg_topo_order = topo_order;
        rsg_files = files;
        rsg_fid_set = fid_set;
        rsg_reached_depth_bound =
          (if depth_bound_reached then interfile_depth else None);
      }

let empty_file_init_acc : file_init_acc =
  { fi_info_map = FunctionMap.empty;
    fi_file_envs = FpathMap.empty;
    fi_errors = [] }

(* [earlier] covers files before [later] in the rule's file order; the merge
   gives the result of one fold over both. *)
let merge_file_init_accs (earlier : file_init_acc) (later : file_init_acc)
    : file_init_acc =
  { fi_info_map =
      FunctionMap.union keep_earlier earlier.fi_info_map later.fi_info_map;
    fi_file_envs =
      FpathMap.union keep_earlier earlier.fi_file_envs later.fi_file_envs;
    fi_errors = later.fi_errors @ earlier.fi_errors;
  }

(* Precondition: all [files] are in [ast_table]. *)
let init_files
    ~(timeout : Match_rules.timeout_config option)
    ~(ast_table : (Fpath.t, G.program) Hashtbl.t)
    ~(function_maps :
        (Fpath.t, Match_tainting_mode.fun_info FunctionMap.t) Hashtbl.t)
    ~(target_root_map : path_with_root FpathMap.t)
    (rsg : rule_subgraph) (files : Fpath.t list)
    : file_init_acc =
  let lang = rsg.rsg_lang_context.lc_lang in
  let rule = rsg.rsg_specs.rs_rule in
  let rule_id = fst rule.R.id in
    List.fold_left
      (fun (acc : file_init_acc) (file_path : Fpath.t) ->
         let path_root = path_root_for_file target_root_map file_path in
         try
           init_file ~lang ~rule ~xconf:rsg.rsg_xconf ~timeout ~path_root
             ~fid_set:rsg.rsg_fid_set
             ~ast_table ~function_maps
             ~spec_matches:rsg.rsg_specs.rs_spec_matches ~file_path acc
         with
         | exn ->
           (* contained to the file: its functions are missing from the
              rule's interfile state *)
           let exn = Exception.catch exn in
           Log.warn (fun m ->
               m "interfile dispatch: skipping file %s for rule %s, its \
                  functions are excluded from cross-file analysis: %s"
                 (Fpath.to_string file_path)
                 (Rule_ID.to_string rule_id)
                 (Exception.to_string exn));
           { acc with
             fi_errors =
               file_error ~rule_id ~file:file_path exn :: acc.fi_errors })
      empty_file_init_acc files

let rule_state_of_init
    ~(target_root_map : path_with_root FpathMap.t)
    ~(scanning_roots : Scanning_root.directory list)
    (rsg : rule_subgraph) (init_acc : file_init_acc)
    : rule_state * E.t list =
  let lang = rsg.rsg_lang_context.lc_lang in
  let rule = rsg.rsg_specs.rs_rule in
  let sccs = Sig_fixpoint.sccs_callees_first rsg.rsg_relevant_graph in
  ({
    rule;
    lang;
    relevant_graph = rsg.rsg_relevant_graph;
    topo_order = rsg.rsg_topo_order;
    info_map = init_acc.fi_info_map;
    file_envs = init_acc.fi_file_envs;
    builtin_signature_db =
      Some (Builtin_models.create_all_builtin_models lang);
    match_on = Match_tainting_mode.match_on_of_xconf rsg.rsg_xconf;
    target_root_map;
    scanning_roots;
    sccs;
    recursive_fids =
      Sig_fixpoint.recursive_members rsg.rsg_relevant_graph sccs
      |> FidSet.of_list;
  }, init_acc.fi_errors)

(* Returns None (not raise) on a miss: a raise plus Core_scan's silent-warn
   handler would drop every finding for the rule. *)
let taint_inst_of_info (rs : rule_state) (fid : Function_id.t)
    (info : Match_tainting_mode.fun_info)
    : (Taint_rule_inst.t * G.program) option =
  match info.Match_tainting_mode.taint_inst,
        info.Match_tainting_mode.file_ast with
  | Some ti, Some ast ->
    Some
      ({ ti with
         Taint_rule_inst.recursive = FidSet.mem fid rs.recursive_fids },
       ast)
  | None, _ ->
    Log.warn (fun m ->
        m "interfile: function %s missing taint_inst — skipping (likely \
           init_file bug)"
          (Function_id.show_debug fid));
    None
  | _, None ->
    Log.warn (fun m ->
        m "interfile: function %s missing file_ast — skipping (likely \
           init_file bug)"
          (Function_id.show_debug fid));
    None

let glob_env_of_fid (rs : rule_state) (fid : Function_id.t) : Lval_env.t =
  match file_of_fid fid with
  | Some fp ->
    (match FpathMap.find_opt fp rs.file_envs with
     | Some fe -> fe.glob_env
     | None ->
       Log.warn (fun m ->
           m "interfile dispatch: no file_env for %s (function %s)"
             (Fpath.to_string fp)
             (Function_id.show_debug fid));
       Lval_env.empty)
  | None ->
    Log.warn (fun m ->
        m "interfile dispatch: function %s has no file path"
          (Function_id.show_debug fid));
    Lval_env.empty

let extract_and_check_function
    (rs : rule_state)
    (fid : Function_id.t)
    (info : Match_tainting_mode.fun_info)
    ~(detect_findings : bool)
    (db : Shape_and_sig.signature_database)
    : Shape_and_sig.signature_database * PM.t list =
  match taint_inst_of_info rs fid info with
  | None ->
    (db, [])
  | Some (fn_taint_inst, fun_ast) ->
    let glob_env = glob_env_of_fid rs fid in
    let updated_db, findings =
      (* No [~call_graph]: interfile callee resolution is sid-only (the
         [id_callee_definition] def-site sids stamped by projidx). The local
         call-graph fallback is for the intrafile path. *)
      Match_tainting_mode.extract_and_check
        ?builtin_signature_db:rs.builtin_signature_db
        ~glob_env
        ~lang:rs.lang ~db ~match_on:rs.match_on
        ~taint_inst:fn_taint_inst ~ast:fun_ast
        ~detect_findings
        info
    in
    if not (List_.null findings) then
      Log.debug (fun m ->
          m "interfile: rule=%s fn=%s found %d match(es)"
            (Rule_ID.to_string (fst rs.rule.R.id))
            (IL.show_name info.Match_tainting_mode.name)
            (List.length findings));
    (updated_db, findings)

let rule_id_of (rs : rule_state) : Rule_ID.t =
  fst rs.rule.R.id


(* Consumed by tools/opengrep-interfile-graph (not built by [make core]). *)
let relevant_graph_of (rs : rule_state) : Call_graph.G.t =
  rs.relevant_graph

let topo_order_of (rs : rule_state) : Function_id.t list =
  rs.topo_order

(* Prefer id_resolved_alternatives (AST mirror of Dispatch edges), fall
   back to graph dispatch_predecessors; drop self-references. *)
let dispatch_impls (rs : rule_state) (fid : Function_id.t) : Function_id.t list =
  let from_alts =
    match FunctionMap.find_opt fid rs.info_map with
    | None -> []
    | Some info ->
      !(info.Match_tainting_mode.name.IL.id_info.G.id_resolved_alternatives)
      |> List.filter_map (fun ((_, sid) : G.resolved_name) ->
             if G.SId.is_unsafe_default sid then None
             else Some (Function_id.of_sid sid))
  in
  let impls =
    match from_alts with
    | [] -> Call_graph.dispatch_predecessors rs.relevant_graph fid
    | xs -> xs
  in
  List.filter (fun (pred : Function_id.t) ->
      not (Function_id.equal pred fid)) impls

let has_body (rs : rule_state) (fid : Function_id.t) : bool =
  match FunctionMap.find_opt fid rs.info_map with
  | None -> false
  | Some (info : Match_tainting_mode.fun_info) ->
      Func_info.has_body info.Match_tainting_mode.fdef

let dispatch_merge_fbdecl (rs : rule_state)
    (fid : Function_id.t) (fid_arity : int)
    (db : Shape_and_sig.signature_database)
    : Shape_and_sig.signature_database =
  let dpreds = dispatch_impls rs fid in
  let impl_sigs =
    dpreds
    |> List.filter_map (fun (pred : Function_id.t) ->
           Shape_and_sig.lookup_signature db pred fid_arity)
  in
  let interface_sig_opt =
    Shape_and_sig.lookup_signature db fid fid_arity
  in
  match interface_sig_opt, impl_sigs with
  | _, [] -> db
  | None, _ ->
      Log.debug (fun m ->
          m "merge_dispatch: interface sig not found for %s, \
             skipping dispatch merge"
            (Function_id.show_debug fid));
      db
  | Some interface_sig, _ ->
      let representative_sig =
        if has_body rs fid then Some interface_sig else None
      in
      let merged =
        Sig_inst.merge_dispatch_signatures ?representative_sig impl_sigs
          interface_sig
      in
      let ext_sig =
        { Shape_and_sig.sig_ = merged;
          arity =
            Shape_and_sig.Arity_exact
              (List.length merged.Shape_and_sig.Signature.params) }
      in
      Shape_and_sig.replace_signature db fid ext_sig

let initial_sig_db (_rs : rule_state) : Shape_and_sig.signature_database =
  Builtin_models.init_signature_database None

let fid_arity_of (rs : rule_state) (info : Match_tainting_mode.fun_info)
    : int =
  Match_tainting_mode.get_arity
    (Tok.unbracket info.Match_tainting_mode.fdef.AST_generic.fparams)
    info rs.lang

(* The signatures of a rule's functions once the fixpoint is stable. *)
type rule_signatures = {
  sig_rule_state : rule_state;
  converged_db : Shape_and_sig.signature_database;
  topo_universe : FidSet.t;
}

let signature_fixpoint (rs : rule_state) : rule_signatures =
  (* Same task boundary for the guard-atom intern table: it is domain-local
     and cleared per target in the intrafile path, but a run of interfile
     rules on one domain would otherwise let it grow unbounded. *)
  Effect_guard.reset_intern ();
  let initial_db = initial_sig_db rs in
  (* A function's own signatures replace its db entry ([Sig_fixpoint.store]). *)
  let extract_replace (fid : Function_id.t)
      (info : Match_tainting_mode.fun_info)
      (db : Shape_and_sig.signature_database)
      : Shape_and_sig.signature_database =
    match taint_inst_of_info rs fid info with
    | None -> db
    | Some (fn_taint_inst, fun_ast) ->
      let db', fresh =
        Match_tainting_mode.extract_signatures
          ?builtin_signature_db:rs.builtin_signature_db
          ~lang:rs.lang ~db ~taint_inst:fn_taint_inst ~ast:fun_ast info
      in
      (* growth of a function's signature across the fixpoint rounds *)
      Log.debug (fun m ->
          m "interfile fixpoint: %s: %d signature(s), %d effects%s"
            (Function_id.show_debug fid) (List.length fresh)
            (List.fold_left
               (fun acc (xs : Shape_and_sig.extended_sig) ->
                 acc
                 + Shape_and_sig.Effects.cardinal
                     xs.Shape_and_sig.sig_.Shape_and_sig.Signature.effects)
               0 fresh)
            (if fn_taint_inst.Taint_rule_inst.recursive then ", recursive"
             else ""));
      Sig_fixpoint.store ~max_shape_depth:(Taint_shape.max_poly_offset rs.lang)
        fid fresh db'
  in
  (* Phase 1: SCC signature fixpoint, no finding emission. *)
  let analyze (fid : Function_id.t)
      (db : Shape_and_sig.signature_database)
      : Shape_and_sig.signature_database =
    match FunctionMap.find_opt fid rs.info_map with
    | None -> db
    | Some info -> (
        match info.Match_tainting_mode.fdef.G.fbody with
        | G.FBDecl _
        | G.FBNothing ->
          (* Interface/abstract: signature comes from merging concrete impls.
             Don't store an empty sig when no impls exist — unsound (callers
             would see "no effects" instead of conservative propagation).
             [dispatch_merge_fbdecl] replaces the interface entry, so it does
             not accumulate across iterations. *)
          let fid_arity = fid_arity_of rs info in
          let dpreds = dispatch_impls rs fid in
          let has_impls =
            dpreds
            |> List.exists (fun (pred : Function_id.t) ->
                   Option.is_some
                     (Shape_and_sig.lookup_signature db pred fid_arity))
          in
          if not has_impls then db
          else dispatch_merge_fbdecl rs fid fid_arity (extract_replace fid info db)
        | _ ->
          (* An overload group's representative carries the union of its
             members' signatures on top of its own; nothing else has
             dispatch predecessors. *)
          let db = extract_replace fid info db in
          if List_.null (dispatch_impls rs fid) then db
          else dispatch_merge_fbdecl rs fid (fid_arity_of rs info) db)
  in
  (* Edge-less SOURCE seeds are outside the SCC list, so nothing else
     computes their signature — yet the epilogue and the
     [id_callee_definition]-stamp
     channel both reach one without any graph edge.  Restricted to sources:
     an edge-less sink anchors a finding where it already is and needs no
     signature, and analyzing every orphan means a CFG build plus dataflow
     per seed per rule (minutes on a large corpus). *)
  let rule_id_str = Rule_ID.to_string (fst rs.rule.R.id) in
  let converged_db =
    timed (Printf.sprintf "rule %s: signature fixpoint (%d functions)"
             rule_id_str (List.length rs.topo_order))
    @@ fun () ->
    Sig_fixpoint.run ~rule_id:(fst rs.rule.R.id) ~graph:rs.relevant_graph
      ~sccs:rs.sccs ~analyze initial_db
  in
  {
    sig_rule_state = rs;
    converged_db;
    topo_universe = FidSet.of_list rs.topo_order;
  }

(* Phase 2: single match-emission pass over the converged DB.  Every
   function's callees already have their final signatures, so the DB is not
   threaded.  The constructor instance variable table is per file, in the
   file's [taint_inst], so the functions of one file are analysed in
   topological order. *)
let function_findings (sigs : rule_signatures) (fid : Function_id.t)
    : PM.t list =
  let rs = sigs.sig_rule_state in
  match FunctionMap.find_opt fid rs.info_map with
  | None -> []
  | Some info -> (
      match info.Match_tainting_mode.fdef.G.fbody with
      | G.FBDecl _
      | G.FBNothing -> []
      | _ ->
        (* Detect in companions too, not just targets.  A cross-file finding
           is emitted while analysing the CALLER that instantiates the
           callee's signature, so when only the sink's file was targeted the
           caller is a companion and gating on it drops the finding even
           though the sink itself is in scope.  Every finding is then kept
           by its own file, whoever was analysed: a target caller's finding
           at a sink in a companion is outside the requested scope too.  On
           a whole-project scan every file is a target and this costs
           nothing. *)
        if Option.is_none (file_of_fid fid) then []
        else
          let _db, findings =
            extract_and_check_function rs fid info ~detect_findings:true
              sigs.converged_db
          in
          List.filter
            (fun (pm : PM.t) ->
               is_target_file rs.target_root_map
                 pm.PM.path.Target.internal_path_to_content)
            findings)

(* Consumed by tools/opengrep-interfile-graph (not built by [make core]). *)
let extract_signatures (rs : rule_state)
    : Shape_and_sig.signature_database =
  Log.info (fun m ->
      m "interfile dispatch: extracting signatures for rule %s (%d functions)"
        (Rule_ID.to_string (fst rs.rule.R.id))
        (List.length rs.topo_order));
  (signature_fixpoint rs).converged_db

(* Findings must report the path the scan was given, not the normalised
   absolute form used internally for graph identity: the reported path is
   hashed verbatim into the finding's fingerprint (match_based_id), so an
   absolute path ties fingerprints to the checkout directory and breaks
   cross-run comparison (e.g. between CI runners).  [target_root_map]
   keeps each target's path, as the scan listed it, by its canonical
   path, so a finding in a target reports the same path that a per-target
   scan reports.  A companion file, one that appears only inside a taint
   trace, is reported under the root of the finding by the same rule, and
   stays absolute when it lies under no root. *)
let rebase_file (target_root_map : path_with_root FpathMap.t)
    (file : Fpath.t) : Fpath.t option =
  match FpathMap.find_opt (Fpath.normalize file) target_root_map with
  | Some { path; _ } -> Some path
  | None -> None

let root_of_match (scanning_roots : Scanning_root.directory list)
    (listed : Fpath.t) (canon : Fpath.t) : Scanning_root.directory option =
  List.find_opt
    (fun (root : Scanning_root.directory) ->
      match Scanning_root.path_under_root root canon with
      | Some under_root ->
          Fpath.equal under_root.Scanning_root.listed listed
      | None -> false)
    scanning_roots

let rebase_loc (rebase : Fpath.t -> Fpath.t option) (loc : Tok.location)
    : Tok.location =
  match rebase loc.Tok.pos.Pos.file with
  | Some file -> { loc with Tok.pos = { loc.Tok.pos with Pos.file = file } }
  | None -> loc

let rebase_tok (rebase : Fpath.t -> Fpath.t option) (tok : Tok.t) : Tok.t =
  Tok.fix_location (rebase_loc rebase) tok

let rec rebase_call_trace (rebase : Fpath.t -> Fpath.t option)
    (ct : Taint_trace.call_trace) : Taint_trace.call_trace =
  match ct with
  | Taint_trace.Toks toks ->
      Taint_trace.Toks (List_.map (rebase_tok rebase) toks)
  | Taint_trace.Call { call_toks; intermediate_vars; call_trace } ->
      Taint_trace.Call
        {
          call_toks = List_.map (rebase_tok rebase) call_toks;
          intermediate_vars =
            Taint_trace.map_toks (rebase_tok rebase) intermediate_vars;
          call_trace = rebase_call_trace rebase call_trace;
        }

let rebase_trace (rebase : Fpath.t -> Fpath.t option) (trace : Taint_trace.t)
    : Taint_trace.t =
  List_.map
    (fun (item : Taint_trace.item) ->
      {
        Taint_trace.source_trace = rebase_call_trace rebase item.source_trace;
        tokens =
          Taint_trace.map_toks (rebase_tok rebase) item.Taint_trace.tokens;
        sink_trace = rebase_call_trace rebase item.Taint_trace.sink_trace;
      })
    trace

let rebase_pm (scanning_roots : Scanning_root.directory list)
    (target_root_map : path_with_root FpathMap.t) (pm : PM.t)
    : PM.t =
  let rebase_target = rebase_file target_root_map in
  let canon = Fpath.normalize pm.PM.path.Target.internal_path_to_content in
  let rebase : Fpath.t -> Fpath.t option =
    match
      Option.bind (FpathMap.find_opt canon target_root_map)
        (fun ({ path = listed; _ } : path_with_root) ->
          root_of_match scanning_roots listed canon)
    with
    | Some root ->
        fun (file : Fpath.t) ->
          (match rebase_target file with
          | Some _ as rebased -> rebased
          | None ->
              Scanning_root.path_under_root root (Fpath.normalize file)
              |> Option.map (fun (under_root : Scanning_root.under_root) ->
                     under_root.Scanning_root.listed))
    | None -> rebase_target
  in
  let path =
    let internal_path_to_content =
      match rebase pm.PM.path.Target.internal_path_to_content with
      | Some p -> p
      | None -> pm.PM.path.Target.internal_path_to_content
    in
    let origin =
      match pm.PM.path.Target.origin with
      | Origin.File f as orig -> (
          match rebase f with
          | Some p -> Origin.File p
          | None -> orig)
      | orig -> orig
    in
    { Target.internal_path_to_content; origin }
  in
  let min_loc, max_loc = pm.PM.range_loc in
  let range_loc = (rebase_loc rebase min_loc, rebase_loc rebase max_loc) in
  let taint_trace =
    Option.map
      (fun (lz : Taint_trace.t Lazy.t) ->
        lazy (rebase_trace rebase (Lazy.force lz)))
      pm.PM.taint_trace
  in
  let tokens =
    lazy (List_.map (rebase_tok rebase) (Lazy.force pm.PM.tokens))
  in
  { pm with PM.path; range_loc; taint_trace; tokens }

(* The cost of a chunk's epilogue, for the timing log. *)
type epilogue_timing = {
  epilogue_files : int;
  cfg_secs : float;
  class_init_secs : float;
  top_secs : float;
}

(* The findings of one chunk of a rule's files: the global effects and the
   epilogue of each file, and the findings of each function defined there. *)
type chunk_findings = {
  glob_by_file : PM.t list FpathMap.t;
  by_function : PM.t list FunctionMap.t;
  epilogue_by_file : (PM.t list * PM.t list) FpathMap.t;
      (* class-init findings, top-level findings *)
}

let empty_chunk_findings : chunk_findings =
  { glob_by_file = FpathMap.empty;
    by_function = FunctionMap.empty;
    epilogue_by_file = FpathMap.empty }

let epilogue_relevant (sigs : rule_signatures) (file_path : Fpath.t)
    (fe : file_env) : bool =
  let rs = sigs.sig_rule_state in
  let top_fid =
    Function_id.of_il_name
      (Graph_from_AST.top_level_name_of_ast ~file:file_path fe.ast)
    |> Interfile_graph.absolutify_fid
         (path_root_for_file rs.target_root_map file_path)
  in
  FidSet.mem top_fid sigs.topo_universe

let epilogue_file (sigs : rule_signatures)
    (effects_to_matches : Effects.t -> PM.t list) (file_path : Fpath.t)
    (fe : file_env) (timing : epilogue_timing)
    : (PM.t list * PM.t list) * epilogue_timing =
  let rs = sigs.sig_rule_state in
  let final_db = sigs.converged_db in
  (* Built per rule: only epilogue-relevant files reach here, and
     the dataflow check below dominates the cfg build. *)
  let (top_cfg, class_init_cfgs), cfg_secs =
    Common.with_time @@ fun () ->
    ( Match_tainting_mode.build_top_level_cfg rs.lang ~file:file_path
        ~taint_liveness:fe.taint_inst.taint_liveness fe.ast,
      Match_tainting_mode.build_class_init_cfgs rs.lang
        ~taint_liveness:fe.taint_inst.taint_liveness fe.ast )
  in
  let class_init_effects, class_init_secs =
    Common.with_time @@ fun () ->
    Match_tainting_mode.check_class_inits_prebuilt fe.taint_inst
      class_init_cfgs
      ~signature_db:final_db
      ?builtin_signature_db:rs.builtin_signature_db
      ()
  in
  let top_effects, top_secs =
    Common.with_time @@ fun () ->
    Match_tainting_mode.check_top_level_prebuilt fe.taint_inst
      top_cfg
      ~signature_db:final_db
      ?builtin_signature_db:rs.builtin_signature_db
      ()
  in
  (* the shape of an expensive top-level CFG: calls versus method
     bodies lowered as lambdas *)
  if top_secs > 0.3 then
    Log_interfile_timing.Log.info (fun m ->
        let _, (fun_cfg : IL.fun_cfg) = top_cfg in
        let nodes = CFG.reachable_nodes fun_cfg.cfg |> List.of_seq in
        let calls =
          List.length
            (List.filter
               (fun (n : IL.node) ->
                 match n.n with
                 | IL.NInstr { i = IL.Call _; _ } -> true
                 | _ -> false)
               nodes)
        in
        let method_lambdas =
          List.length
            (List.filter
               (fun (n : IL.node) ->
                 match n.n with
                 | IL.NInstr
                     { i =
                         IL.AssignAnon
                           ( _,
                             IL.Lambda
                               { fkind = (G.Function | G.Method), _;
                                 _ } );
                       _ } ->
                     true
                 | _ -> false)
               nodes)
        in
        m "[interfile timing] rule %s: epilogue file %s: top-level \
           dataflow %.2fs, %d nodes, %d calls, %d lambdas of which \
           %d method bodies"
          (Rule_ID.to_string (fst rs.rule.R.id))
          (Fpath.to_string file_path) top_secs (List.length nodes)
          calls
          (IL.NameMap.cardinal fun_cfg.lambdas)
          method_lambdas);
  ( (effects_to_matches class_init_effects, effects_to_matches top_effects),
    { epilogue_files = timing.epilogue_files + 1;
      cfg_secs = timing.cfg_secs +. cfg_secs;
      class_init_secs = timing.class_init_secs +. class_init_secs;
      top_secs = timing.top_secs +. top_secs } )

let chunk_findings (sigs : rule_signatures) (files : Fpath.t list)
    : chunk_findings =
  let rs = sigs.sig_rule_state in
  let rule_id_str = Rule_ID.to_string (fst rs.rule.R.id) in
  (* The chunk continues from the constructor instance variable taint the
     fixpoint left in each file's [taint_inst]: a method analysed before its
     constructor reads the taint of the constructor's last analysis in the
     fixpoint. *)
  Effect_guard.reset_intern ();
  let effects_to_matches =
    Match_tainting_mode.pms_of_effects ~lang:rs.lang ~match_on:rs.match_on
  in
  let file_set = FpathSet.of_list files in
  let file_envs : (Fpath.t * file_env) list =
    List.filter_map
      (fun (file_path : Fpath.t) ->
        Option.map (fun (fe : file_env) -> (file_path, fe))
          (FpathMap.find_opt file_path rs.file_envs))
      files
  in
  (* glob_effects for target files (need no signatures). *)
  let glob_by_file =
    List.fold_left
      (fun (acc : PM.t list FpathMap.t) ((file_path, fe) : Fpath.t * file_env) ->
        if is_target_file rs.target_root_map file_path then
          FpathMap.add file_path (effects_to_matches fe.glob_effects) acc
        else acc)
      FpathMap.empty file_envs
  in
  let by_function =
    timed
      (Printf.sprintf "rule %s: evaluation (finding emission), %d files"
         rule_id_str (List.length files))
    @@ fun () ->
    List.fold_left
      (fun (acc : PM.t list FunctionMap.t) (fid : Function_id.t) ->
        match file_of_fid fid with
        | Some file when FpathSet.mem file file_set ->
            FunctionMap.add fid (function_findings sigs fid) acc
        | Some _
        | None -> acc)
      FunctionMap.empty rs.topo_order
  in
  (* Per-file epilogue (class-init + top-level) for target files.  Skip a
     file whose [<top_level>] vertex is outside rs.topo_order: its
     non-function code is on no source→sink path and can't produce a ToSink. *)
  let epilogue_by_file, timing =
    timed
      (Printf.sprintf "rule %s: epilogue (top-level/class-init), %d files"
         rule_id_str (List.length files))
    @@ fun () ->
    List.fold_left
      (fun ((acc, timing) : (PM.t list * PM.t list) FpathMap.t * epilogue_timing)
           ((file_path, fe) : Fpath.t * file_env) ->
        if not (is_target_file rs.target_root_map file_path) then (acc, timing)
        else if not (epilogue_relevant sigs file_path fe) then (acc, timing)
        else
          let findings, timing =
            epilogue_file sigs effects_to_matches file_path fe timing
          in
          (FpathMap.add file_path findings acc, timing))
      (FpathMap.empty,
       { epilogue_files = 0; cfg_secs = 0.; class_init_secs = 0.;
         top_secs = 0. })
      file_envs
  in
  Log_interfile_timing.Log.info (fun m ->
      m "[interfile timing] rule %s: epilogue detail: %d files, cfg build \
         %.2fs, class-init dataflow %.2fs, top-level dataflow %.2fs; dataflow \
         totals so far (all rules, all phases): %s"
        (Rule_ID.to_string (fst rs.rule.R.id))
        timing.epilogue_files timing.cfg_secs timing.class_init_secs
        timing.top_secs (Taint_timing.report ()));
  { glob_by_file; by_function; epilogue_by_file }

(* The rule's findings from its chunks, in the order of one serial pass over
   the rule's files and functions, so that [PM.uniq] keeps the same match of
   each duplicate set.  A chunk that failed is missing and contributes no
   findings. *)
let rule_findings (sigs : rule_signatures) (chunks : chunk_findings list)
    : PM.t list =
  let rs = sigs.sig_rule_state in
  let merged =
    List.fold_left
      (fun (acc : chunk_findings) (chunk : chunk_findings) ->
        { glob_by_file =
            FpathMap.union keep_earlier acc.glob_by_file chunk.glob_by_file;
          by_function =
            FunctionMap.union keep_earlier acc.by_function chunk.by_function;
          epilogue_by_file =
            FpathMap.union keep_earlier acc.epilogue_by_file
              chunk.epilogue_by_file })
      empty_chunk_findings chunks
  in
  let glob_matches =
    FpathMap.fold
      (fun (file_path : Fpath.t) (_ : file_env) (acc : PM.t list) ->
        match FpathMap.find_opt file_path merged.glob_by_file with
        | Some pms -> List.rev_append pms acc
        | None -> acc)
      rs.file_envs []
  in
  let topo_matches =
    List.fold_left
      (fun (acc : PM.t list) (fid : Function_id.t) ->
        match FunctionMap.find_opt fid merged.by_function with
        | Some pms -> List.rev_append pms acc
        | None -> acc)
      [] rs.topo_order
  in
  let epilogue_matches =
    FpathMap.fold
      (fun (file_path : Fpath.t) (_ : file_env) (acc : PM.t list) ->
        match FpathMap.find_opt file_path merged.epilogue_by_file with
        | Some (class_init, top) ->
            List.rev_append class_init (List.rev_append top acc)
        | None -> acc)
      rs.file_envs []
  in
  List.rev_append glob_matches
    (List.rev_append topo_matches epilogue_matches)
  |> List_.map (rebase_pm rs.scanning_roots rs.target_root_map)
  |> PM.uniq
  |> PM.no_submatches

let rule_id_of_signatures (sigs : rule_signatures) : Rule_ID.t =
  rule_id_of sigs.sig_rule_state

(* Parallel when ncores>1 and >1 item, else serial; failures go to [on_exn],
   which runs inside the worker domain, so it must not touch shared state.
   Workers' results come back as one list per outcome: successes, and the
   values [on_exn] returned for the failed items. *)
let run_parmap (caps : < Cap.fork >) ~(ncores : int) ~on_exn f items =
  let n = List.length items in
  let results =
    if ncores <= 1 || n <= 1 then
      List_.map
        (Domainslib_.wrap_result f ~exception_handler:on_exn)
        items
    else
      Domainslib_.parmap caps
        ~num_domains:(min ncores n)
        ~chunksize:1 ~exception_handler:on_exn
        f items
  in
  List.partition_map
    (function
      | Ok value -> Either.Left value
      | Error failure -> Either.Right failure)
    results

let parse_batch_size = 500

let spec_extract_batch_size = 2000

(* The files of a rule's state initialisation in one task: a rule's files are
   spread over the domains, and one task builds the states of enough files
   that its dispatch is a small part of its work. Batches of 250 to 1000 files
   take the same time on the interfile benchmarks. *)
let init_batch_size = 500

(* The files of a rule in one findings chunk: the chunks of a rule with many
   files spread over the domains, while one chunk analyses enough files that
   its dispatch and its share of the merge are a small part of its work. On
   the interfile benchmarks, where a few rules take most of the time, chunks
   of 128 or 256 files are slower than chunks of 64, and chunks of 32 are not
   faster. *)
let file_batch_size = 64

let chunks (n : int) (xs : 'a list) : 'a list list =
  let rec loop done_chunks cur cur_len = function
    | [] when cur_len = 0 -> List.rev done_chunks
    | [] -> List.rev (List.rev cur :: done_chunks)
    | item :: rest when cur_len < n ->
      loop done_chunks (item :: cur) (cur_len + 1) rest
    | item :: rest ->
      loop (List.rev cur :: done_chunks) [item] 1 rest
  in
  loop [] [] 0 xs

module IntMap = Map.Make (Int)

(* The chunks of every rule in one parallel map, so that a rule with many or
   expensive files does not hold up the others: [f i chunk] for each chunk of
   the [i]th rule. The results of a rule's chunks are folded with [merge]
   from [empty ()] in the order of its chunks, which the parallel map keeps.
   A rule with a failed chunk gives the error of its first failed chunk, from
   [on_exn], which runs in the worker domain. *)
let map_rule_chunks (caps : < Cap.fork >) ~(ncores : int)
    ~(on_exn : int -> Exception.t -> E.t) ~(empty : unit -> 'acc)
    ~(merge : 'acc -> 'result -> 'acc) (f : int -> 'chunk -> 'result)
    (rule_chunks : 'chunk list list) : ('acc, E.t) result list =
  let items : (int * 'chunk) list =
    rule_chunks
    |> List.mapi (fun (i : int) (chunks : 'chunk list) ->
           List_.map (fun (chunk : 'chunk) -> (i, chunk)) chunks)
    |> List.concat
  in
  let (successes : (int * 'result) list), (failures : (int * E.t) list) =
    run_parmap caps ~ncores
      ~on_exn:(fun ((i, _chunk) : int * 'chunk) (exn : Exception.t) ->
        (i, on_exn i exn))
      (fun ((i, chunk) : int * 'chunk) -> (i, f i chunk))
      items
  in
  let first_failures : E.t IntMap.t =
    List.fold_left
      (fun (acc : E.t IntMap.t) ((i, err) : int * E.t) ->
        IntMap.update i
          (function None -> Some err | Some first -> Some first)
          acc)
      IntMap.empty failures
  in
  let accs : 'acc IntMap.t =
    List.fold_left
      (fun (acc : 'acc IntMap.t) ((i, result) : int * 'result) ->
        IntMap.update i
          (fun (prev : 'acc option) ->
            Some (merge (Option.value prev ~default:(empty ())) result))
          acc)
      IntMap.empty successes
  in
  List.mapi
    (fun (i : int) (_ : 'chunk list) ->
      match IntMap.find_opt i first_failures with
      | Some err -> Error err
      | None -> Ok (Option.value (IntMap.find_opt i accs) ~default:(empty ())))
    rule_chunks

(* The rule's files in chunks of [file_batch_size]: the files of its states
   and the files of its functions, so that no function is left out. *)
let file_chunks (sigs : rule_signatures) : Fpath.t list list =
  let rs = sigs.sig_rule_state in
  FpathMap.fold
    (fun (file_path : Fpath.t) (_ : file_env) (acc : FpathSet.t) ->
      FpathSet.add file_path acc)
    rs.file_envs FpathSet.empty
  |> Fun.flip
       (List.fold_left (fun (acc : FpathSet.t) (fid : Function_id.t) ->
            match file_of_fid fid with
            | Some file -> FpathSet.add file acc
            | None -> acc))
       rs.topo_order
  |> FpathSet.elements
  |> chunks file_batch_size

(* Runs a task of a rule under the limits of the rule; None when the rule's
   time limit runs out. *)
type task_limit = {
  run :
    'a.
    Time_limit.shared_limit option -> Rule_ID.t -> (unit -> 'a) -> 'a option;
}

(* Phase 2 for every rule, in one parallel map over the chunks of all rules,
   each under the limits of its rule. The merge of a rule's chunks and
   [on_findings] of its findings run under the same limits once its chunks
   have returned. A rule with a failed or timed-out chunk or merge reports one
   error and no findings, as a rule whose analysis fails or times out as a
   whole. *)
let findings_of_rules (caps : < Cap.fork >) ~(ncores : int)
    ~(limit : task_limit) ~(on_findings : PM.t list -> unit)
    (rules : (rule_signatures * Time_limit.shared_limit option) list) :
    (Rule_ID.t * (PM.t list, E.t) result) list =
  let rule_array = Array.of_list rules in
  let outcomes : (chunk_findings list * bool, E.t) result list =
    map_rule_chunks caps ~ncores
      ~on_exn:(fun (i : int) (exn : Exception.t) ->
        rule_failure (rule_id_of_signatures (fst rule_array.(i))) exn)
      ~empty:(fun () -> ([], false))
      ~merge:(fun ((chunks, timed_out) : chunk_findings list * bool)
                  (result : chunk_findings option) ->
        match result with
        | Some chunk -> (chunk :: chunks, timed_out)
        | None -> (chunks, true))
      (fun (i : int) (files : Fpath.t list) ->
        let sigs, rule_limit = rule_array.(i) in
        limit.run rule_limit (rule_id_of_signatures sigs) (fun () ->
            chunk_findings sigs files))
      (List_.map
         (fun ((sigs, _) : rule_signatures * Time_limit.shared_limit option) ->
           file_chunks sigs)
         rules)
  in
  List.map2
    (fun ((sigs, rule_limit) : rule_signatures * Time_limit.shared_limit option)
         (outcome : (chunk_findings list * bool, E.t) result) ->
      let rule_id = rule_id_of_signatures sigs in
      ( rule_id,
        match outcome with
        | Error err -> Error err
        | Ok (_, true) -> Error (rule_timeout_error rule_id)
        | Ok (chunks, false) -> (
            (* [on_findings] runs once the rule's limits have returned, under
               the handlers below, as the hook of a target does. *)
            match
              Option.map (fun (matches : PM.t list) -> on_findings matches; matches)
                (limit.run rule_limit rule_id (fun () ->
                     rule_findings sigs (List.rev chunks)))
            with
            | Some matches -> Ok matches
            | None -> Error (rule_timeout_error rule_id)
            (* As in the per-target handler of [Core_scan], a resource failure
               is the rule's error, and any other exception is the rule's
               error unless the scan fails fast. *)
            | exception
                ((Out_of_memory | Stack_overflow
                 | Memory_limit.ExceededMemoryLimit _) as exn) ->
                Error (rule_failure rule_id (Exception.catch exn))
            | exception exn when not !Flag_semgrep.fail_fast ->
                Error (rule_failure rule_id (Exception.catch exn))) ))
    rules outcomes

(* A parsed batch holds the ASTs by file, the skipped tokens of the files
   parsed here, and the files whose parse raised, each with its error. *)
type parsed_batch =
  Lang.t * (Fpath.t, G.program) Hashtbl.t
  * (Fpath.t * Tok.location list) list * (Fpath.t * E.t) list

(* Reuse a [resolved] projidx AST when present (it carries the cross-file
   [id_callee_definition] stamps); otherwise fresh-parse. A failure is
   contained to its file. *)
let parse_file_batch
    ?(resolved : (string, G.program) Hashtbl.t = Hashtbl.create 0)
    (lang : Lang.t) (files : Fpath.t list) : parsed_batch =
  let tbl = Hashtbl.create (List.length files) in
  let skipped_tokens, failures =
    List.fold_left
      (fun ((skipped : (Fpath.t * Tok.location list) list),
            (failures : (Fpath.t * E.t) list)) (file : Fpath.t) ->
        let key = Fpath.to_string (Fpath.normalize file) in
        match Hashtbl.find_opt resolved key with
        | Some ast -> Hashtbl.replace tbl file ast; (skipped, failures)
        | None ->
          (match parse_file lang file with
           | ast, [] -> Hashtbl.replace tbl file ast; (skipped, failures)
           | ast, locs ->
             Hashtbl.replace tbl file ast;
             ((file, locs) :: skipped, failures)
           | exception exn ->
             (skipped,
              (file, file_error ~file (Exception.catch exn)) :: failures)))
      ([], []) files
  in
  (lang, tbl, skipped_tokens, failures)

(* the batch failed outside the per-file parse: every file failed *)
let failed_batch ((lang, batch) : Lang.t * Fpath.t list) (exn : Exception.t)
    : parsed_batch =
  Log.warn (fun m ->
      m "interfile parse: %s batch failed: %s" (Lang.to_string lang)
        (Exception.to_string exn));
  (lang, Hashtbl.create 0, [],
   List_.map (fun (file : Fpath.t) -> (file, file_error ~file exn)) batch)

let batch_asts (batches : parsed_batch list)
    : (Lang.t * (Fpath.t, G.program) Hashtbl.t) list =
  List_.map (fun ((lang, tbl, _, _) : parsed_batch) -> (lang, tbl)) batches

let batch_skipped_tokens (batches : parsed_batch list)
    : (Fpath.t * Tok.location list) list =
  List.concat_map
    (fun ((_, _, skipped_tokens, _) : parsed_batch) -> skipped_tokens)
    batches

let batch_failures (batches : parsed_batch list) : (Fpath.t * E.t) list =
  List.concat_map
    (fun ((_, _, _, failures) : parsed_batch) -> failures)
    batches

let build_ast_lookup
    (batch_results : (Lang.t * (Fpath.t, G.program) Hashtbl.t) list)
    : (Lang.t, (Fpath.t, G.program) Hashtbl.t) Hashtbl.t =
  let tbl = Hashtbl.create 4 in
  List.iter (fun ((lang : Lang.t),
                  (batch_tbl : (Fpath.t, G.program) Hashtbl.t)) ->
    let merged =
      match Hashtbl.find_opt tbl lang with
      | Some existing -> existing
      | None ->
        let fresh = Hashtbl.create 256 in
        Hashtbl.replace tbl lang fresh;
        fresh
    in
    Hashtbl.iter (Hashtbl.replace merged) batch_tbl)
    batch_results;
  tbl

let ast_table_for_lang
    (ast_lookup : (Lang.t, (Fpath.t, G.program) Hashtbl.t) Hashtbl.t)
    (lang : Lang.t)
    : (Fpath.t, G.program) Hashtbl.t =
  match Hashtbl.find_opt ast_lookup lang with
  | Some tbl -> tbl
  | None -> Hashtbl.create 0

(* Companion files: in subgraphs but not among targets. *)
let parse_companion_files
    (caps : < Cap.fork >)
    ~(ncores : int)
    ~(resolved : (string, G.program) Hashtbl.t)
    ~(target_ast_lookup :
        (Lang.t, (Fpath.t, G.program) Hashtbl.t) Hashtbl.t)
    ~(lang_contexts : lang_context list)
    (rule_subgraphs : rule_subgraph list)
    : (Lang.t * (Fpath.t, G.program) Hashtbl.t) list * E.t list =
  let seen = Hashtbl.create 256 in
  let companion_files : (Lang.t * Fpath.t) list =
    List.concat_map
      (fun (rsg : rule_subgraph) ->
         let lang = rsg.rsg_lang_context.lc_lang in
         let ast_tbl = ast_table_for_lang target_ast_lookup lang in
         List_.filter_map
           (fun (file : Fpath.t) ->
              if Hashtbl.mem ast_tbl file || Hashtbl.mem seen file then
                None
              else begin
                Hashtbl.replace seen file true;
                Some (lang, file)
              end)
           rsg.rsg_files)
      rule_subgraphs
  in
  if List_.null companion_files then ([], [])
  else begin
    Log.info (fun m ->
        m "interfile parse: %d companion files to parse"
          (List.length companion_files));
    let by_lang : (Lang.t, Fpath.t list) Hashtbl.t =
      Hashtbl.create 4
    in
    List.iter (fun ((lang : Lang.t), (file : Fpath.t)) ->
      let existing =
        match Hashtbl.find_opt by_lang lang with
        | Some fs -> fs
        | None -> []
      in
      Hashtbl.replace by_lang lang (file :: existing))
      companion_files;
    let companion_batches : (Lang.t * Fpath.t list) list =
      List.concat_map (fun (lc : lang_context) ->
        let lang = lc.lc_lang in
        match Hashtbl.find_opt by_lang lang with
        | None -> []
        | Some files ->
          chunks parse_batch_size files
          |> List_.map (fun (batch : Fpath.t list) -> (lang, batch)))
        lang_contexts
    in
    let parsed, failed =
      run_parmap caps ~ncores ~on_exn:failed_batch
        (fun ((lang, batch) : Lang.t * Fpath.t list) ->
          let ((_, tbl, _, _) as parsed) =
            parse_file_batch ~resolved lang batch
          in
          Log.info (fun m ->
              m "interfile parse: %s: parsed %d/%d companion files"
                (Lang.to_string lang)
                (Hashtbl.length tbl)
                (List.length batch));
          parsed)
        companion_batches
    in
    let batches = parsed @ failed in
    (* Companion files are not scan targets; the loss is cross-file recall
       through their functions.  Surface it per file rather than only in
       the logs. *)
    (batch_asts batches, List_.map snd (batch_failures batches))
  end

(* Returns rule_states, interfile langs, and the errors of the files the
   analysis lost or left out and of the rules that did not run, as a
   per-target failure reports them. *)
let build_rule_states
    (caps : < Cap.fork ; Cap.time_limit ; Cap.memory_limit >)
    ~(ncores : int)
    ~(max_memory_mb : int)
    ~(timeout : Match_rules.timeout_config option)
    ~(valid_rules : R.rule list)
    ~(targets : Target.t list)
    ~(respect_rule_paths : bool)
    ~(targeting_conf : Find_targets.conf)
    ~(scanning_roots : Scanning_root.directory list)
    ~(xconf : Match_env.xconfig)
    : rule_state list * Xlang.t list * E.t list
      * (Fpath.t -> Tok.location list) =
  let lang_rules = interfile_taint_rules_by_lang valid_rules in
  match lang_rules with
  | [] -> ([], [], [], fun (_ : Fpath.t) -> [])
  | _ ->
  (* the memory limit applies to the graph build only; the rest forks *)
  let limit_caps = caps in
  let caps = (caps :> < Cap.fork >) in
  Log.info (fun m ->
      m "interfile preprocess: %d languages with interfile taint rules"
        (List.length lang_rules));
  let cwd = Fpath.v (Sys.getcwd ()) in
  let target_root_map = build_target_root_map ~cwd targets in
  (* Partial scans point [project_root] at the repo, not the file's parent;
     missing root falls back to cwd. *)
  let project_root_of_target (target : Target.t) : Fpath.t =
    match target with
    | Regular { project_root = Some root; _ } -> Fpath.normalize root
    | Regular _ | Lockfile _ -> cwd
  in
  let targets_by_root : (string, Fpath.t * Target.t list) Hashtbl.t =
    Hashtbl.create 4
  in
  List.iter (fun (target : Target.t) ->
    let root = project_root_of_target target in
    let key = Fpath.to_string root in
    let _, cur =
      match Hashtbl.find_opt targets_by_root key with
      | Some entry -> entry
      | None -> (root, [])
    in
    Hashtbl.replace targets_by_root key (root, target :: cur))
    targets;
  if Hashtbl.length targets_by_root > 1 then
    Log.info (fun m ->
        m "interfile preprocess: targets span %d project roots; \
           building one interfile graph per (lang, root)"
          (Hashtbl.length targets_by_root));
  (* Abs-path keys are globally unique, so merging across roots is safe. *)
  let projidx_asts : (string, G.program) Hashtbl.t = Hashtbl.create 1024 in
  let skipped_tokens_by_file : (string, Tok.location list) Hashtbl.t =
    Hashtbl.create 16
  in
  (* Per language: the context (when the build is usable) and the build's
     per-file failures — files whose functions/edges are missing from the
     graph.  The failures become scan errors so the recall loss is visible. *)
  (* One graph build per language and root, under the scan's process-wide
     memory limit. No time limit: the setup is data processing per file
     plus one capped type fixpoint, and a limit set on this domain would
     not reach the worker domains anyway; [--interfile-timeout] bounds
     each rule's run. *)
  let bounded_build (lang : Lang.t) (project_root : Fpath.t) :
      ((Interfile_graph.interfile_graph * Interfile_graph.resolved_asts
        * Interfile_graph.skipped_tokens * E.t list) option,
       E.t) result =
    match
      Memory_limit.run_with_global_memory_limit
        (limit_caps :> < Cap.memory_limit >)
        ~get_context:(fun () ->
          Printf.sprintf "interfile graph build for %s" (Lang.to_string lang))
        ~mem_limit_mb:max_memory_mb
        (fun () ->
          Interfile_graph.load_interfile_build caps
            ~ncores ~targeting_conf ~includes:[] ~excludes:[] lang project_root)
    with
    | build_opt -> Ok build_opt
    | exception (Memory_limit.ExceededMemoryLimit _ as exn) ->
      Error (E.exn_to_error (Exception.catch exn))
  in
  let per_lang : (lang_context option * E.t list) list =
    timed "project index (graph build)" @@ fun () ->
    Hashtbl.fold (fun _ (project_root, root_targets) acc ->
      List_.map
        (fun ((lang : Lang.t), (rules : R.taint_rule list)) ->
          (* A multi-language rule [L (Js,[Ts])] has a context per
             language, each with the targets of its own language. *)
          let lang_targets =
            List.filter (fun (target : Target.t) ->
              match target with
              | Regular { analyzer; _ } ->
                (match Xlang.to_lang analyzer with
                 | Ok target_lang -> Lang.equal target_lang lang
                 | Error _ -> false)
              | Lockfile _ -> false)
              root_targets
          in
          (* Without a target of the language under the root, the rules of
             the language have no file to report in, and the graph is not
             built. *)
          if List_.null lang_targets then (
            Log.info (fun m ->
                m "interfile preprocess: no %s target under %s; its taint \
                   rules do not run for that root"
                  (Lang.to_string lang) (Fpath.to_string project_root));
            (None, []))
          else
          let build_opt, limit_failures =
            match bounded_build lang project_root with
            | Ok build_opt -> (build_opt, [])
            | Error err ->
                Log.warn (fun m ->
                    m "interfile preprocess: the graph build for %s under \
                       %s hit the scan's memory limit; its taint rules do \
                       not run"
                      (Lang.to_string lang) (Fpath.to_string project_root));
                (* the one error, once per rule that did not run *)
                ( None,
                  List_.map
                    (fun (rule : R.taint_rule) ->
                      { err with E.rule_id = Some (fst rule.R.id) })
                    rules )
          in
          (match build_opt with
           | Some (_, asts, skipped_tokens, _) ->
             Hashtbl.iter (Hashtbl.replace projidx_asts) asts;
             Hashtbl.iter (Hashtbl.replace skipped_tokens_by_file)
               skipped_tokens
           | None -> ());
          (* a warning at the file, as a partial parse is reported *)
          let file_failures : E.t list =
            match build_opt with
            | None -> []
            | Some (_, _, _, failures) -> failures
          in
          (* A file with an index error is absent from the graph because
             of it; it is not reported a second time as absent. *)
          let index_failed : (Fpath.t, unit) Hashtbl.t = Hashtbl.create 16 in
          List.iter (fun (err : E.t) ->
              match err.E.loc with
              | Some { pos; _ } ->
                Hashtbl.replace index_failed (Fpath.normalize pos.Pos.file) ()
              | None -> ())
            file_failures;
          (* targets the interfile analysis leaves out, one warning each *)
          (* One warning per language and root, the files named: a scan
             with many targets the index leaves out is one fact, not one
             error per file. Without a location the files are not listed
             as partially analysed: every other rule ran on them. *)
          let not_covered (targets : Target.t list) (why : string)
              : E.t list =
            match targets with
            | [] -> []
            | _ ->
              let files =
                List_.map
                  (fun (target : Target.t) ->
                    Fpath.to_string (Target.internal_path target))
                  targets
              in
              let shown = List.filteri (fun i _ -> i < 10) files in
              let more = List.length files - List.length shown in
              [ E.mk_error
                  ~msg:
                    (Printf.sprintf
                       "%d %s target%s under %s %s: %s%s; their interfile \
                        taint rules did not run on them"
                       (List.length files) (Lang.to_string lang)
                       (if List.length files = 1 then "" else "s")
                       (Fpath.to_string project_root) why
                       (String.concat ", " shown)
                       (if more > 0 then Printf.sprintf " and %d more" more
                        else ""))
                  Out.SemgrepWarning ]
          in
          let lc_opt, uncovered =
          match build_opt with
          | None when limit_failures <> [] ->
            (* reported per rule *)
            (None, [])
          | None ->
            Log.warn (fun m ->
                m "interfile preprocess: project_index build failed for \
                   %s under %s; its taint rules do not run for that root"
                  (Lang.to_string lang) (Fpath.to_string project_root));
            (None,
             not_covered lang_targets "the interfile graph could not be built")
          | Some (interfile_graph, asts, _, _) ->
            (* covered: every file the index parsed, a file with nothing to
               index (an empty package file) included *)
            let interfile_files = interfile_file_set interfile_graph in
            Hashtbl.iter
              (fun (file : string) _ ->
                Hashtbl.replace interfile_files (Fpath.v file) true)
              asts;
            let matching_targets =
              targets_in_interfile_graph ~lang ~cwd
                ~interfile_files lang_targets
            in
            let matched_paths = Hashtbl.create (List.length matching_targets) in
            List.iter (fun (it : interfile_target) ->
              Hashtbl.replace matched_paths (Fpath.normalize it.abs_path) ())
              matching_targets;
            let unmatched =
              List.filter (fun (target : Target.t) ->
                match target with
                | Lockfile _ -> false
                | Regular { path = { internal_path_to_content; _ }; _ } ->
                  let path, _ = canonical_path ~cwd internal_path_to_content in
                  not (Hashtbl.mem matched_paths path)
                  && not (Hashtbl.mem index_failed path))
                lang_targets
            in
            let uncovered =
              not_covered unmatched "absent from the interfile graph"
            in
            (match matching_targets with
             | [] ->
               Log.warn (fun m ->
                   m "interfile preprocess: no scan targets present in \
                      the interfile graph for %s under %s; its taint \
                      rules do not run for that root"
                     (Lang.to_string lang)
                     (Fpath.to_string project_root));
               (None, uncovered)
             | _ :: _ ->
               if unmatched <> [] then
                 Log.warn (fun m ->
                     m "interfile preprocess: %d scan target(s) absent \
                        from the interfile graph for %s under %s; the \
                        taint rules do not run on them"
                       (List.length unmatched)
                       (Lang.to_string lang)
                       (Fpath.to_string project_root));
               (Some { lc_lang = lang;
                       lc_rules = rules;
                       lc_interfile_graph = interfile_graph;
                       lc_matching_targets = matching_targets },
                uncovered))
          in
          (lc_opt, file_failures @ uncovered @ limit_failures))
        lang_rules
      @ acc)
      targets_by_root []
  in
  let lang_contexts : lang_context list =
    List.filter_map (fun (lc_opt, _) -> lc_opt) per_lang
  in
  let build_errors : E.t list =
    List.concat_map (fun (_, errors) -> errors) per_lang
  in
  let target_batches : (Lang.t * Fpath.t list) list =
    List.concat_map (fun (lc : lang_context) ->
      let files =
        List_.map (fun (target : interfile_target) -> target.abs_path)
          lc.lc_matching_targets
      in
      chunks parse_batch_size files
      |> List_.map (fun (batch : Fpath.t list) -> (lc.lc_lang, batch)))
      lang_contexts
  in
  let parsed_target_batches : parsed_batch list =
    timed "parse targets (dispatch ASTs)" @@ fun () ->
    let parsed, failed =
      run_parmap caps ~ncores ~on_exn:failed_batch
        (fun ((lang, batch) : Lang.t * Fpath.t list) ->
          let ((_, tbl, _, _) as parsed) =
            parse_file_batch ~resolved:projidx_asts lang batch
          in
          Log.info (fun m ->
              m "interfile parse: %s: parsed %d/%d files in batch"
                (Lang.to_string lang)
                (Hashtbl.length tbl)
                (List.length batch));
          parsed)
        target_batches
    in
    parsed @ failed
  in
  List.iter
    (fun ((file : Fpath.t), (locs : Tok.location list)) ->
      Hashtbl.replace skipped_tokens_by_file
        (Fpath.to_string (Fpath.normalize file)) locs)
    (batch_skipped_tokens parsed_target_batches);
  let skipped_tokens_by_target : Tok.location list FpathMap.t =
    FpathMap.fold
      (fun (canon : Fpath.t) ({ path; _ } : path_with_root)
           (acc : Tok.location list FpathMap.t) ->
        match Hashtbl.find_opt skipped_tokens_by_file (Fpath.to_string canon) with
        | None -> acc
        | Some locs ->
            FpathMap.add path
              (List_.map (rebase_loc (fun (_ : Fpath.t) -> Some path)) locs)
              acc)
      target_root_map FpathMap.empty
  in
  let skipped_tokens_of_target (path : Fpath.t) : Tok.location list =
    match FpathMap.find_opt path skipped_tokens_by_target with
    | Some locs -> locs
    | None -> []
  in
  let target_ast_lookup =
    build_ast_lookup (batch_asts parsed_target_batches)
  in
  (* Issue #499 gap B, cross-file half: compute argument-to-parameter
     symbolic stamps over each language's dispatch ASTs — whose
     [id_callee_definition] stamps (projidx) and file-level [id_resolved]
     bindings (naming, same file) connect call sites to defs — and apply
     them to those ASTs. Extraction then finds the sink
     match inside the callee body (seeding the subgraph), and dispatch's
     [is_sink] agrees on the range. Stamps are inert for rules without
     [symbolic_propagation]. *)
  (* Files whose AST carries a [Sym] svalue. *)
  let stamped_files : (Fpath.t, unit) Hashtbl.t = Hashtbl.create 4 in
  (* This loop runs on the coordinator, outside the parmap wrapper that
     contains a failure to its item elsewhere in this function, so a file
     whose walk fails is contained here: it leaves the AST table, with a
     scan error, the way a file whose parse failed does below. *)
  let failed_stamp_files : (Fpath.t * E.t) list ref = ref [] in
  let per_file (file : Fpath.t) (stamp : unit -> unit) : unit =
    try stamp () with
    | exn ->
        failed_stamp_files :=
          (file, file_error ~file (Exception.catch exn)) :: !failed_stamp_files
  in
  (* failures of the walks below that keep the file: reported, not dropped *)
  let stamp_errors : E.t list ref = ref [] in
  List.iter
    (fun (lc : lang_context) ->
      let dispatch_tbl = ast_table_for_lang target_ast_lookup lc.lc_lang in
      let asts =
        Hashtbl.fold (fun _ ast acc -> ast :: acc) dispatch_tbl []
      in
      (* Argument-to-parameter stamps, valid project-wide. Collected over
         every file of the language at once, so a failure here has no file
         to drop: the language loses its stamps and keeps its files. *)
      let param_stamps =
        try Callback_svalue.collect_stamps asts with
        | exn ->
            let exn = Exception.catch exn in
            Log.warn (fun m ->
                m "interfile stamping: %s collecting the %s callback \
                   stamps, none applied"
                  (Exception.to_string exn) (Lang.to_string lc.lc_lang));
            stamp_errors := E.exn_to_error exn :: !stamp_errors;
            []
      in
      Hashtbl.iter
        (fun file ast ->
          per_file file (fun () ->
              if Callback_svalue.apply_stamps param_stamps ast then
                Hashtbl.replace stamped_files file ()))
        dispatch_tbl;
      List.iter
        (fun ((file, _) : Fpath.t * E.t) -> Hashtbl.remove dispatch_tbl file)
        !failed_stamp_files)
    lang_contexts;
  (* A file whose parse failed has no AST, and a failed stamping walk
     removes its file from the table: such a
     file can neither be dispatched nor seed the subgraph, so its findings
     would silently vanish. Surface one scan error per file. *)
  let parse_failures : E.t list =
    let seen = Hashtbl.create 16 in
    !failed_stamp_files
    @ batch_failures parsed_target_batches
    |> List_.filter_map (fun ((file, err) : Fpath.t * E.t) ->
           if Hashtbl.mem seen file then None
           else begin
             Hashtbl.replace seen file ();
             Some err
           end)
  in
  (* (rule, chunk) pairs in one parmap so an expensive-to-match rule
     spreads across domains. *)
  let spec_pairs : (lang_context * R.taint_rule) array =
    Array.of_list
      (List.concat_map (fun (lc : lang_context) ->
         List.map (fun (rule : R.taint_rule) -> (lc, rule)) lc.lc_rules)
         lang_contexts)
  in
  (* A rule's targets are the scan's, less what its paths: excludes: the
     same test the per-target path applies to a rule. *)
  let rule_targets ((lc : lang_context), (rule : R.taint_rule))
      : interfile_target list =
    if respect_rule_paths then
      List.filter
        (fun (t : interfile_target) ->
          Filter_target.rule_applies rule.R.paths t.matched_paths)
        lc.lc_matching_targets
    else lc.lc_matching_targets
  in
  let spec_chunks : interfile_target list list list =
    spec_pairs |> Array.to_list
    |> List_.map (fun (pair : lang_context * R.taint_rule) ->
           chunks spec_extract_batch_size (rule_targets pair))
  in
  (* Compiled once per rule; contents read once per file — both shared
     read-only across every (rule, chunk) item. *)
  let rule_prefilters =
    Array.map (fun ((_lc : lang_context), (rule : R.taint_rule)) ->
        Analyze_rule.regexp_prefilter_of_interfile_taint_rule
          (rule :> R.rule))
      spec_pairs
  in
  let n_targets : int =
    List.fold_left
      (fun acc (lc : lang_context) ->
         acc + List.length lc.lc_matching_targets)
      0 lang_contexts
  in
  let target_contents : (Fpath.t, string) Hashtbl.t =
    Hashtbl.create n_targets
  in
  let target_value_texts : (Fpath.t, string) Hashtbl.t =
    Hashtbl.create n_targets
  in
  if Array.exists Option.is_some rule_prefilters then (
    List.iter (fun (lc : lang_context) ->
        List.iter (fun (target : interfile_target) ->
            if not (Hashtbl.mem target_contents target.abs_path) then
              match UFile.read_file target.abs_path with
              | content -> Hashtbl.replace target_contents target.abs_path content
              | exception _ -> ())
          lc.lc_matching_targets)
      lang_contexts;
    (* The text of a value is a slice of the content of its file. A file
       that is not a target is read through [Range.content_at_range]. *)
    let text_at (file : Fpath.t) (range : Range.t) : string option =
      match Hashtbl.find_opt target_contents file with
      | Some content ->
          if 0 <= range.start && range.start <= range.end_
             && range.end_ < String.length content
          then Some (String.sub content range.start (range.end_ - range.start + 1))
          else None
      | None -> (
          match Range.content_at_range file range with
          | text -> Some text
          | exception (Unix.Unix_error _ | Sys_error _ | Invalid_argument _)
            -> None)
    in
    List.iter (fun (lc : lang_context) ->
        let asts = ast_table_for_lang target_ast_lookup lc.lc_lang in
        List.iter (fun (target : interfile_target) ->
            if not (Hashtbl.mem target_value_texts target.abs_path) then
              match Hashtbl.find_opt asts target.abs_path with
              | None -> Hashtbl.replace target_value_texts target.abs_path ""
              | Some ast -> (
                  match value_texts ~text_at target.abs_path ast with
                  | Some texts ->
                      Hashtbl.replace target_value_texts target.abs_path texts
                  | None ->
                      Log.info (fun m ->
                          m "interfile prefilter: no text for a value of %s, \
                             the file is kept"
                            (Fpath.to_string target.abs_path))))
          lc.lc_matching_targets)
      lang_contexts);
  (* A failed chunk leaves the rule's seeds incomplete for this context;
     dispatching a partial seeding would find an unpredictable subset.
     Treat the rule as failed for the whole context — like a failed
     rule state initialisation: no dispatch. *)
  let spec_outcomes :
      (Function_id.t list
       * Function_id.t list
       * E.t list
       * FpathSet.t
       * (Fpath.t, file_extraction) Hashtbl.t,
       E.t)
      result
      list =
    timed "spec extraction (source/sink matching)" @@ fun () ->
    map_rule_chunks caps ~ncores
      ~on_exn:(fun (i : int) (exn : Exception.t) ->
        let _lc, rule = spec_pairs.(i) in
        let rule_id = fst rule.R.id in
        Log.warn (fun m ->
            m "interfile spec_extract: rule %s failed: %s"
              (Rule_ID.to_string rule_id) (Exception.to_string exn));
        rule_error rule_id exn)
      ~empty:(fun () -> ([], [], [], FpathSet.empty, Hashtbl.create 16))
      ~merge:(fun ((sources : Function_id.t list), (sinks : Function_id.t list),
                   (errors : E.t list), (files : FpathSet.t),
                   (matches :
                     (Fpath.t, file_extraction) Hashtbl.t))
                  (specs : rule_specs) ->
        Hashtbl.iter (Hashtbl.replace matches) specs.rs_spec_matches;
        (List.rev_append specs.rs_sources sources,
         List.rev_append specs.rs_sinks sinks,
         List.rev_append specs.rs_errors errors,
         FpathSet.union specs.rs_target_files files,
         matches))
      (fun (i : int) (chunk : interfile_target list) ->
        let lc, rule = spec_pairs.(i) in
        timed
          (Printf.sprintf "rule %s: spec extraction chunk (%d files)"
             (Rule_ID.to_string (fst rule.R.id)) (List.length chunk))
        @@ fun () ->
        extract_specs_for_rule ~lang:lc.lc_lang ~xconf ~timeout
          ~prefilter:rule_prefilters.(i)
          ~contents:target_contents ~value_texts:target_value_texts
          ~stamped_files
          ~ast_table:(ast_table_for_lang target_ast_lookup lc.lc_lang)
          ~matching_targets:chunk rule)
      spec_chunks
  in
  let spec_failures : E.t list =
    List.filter_map
      (function Ok _ -> None | Error (err : E.t) -> Some err)
      spec_outcomes
  in
  let all_specs : (lang_context * rule_specs) list =
    List.combine (Array.to_list spec_pairs) spec_outcomes
    |> List.filter_map
         (fun (((lc : lang_context), (rule : R.taint_rule)), outcome) ->
           match outcome with
           | Error (_ : E.t) -> None
           | Ok (rs_sources, rs_sinks, rs_errors, rs_target_files,
                 rs_spec_matches) ->
               Some
                 (lc,
                  { rs_rule = rule; rs_sources; rs_sinks; rs_errors;
                    rs_target_files; rs_spec_matches }))
  in
  let spec_file_failures : E.t list =
    List.concat_map
      (fun ((_, specs) : lang_context * rule_specs) -> specs.rs_errors)
      all_specs
  in
  let rule_subgraphs : rule_subgraph list =
    timed "rule subgraphs" @@ fun () ->
    List_.filter_map
      (fun ((lc, specs) : lang_context * rule_specs) ->
         compute_rule_subgraph ~xconf ~lc ~specs)
      all_specs
  in
  let companion_results, companion_failures =
    timed "parse companions" @@ fun () ->
    parse_companion_files caps ~ncores ~resolved:projidx_asts
      ~target_ast_lookup ~lang_contexts rule_subgraphs
  in
  let full_ast_lookup =
    build_ast_lookup
      (List.rev_append companion_results (batch_asts parsed_target_batches))
  in
  (* Publish inferred classes onto [id_instance_type] for FRESH-parsed files
     only: projidx already stamped the ASTs it returned (with project-wide type
     facts), and those are reused verbatim here — re-stamping them is a
     redundant whole-AST walk. Only files absent from [projidx_asts] were
     fresh-parsed and still need it. Once per file (the mapping depends
     only on [(ast, lang)]). *)
  Hashtbl.iter (fun (lang : Lang.t)
                 (tbl : (Fpath.t, G.program) Hashtbl.t) ->
      Hashtbl.iter (fun (file : Fpath.t) (ast : G.program) ->
          let key = Fpath.to_string (Fpath.normalize file) in
          if not (Hashtbl.mem projidx_asts key) then
            try
              Object_initialization.(
                stamp_id_types (detect_object_initialization ast lang) ast)
            with
            | exn ->
                let exn = Exception.catch exn in
                Log.warn (fun m ->
                    m
                      "interfile dispatch: instance-type stamping failed for \
                       %s: %s"
                      (Fpath.to_string file) (Exception.to_string exn));
                stamp_errors := file_error ~file exn :: !stamp_errors)
        tbl)
    full_ast_lookup;
  (* Lower each file's functions to IL and CFG once, for the union of the
     subgraphs of the rules that reach the file, in parallel over files.
     Every rule's state then filters its own functions out of the table
     instead of lowering the file again; the CFGs are not written after
     construction, so the rules share them. *)
  let function_maps :
      (Fpath.t, Match_tainting_mode.fun_info FunctionMap.t) Hashtbl.t =
    timed "IL/CFG lowering" @@ fun () ->
    let rsgs_by_file : (Fpath.t, rule_subgraph list) Hashtbl.t =
      Hashtbl.create 256
    in
    List.iter
      (fun (rsg : rule_subgraph) ->
        List.iter
          (fun (file : Fpath.t) ->
            let file = Fpath.normalize file in
            let rsgs =
              Option.value (Hashtbl.find_opt rsgs_by_file file) ~default:[]
            in
            Hashtbl.replace rsgs_by_file file (rsg :: rsgs))
          rsg.rsg_files)
      rule_subgraphs;
    let lower ((file, rsgs) : Fpath.t * rule_subgraph list) =
      match rsgs with
      | [] -> None
      | rsg :: _ -> (
          let lang = rsg.rsg_lang_context.lc_lang in
          let path_root = path_root_for_file target_root_map file in
          let fid_filter (fid : Function_id.t) : bool =
            let abs_fid = Interfile_graph.absolutify_fid path_root fid in
            List.exists
              (fun (rsg : rule_subgraph) -> FidSet.mem abs_fid rsg.rsg_fid_set)
              rsgs
          in
          match
            Hashtbl.find_opt (ast_table_for_lang full_ast_lookup lang) file
          with
          | Some ast ->
              Some
                ( file,
                  Match_tainting_mode.build_info_map ~lang
                    ~taint_liveness:rsg.rsg_xconf.taint_liveness ~fid_filter
                    ast )
          | None -> None)
    in
    let lowered_batches, (_failed_batches : (Fpath.t * rule_subgraph list) list list) =
      run_parmap caps ~ncores
        ~on_exn:(fun (batch : (Fpath.t * rule_subgraph list) list)
                     (exn : Exception.t) ->
          Log.warn (fun m ->
              m "interfile dispatch: lowering a batch of %d files failed, \
                 their rules lower them themselves: %s"
                (List.length batch) (Exception.to_string exn));
          batch)
        (List_.filter_map lower)
        (chunks parse_batch_size
           (Hashtbl.fold (fun file rsgs acc -> (file, rsgs) :: acc)
              rsgs_by_file []))
    in
    let tbl = Hashtbl.create (Hashtbl.length rsgs_by_file) in
    List.iter
      (List.iter (fun (file, info_map) -> Hashtbl.replace tbl file info_map))
      lowered_batches;
    tbl
  in
  (* A rule whose init failed does not run; a file whose init failed is
     missing from its rule's state. *)
  let (inits : (rule_state * E.t list) list), (init_failures : E.t list) =
    timed "init rule states" @@ fun () ->
    let rule_init_failure (rsg : rule_subgraph) (exn : Exception.t) : E.t =
      let rule_id = fst rsg.rsg_specs.rs_rule.R.id in
      Log.warn (fun m ->
          m "interfile init_rule: rule %s failed: %s"
            (Rule_ID.to_string rule_id) (Exception.to_string exn));
      rule_error rule_id exn
    in
    (* the rule's targets only: a finding in a file its paths: excludes
       is a companion's, and is not reported *)
    let rules : (rule_subgraph * path_with_root FpathMap.t) array =
      rule_subgraphs
      |> List_.map (fun (rsg : rule_subgraph) ->
             ( rsg,
               FpathMap.filter
                 (fun abs _ -> FpathSet.mem abs rsg.rsg_specs.rs_target_files)
                 target_root_map ))
      |> Array.of_list
    in
    let init_outcomes : (file_init_acc, E.t) result list =
      map_rule_chunks caps ~ncores
        ~on_exn:(fun (i : int) (exn : Exception.t) ->
          rule_init_failure (fst rules.(i)) exn)
        ~empty:(fun () -> empty_file_init_acc)
        ~merge:merge_file_init_accs
        (fun (i : int) (chunk : Fpath.t list) ->
          let rsg, target_root_map = rules.(i) in
          timed
            (Printf.sprintf "rule %s: init rule state chunk (%d files)"
               (Rule_ID.to_string (fst rsg.rsg_specs.rs_rule.R.id))
               (List.length chunk))
          @@ fun () ->
          init_files ~timeout
            ~ast_table:(ast_table_for_lang full_ast_lookup
                          rsg.rsg_lang_context.lc_lang)
            ~function_maps ~target_root_map rsg chunk)
        (rules |> Array.to_list
         |> List_.map (fun ((rsg, _) : rule_subgraph * _) ->
                chunks init_batch_size rsg.rsg_files))
    in
    let (assembled : (rule_state * E.t list) list),
        (assembly_failures : E.t list) =
      run_parmap caps ~ncores
        ~on_exn:(fun ((i, _acc) : int * file_init_acc) (exn : Exception.t) ->
          rule_init_failure (fst rules.(i)) exn)
        (fun ((i, acc) : int * file_init_acc) ->
          let rsg, target_root_map = rules.(i) in
          rule_state_of_init ~target_root_map ~scanning_roots rsg acc)
        (init_outcomes
         |> List.mapi (fun (i : int) outcome -> (i, outcome))
         |> List.filter_map
              (fun ((i, outcome) : int * (file_init_acc, E.t) result) ->
                match outcome with
                | Ok acc -> Some (i, acc)
                | Error (_ : E.t) -> None))
    in
    (assembled,
     List.filter_map
       (function Ok _ -> None | Error (err : E.t) -> Some err)
       init_outcomes
     @ assembly_failures)
  in
  let rule_states = List_.map fst inits in
  let init_file_failures = List.concat_map snd inits in
  let langs =
    List.map (fun (lc : lang_context) ->
      Xlang.L (lc.lc_lang, []))
      lang_contexts
  in
  (* One warning per rule whose search stopped at the depth with calls
     beyond it: a longer chain of calls from a source to a sink is not
     followed, and the message prints the flag that raises the depth and
     the form that removes the limit. *)
  let depth_warnings : E.t list =
    List.filter_map
      (fun (rsg : rule_subgraph) ->
        match rsg.rsg_reached_depth_bound with
        | None -> None
        | Some depth ->
            let rule_id = fst rsg.rsg_specs.rs_rule.R.id in
            Some
              (E.mk_error ~rule_id
                 ~msg:
                   (Printf.sprintf
                      "rule %s: the interfile search stopped at depth %d \
                       with calls beyond it, so a longer chain of calls from \
                       a source to a sink is not followed; \
                       --interfile-depth raises the depth, \
                       --interfile-depth=-1 removes the limit"
                      (Rule_ID.to_string rule_id) depth)
                 Out.SemgrepWarning))
      rule_subgraphs
  in
  (* Every error at the path the scan was given, as findings are. *)
  let errors =
    build_errors @ parse_failures @ companion_failures @ !stamp_errors
    @ spec_failures @ spec_file_failures @ init_failures
    @ init_file_failures @ depth_warnings
    |> List_.map (fun (err : E.t) ->
           { err with
             E.loc =
               Option.map (rebase_loc (rebase_file target_root_map)) err.E.loc })
  in
  (rule_states, langs, errors, skipped_tokens_of_target)
