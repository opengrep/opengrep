open Common
module J = JSON
module G = AST_generic

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* There was no 'pysemgrep show' subcommand. Dumps were run via
 * 'semgrep scan --dump-ast ...' but it is better to have a separate
 * subcommand. Note that the legacy 'semgrep scan --dump-xxx' are
 * redirected to this file after having built a compatible Show_CLI.conf
 *
 * LATER: get rid of Core_CLI.dump_pattern and Core_CLI.dump_ast functions
 *
 * Note that we're using CapConsole.out() here, to print on stdout (Logs.app()
 * is printing on stderr, but for a show command it's probably better to
 * print on stdout).
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)
(* we need the network for the 'semgrep show identity/deployment', and
   fork for the projidx build behind 'show interfile-graph' *)
type caps = < Cap.stdout ; Cap.network ; Cap.tmp ; Cap.fork >

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* copy paste of Core_CLI.json_of_v *)
let json_of_v (v : OCaml.v) =
  let rec aux v =
    match v with
    | OCaml.VUnit -> J.String "()"
    | OCaml.VBool v1 -> if v1 then J.String "true" else J.String "false"
    | OCaml.VFloat v1 -> J.Float v1 (* ppf "%f" v1 *)
    | OCaml.VChar v1 -> J.String (spf "'%c'" v1)
    | OCaml.VString v1 -> J.String v1
    | OCaml.VInt i -> J.Int (Int64.to_int i)
    | OCaml.VTuple xs -> J.Array (List_.map aux xs)
    | OCaml.VDict xs -> J.Object (List_.map (fun (k, v) -> (k, aux v)) xs)
    | OCaml.VSum (s, xs) -> (
        match xs with
        | [] -> J.String (spf "%s" s)
        | [ one_element ] -> J.Object [ (s, aux one_element) ]
        | _ :: _ :: _ -> J.Object [ (s, J.Array (List_.map aux xs)) ])
    | OCaml.VVar (s, i64) -> J.String (spf "%s_%Ld" s i64)
    | OCaml.VArrow _ -> failwith "Arrow TODO"
    | OCaml.VNone -> J.Null
    | OCaml.VSome v -> J.Object [ ("some", aux v) ]
    | OCaml.VRef v -> J.Object [ ("ref@", aux v) ]
    | OCaml.VList xs -> J.Array (List_.map aux xs)
    | OCaml.VTODO _ -> J.String "VTODO"
  in
  aux v

(* mostly a copy paste of Core_CLI.dump_v_to_format *)
let dump_any_to_format ~json ~html (any : AST_generic.any) =
  let (v : OCaml.v) = Meta_AST.vof_any any in
  match json, html with
  | true, false ->
      J.string_of_json (json_of_v v)
  | false, false ->
      OCaml.string_of_v v
  | _, true ->
      Show_html.generate_html v

(*****************************************************************************)
(* Main logic *)
(*****************************************************************************)

(* Writes [graph] and [structure] in [format] to [output], or to the standard
   output; the csv format writes nodes.csv and edges.csv to the directory
   [output]. *)
let write_graph_export (caps : < Cap.stdout ; .. >) (format : Graph_export.format)
    (output : Fpath.t option) ~(path : Fpath.t -> Fpath.t)
    ~(structure : Graph_export.structure) (graph : Call_graph.G.t) : unit =
  let fail : 'a. string -> 'a =
   fun (msg : string) -> Error.abort (spf "cannot write the graph: %s" msg)
  in
  (* The text goes to a new file in the directory of [file], which
     [publish] renames over [file]: the rename replaces the entry [file], so
     a symbolic link or a hard link there never redirects the write to
     another file. *)
  let stage (file : Fpath.t) (text : string) : string =
    if UFile.is_dir ~follow_symlinks:false file then
      fail (spf "%s is a directory" (Fpath.to_string file));
    if not (UFile.is_dir ~follow_symlinks:true (Fpath.parent file)) then
      fail
        (spf "the directory of %s does not exist" (Fpath.to_string file));
    (* without its trailing slash, through which [lstat] follows a link *)
    if
      not
        (UFile.is_dir ~follow_symlinks:false
           (Fpath.rem_empty_seg (Fpath.parent file)))
    then
      fail
        (spf
           "the directory of %s is a symbolic link; give the directory it \
            points to"
           (Fpath.to_string file));
    (* A new file, created exclusively with the mode 0666 that the umask
       restricts, as any new file; a name taken is tried again. *)
    let random = Random.State.make_self_init () in
    let rec create (attempts : int) : string * Unix.file_descr =
      let temp =
        Filename.concat
          (Fpath.to_string (Fpath.parent file))
          (spf ".opengrep-graph-%d-%08x.tmp" (Unix.getpid ())
             (Random.State.bits random))
      in
      match
        Unix.openfile temp
          [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ]
          0o666
      with
      | descr -> (temp, descr)
      | exception Unix.Unix_error (Unix.EEXIST, (_ : string), (_ : string))
        when attempts > 1 ->
          create (attempts - 1)
    in
    try
      let temp, descr = create 100 in
      let channel = Unix.out_channel_of_descr descr in
      Fun.protect
        ~finally:(fun () -> close_out channel)
        (fun () -> output_string channel text);
      temp
    with
    | Sys_error (msg : string) -> fail msg
    | Unix.Unix_error ((err : Unix.error), (_ : string), (arg : string)) ->
        fail (spf "%s: %s" arg (Unix.error_message err))
  in
  let discard (temp : string) : unit =
    try Sys.remove temp with
    | Sys_error (_ : string) -> ()
  in
  (* [temp] replaces [file], or is removed *)
  let publish (temp : string) (file : Fpath.t) : unit =
    try Sys.rename temp (Fpath.to_string file) with
    | Sys_error (msg : string) ->
        discard temp;
        fail msg
  in
  match (Graph_export.export format ~path ~structure graph, output) with
  | Document text, None -> CapConsole.print_no_nl caps#stdout text
  | Document text, Some file -> publish (stage file text) file
  | Tables { nodes; edges }, Some dir
    when UFile.is_dir ~follow_symlinks:false (Fpath.rem_empty_seg dir) ->
      (* both tables are staged before either replaces its file, so a failed
         staging leaves the previous pair; a failed step removes the staged
         files that it leaves unpublished *)
      let nodes_file = Fpath.(dir / "nodes.csv") in
      let edges_file = Fpath.(dir / "edges.csv") in
      let discarding : type a. string -> (unit -> a) -> a =
       fun (temp : string) (step : unit -> a) ->
        try step () with
        | Error.Semgrep_error _ as exn ->
            discard temp;
            raise exn
      in
      let nodes_temp = stage nodes_file nodes in
      let edges_temp =
        discarding nodes_temp (fun () -> stage edges_file edges)
      in
      discarding edges_temp (fun () -> publish nodes_temp nodes_file);
      publish edges_temp edges_file
  | Tables _, (Some _ | None) ->
      Error.abort
        "the csv format writes nodes.csv and edges.csv: give an existing \
         directory, not a symbolic link, with --output"

let output_without_format () : 'a =
  Error.abort
    (spf "--output writes an exported graph: add --format with one of %s"
       (String.concat ", " (List.map fst Graph_export.formats)))

(* The path of [file] relative to [root], or [file] outside [root]. *)
let relative_to (root : Fpath.t) (file : Fpath.t) : Fpath.t =
  Option.value (Fpath.rem_prefix root file) ~default:file

let run_conf (caps : < caps ; .. >) (conf : Show_CLI.conf) : Exit_code.t =
  CLI_common.setup_logging ~force_color:false ~pp_message:None
    conf.common;
  Logs.debug (fun m -> m "conf = %s" (Show_CLI.show_conf conf));
  let print = CapConsole.print caps#stdout in
  match conf.show_kind with
  | Version ->
      print Version.version;
      (* TODO? opportunity to perform version-check? *)
      Exit_code.ok ~__LOC__
  | SupportedLanguages ->
      print (spf "supported languages are: %s" Xlang.supported_xlangs);
      Exit_code.ok ~__LOC__ (* dumpers *)
  (* TODO? error management? improve error message for parse errors?
   * or let CLI.safe_run do the right thing?
   *)
  | DumpPattern (str, lang) -> (
      (* mostly a copy paste of Core_CLI.dump_pattern *)
      (* TODO: maybe enable the "semgrep.parsing" src here *)
      match Parse_pattern.parse_pattern lang str with
      | Ok any ->
          let s = dump_any_to_format ~json:conf.json ~html:conf.html any in
          print s;
          Exit_code.ok ~__LOC__
      | Error s ->
          Logs.app (fun m -> m "Parse error: %s" s);
          Exit_code.invalid_pattern ~__LOC__)
  | DumpCST (file, lang) ->
      Test_parsing.dump_tree_sitter_cst lang file;
      Exit_code.ok ~__LOC__
  | DumpAST (file, lang) -> (
      (* mostly a copy paste of Core_CLI.dump_ast *)
      let Parsing_result2.
            {
              ast;
              errors;
              tolerated_errors;
              skipped_tokens;
              inserted_tokens;
              stat = _;
            } =
        (* alt: call Parse_target.just_parse_with_lang()
         * but usually we also want the naming/typing info.
         * we could add a flag --naming, but simpler to just call
         * parse_and_resolve_name by default
         * LATER? could also have a --pro where we use the advanced
         * naming/typing of Deep_scan by analyzing the files around too?
         *)
        Parse_target.parse_and_resolve_name lang file
      in
      (* 80 columns is too little *)
      UFormat.set_margin 120;
      let s = dump_any_to_format ~json:conf.json ~html:conf.html (AST_generic.Pr ast) in
      print s;
      match (errors @ tolerated_errors, skipped_tokens @ inserted_tokens) with
      | [], [] -> Exit_code.ok ~__LOC__
      | _, _ ->
          Logs.err (fun m ->
              m "errors=%s\ntolerated errors=%s\nskipped=%s\ninserted=%s"
                (Parsing_result2.format_errors errors)
                (Parsing_result2.format_errors tolerated_errors)
                (skipped_tokens
                |> List_.map Tok.show_location
                |> String.concat ", ")
                (inserted_tokens
                |> List_.map Tok.show_location
                |> String.concat ", "));
          Exit_code.invalid_code ~__LOC__)
  | DumpIL (file, lang) ->
      let parse = Parse_target.parse_and_resolve_name lang file in
      let ast = parse.Parsing_result2.ast in
      let xs = AST_to_IL.stmt lang (AST_generic.stmt1 ast) in
      print "=== Toplevel ===";
      (match xs with
      | [] -> print "(none)"
      | _ -> xs |> List.iter (fun stmt -> print (IL.show_stmt stmt)));
        let report_func_def_with_name ent_opt fdef =
            let name =
            match ent_opt with
            | None -> "<lambda>"
            | Some { G.name = EN n; _ } -> G.show_name n
            | Some _ -> "<entity>"
            in
            print (spf "\n=== Function ===\nName: %s" name);
            let s =
            AST_generic.show_any
                (G.S (AST_generic_helpers.funcbody_to_stmt fdef.G.fbody))
            in
            print s;
            print "==>";

            (* Creating a CFG and throwing it away here so the implicit return
            * analysis pass may be run in order to mark implicit return nodes.
            *)
            let _ = CFG_build.cfg_of_gfdef lang fdef in

            (* This round, the IL stmts will show return nodes when
            * they were implicit before.
            *)
            let IL.{ fbody = xs; _ } = AST_to_IL.function_definition lang fdef in
            let s = IL.show_any (IL.Ss xs) in
            print s
        in
        Visit_function_defs.visit report_func_def_with_name ast;
      Exit_code.ok ~__LOC__
  | DumpILPP (file, lang) ->
      let parse = Parse_target.parse_and_resolve_name lang file in
      let ast = parse.Parsing_result2.ast in
      let xs = AST_to_IL.stmt lang (AST_generic.stmt1 ast) in
      print "// === Toplevel ===";
      (match xs with
      | [] -> print "// (none)"
      | _ -> print (IL_pp.pp_stmts xs));
      let report_func_def_with_name ent_opt fdef =
        let name =
          match ent_opt with
          | None -> "<lambda>"
          | Some { G.name = EN n; _ } -> (
              match n with
              | G.Id ((s, _), _) -> s
              | G.IdQualified { name_last = ((s, _), _); _ } -> s)
          | Some _ -> "<entity>"
        in
        (* Creating a CFG and throwing it away here so the implicit return
         * analysis pass may be run in order to mark implicit return nodes.
         *)
        let _ = CFG_build.cfg_of_gfdef lang fdef in
        let il_fdef = AST_to_IL.function_definition lang fdef in
        print "";
        print (IL_pp.pp_function_definition ~name il_fdef)
      in
      Visit_function_defs.visit report_func_def_with_name ast;
      Exit_code.ok ~__LOC__
  | DumpConfig config_str ->
      let in_docker = !Semgrep_envvars.v.in_docker in
      let config = Rules_config.parse_config_string ~in_docker config_str in
      let rules_and_errors, errors =
        Rule_fetching.rules_from_dashdash_config
          ~rewrite_rule_ids:true (* command-line default *)
          (caps :> < Cap.network ; Cap.tmp >)
          config
      in

      if errors <> [] then
        raise
          (Error.Semgrep_error
             ( Common.spf "invalid configuration string found: %s" config_str,
               Some (Exit_code.missing_config ~__LOC__) ));

      rules_and_errors
      |> List.iter (fun x -> print (Rule_fetching.show_rules_and_origin x));
      Exit_code.ok ~__LOC__
  | DumpRule file ->
      Core_actions.dump_rule file;
      Exit_code.ok ~__LOC__
  | DumpRuleV2 file ->
      (* TODO: use validation ocaml code to enforce the
       * CHECK: in rule_schema_v2.atd.
       * For example, check that at least one and only one field is set in formula.
       * Reclaim some of the jsonschema power. Maybe define combinators to express
       * that in rule_schema_v2_adapter.ml?
       *)
      let rules = Parse_rules_with_atd.parse_rules_v2 file in
      print (Rule_schema_v2_t.show_rules rules);
      Exit_code.ok ~__LOC__
  | DumpPatternsOfRule file ->
      Core_CLI.dump_patterns_of_rule file;
      Exit_code.ok ~__LOC__
  | DumpIntrafileGraph (file, lang, dump) ->
      let ast = Parse_target.parse_and_resolve_name_warn_if_partial lang file in
      let graph = Graph_from_AST.build_call_graph ~lang ast in
      (match dump with
       | { includes = _ :: _; _ } | { excludes = _ :: _; _ } ->
         Error.abort
           "--include and --exclude select the files of a project: give them \
            to dump-interfile-graph"
       | { format = None; output = None; _ } ->
         write_graph_export caps Graph_export.Dot None ~path:Fun.id
           ~structure:Graph_export.no_structure graph
       | { format = None; output = Some _; _ } -> output_without_format ()
       | { format = Some format; output; _ } ->
         write_graph_export caps format output ~path:Fun.id
           ~structure:Graph_export.no_structure graph);
      Exit_code.ok ~__LOC__
  | DumpInterfileGraph (project_root, lang, dump) ->
      (* Standalone [opengrep show] doesn't carry the user's scan
         [Find_targets.conf]; use projidx's standalone default. *)
      let targeting_conf =
        Opengrep_project_index.Discover.projidx_default_targeting_conf
      in
      let ncores = Domainslib_.default_num_domains () in
      if not (UFile.is_dir ~follow_symlinks:true project_root) then
        Error.abort
          (spf "the project root %s is not a directory"
             (Fpath.to_string project_root));
      let { Show_CLI.includes; excludes; _ } = dump in
      (* an --include or --exclude selects files of the project: it is a
         path under the project root *)
      let root_abs =
        Fpath.normalize
          (Opengrep_project_index.Project_index.project_root_abs_of
             project_root)
      in
      (* the root and a selection with their symbolic links resolved, so
         that a link under the root to a directory outside it is refused *)
      let root_real = Fpath.v (Unix.realpath (Fpath.to_string root_abs)) in
      List.iter
        (fun (selection : string) ->
          let under_root =
            match Fpath.of_string selection with
            | Ok (path : Fpath.t) ->
                let selected = Fpath.normalize (Fpath.append root_abs path) in
                Fpath.is_prefix root_abs selected
                && ((not (Sys.file_exists (Fpath.to_string selected)))
                   || Fpath.is_prefix root_real
                        (Fpath.v (Unix.realpath (Fpath.to_string selected))))
            | Error _ -> false
          in
          if not under_root then
            Error.abort
              (spf
                 "--include and --exclude take a path under the project root \
                  %s: %s is not"
                 (Fpath.to_string project_root) selection))
        (includes @ excludes);
      (match dump with
       | { format = Some format; output; _ } ->
         let graph, structure, failures =
           Interfile_graph.load_interfile_structure (caps :> < Cap.fork >)
             ~ncores ~targeting_conf ~includes ~excludes lang project_root
         in
         List.iter
           (fun (failure : Core_error.t) ->
             Logs.warn (fun m ->
                 m "the graph is missing a file: %s"
                   (Core_error.string_of_error failure)))
           failures;
         let root =
           Opengrep_project_index.Project_index.project_root_abs_of project_root
         in
         write_graph_export caps format output ~path:(relative_to root)
           ~structure graph
       | { format = None; output = Some _; _ } -> output_without_format ()
       | { format = None; output = None; _ } ->
      match
         Interfile_graph.load_interfile_graph (caps :> < Cap.fork >)
           ~ncores ~targeting_conf ~includes ~excludes lang project_root
       with
       | None ->
         Error.abort
           (spf "failed to build interfile graph for %s in %s"
              (Lang.to_string lang) (Fpath.to_string project_root))
       | Some g ->
         print (spf "Interfile graph: %d vertices, %d edges"
           (Call_graph.G.nb_vertex g) (Call_graph.G.nb_edges g));
         print "Vertices:";
         Call_graph.G.iter_vertex (fun v ->
           print (spf "  %s" (Function_id.show_debug v))
         ) g;
         print "Edges (callee <- caller @ call_site, kind):";
         Call_graph.G.iter_edges_e (fun edge ->
           let src = Call_graph.G.E.src edge in
           let dst = Call_graph.G.E.dst edge in
           let label = Call_graph.G.E.label edge in
           let kind = match label.Call_graph.kind with
             | Call_graph.Call -> "Call"
             | Call_graph.Dispatch -> "Dispatch"
           in
           print (spf "  %s <- %s @ %s  [%s]"
             (Function_id.show_debug src)
             (Function_id.show_debug dst)
             (Call_graph.string_of_call_site label.Call_graph.call_site) kind)
         ) g);
      Exit_code.ok ~__LOC__
  | DumpTaintSignatures (rule_file, target_file) ->
      let lang = Lang.lang_of_filename_exn target_file in
      let rules =
        match Parse_rule.parse rule_file with
        | Ok rules -> rules
        | Error e ->
            Error.abort
              (Common.spf "Failed to parse rule file %s: %s"
                 (Fpath.to_string rule_file)
                 (Rule_error.string_of_error e))
      in
      let has_disabled_intrafile (r: Rule.t) =
        match r.Rule.options with
        | Some {taint_intrafile = false; _} -> true
        | _ -> false
      in
      let applicable_rules, non_applicable_rules =
        rules
        |> List.partition (fun r ->
               match r.Rule.target_analyzer with
               | Xlang.L (x, xs) when not (has_disabled_intrafile r) ->
                 List.mem lang (x :: xs)
               | _ -> false)
      in
      let _search_rules, taint_rules, _extract_rules, _join_rules =
        Rule.partition_rules applicable_rules
      in
      let num_non_applicable = List.length non_applicable_rules in
      if num_non_applicable > 0 then
        print
          (spf
             "%d rule(s) were not applicable (check target_analyzer field \
              and taint_intrafile rule option)"
             num_non_applicable);
      (match taint_rules with
      | [] ->
          print "No applicable taint rules found";
          Exit_code.ok ~__LOC__
      | _ ->
        List.iter
          (fun rule ->
            (* This loop calls [check_rule] directly, bypassing the
             * [reset_intern] in [check_rules]: clear the guard-atom intern
             * table per rule so canonical atoms never leak across rules. *)
            Effect_guard.reset_intern ();
            let xconf = Match_env.default_xconfig in
            let xconf = { xconf with config = { xconf.config with taint_intrafile = true; effect_guards = true } } in
            let xconf = Match_env.adjust_xconfig_with_rule_options xconf rule.Rule.options in
            let tbl = Formula_cache.mk_specialized_formula_cache [] in
            let xlang = Xlang.L (lang, []) in
            let parser xlang file =
              let { Parsing_result2.ast; skipped_tokens; _ } =
                Parse_target.parse_and_resolve_name xlang file
              in
              (ast, skipped_tokens)
            in
            let xtarget =
              Xtarget.resolve parser (Target.mk_regular ~target_proj_path:Not_in_project xlang Product.all
                   (File target_file))
            in
            let _report, signature_db_opt =
              Match_tainting_mode.check_rule tbl rule Fun.id xconf xtarget
            in
            begin match signature_db_opt with
            | None ->
                print (spf "Could not obtain taint signatures for rule %s:\n"
                         (Rule_ID.to_string (fst rule.Rule.id)));
            | Some signature_db ->
                print (spf "Taint signatures for rule %s:\n"
                         (Rule_ID.to_string (fst rule.Rule.id)));
                print (Shape_and_sig.show_signature_database signature_db)
            end)
          taint_rules;
        Exit_code.ok ~__LOC__)

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)
let main (caps : < caps ; .. >) (argv : string array) : Exit_code.t =
  let conf = Show_CLI.parse_argv argv in
  run_conf caps conf
