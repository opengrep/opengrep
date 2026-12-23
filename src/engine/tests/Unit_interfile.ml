(* Each case is a dir tests/interfile/<lang>/<case>/ with rule.yaml + annotated sources. *)

open Common
open Fpath_.Operators
module TCM = Test_compare_matches
module RP = Core_result

let interfile_tests_path = "tests/interfile"

let discover_test_cases (root : Fpath.t)
    : (string * string * Fpath.t) list =
  let lang_dirs =
    Sys.readdir !!root |> Array.to_list
    |> List.filter (fun (name : string) ->
           Sys.is_directory (Filename.concat !!root name)
           && not (String.equal name "." || String.equal name ".."))
    |> List_.sort
  in
  List.concat_map
    (fun (lang_dir : string) ->
      let lang_path = Filename.concat !!root lang_dir in
      Sys.readdir lang_path |> Array.to_list
      |> List.filter (fun (name : string) ->
             let case_path = Filename.concat lang_path name in
             Sys.is_directory case_path
             && Sys.file_exists (Filename.concat case_path "rule.yaml"))
      |> List_.sort
      |> List_.map (fun (case_dir : string) ->
             (lang_dir, case_dir, Fpath.v (Filename.concat lang_path case_dir))))
    lang_dirs

let run_test ?(enable_interfile = true) ?(taint_intrafile = true)
    ?(taint_interfile_depth : int option)
    ?(rule_file = "rule.yaml")
    (caps : Core_scan.caps) (test_dir : Fpath.t) () : unit =
  let files = Testutil_files.read test_dir in
  Testutil_git.with_git_repo files (fun (cwd : Fpath.t) ->
      (* [cwd] is the temp dir as given, through the /var symlink on
         macOS: the engine keys the graph by canonical path itself. *)
      let rule_file = Fpath.(cwd / rule_file) in

      let rules =
        match Parse_rule.parse_and_filter_invalid_rules rule_file with
        | Ok (rules, _invalid) -> rules
        | Error e ->
            failwith (spf "failed to parse %s: %s" !!rule_file
                        (Rule_error.show e))
      in
      let xlang = Test_engine.first_xlang_of_rules rules in

      let { Find_targets.selected = found; _ } =
        Find_targets.get_target_fpaths_with_project_roots
          Find_targets.default_conf
          [ Scanning_root.of_fpath cwd ]
      in
      (* The scan's own selection of a rule's targets; the annotations are
         read from those files. *)
      let pl_targets =
        found
        |> List.filter (fun ({ target_fpath; _ } : Target_and_root.t) ->
               Filter_target.filter_target_for_xlang ~extra_exts:[] xlang
                 target_fpath)
      in
      let pl_files =
        pl_targets
        |> List_.map (fun ({ target_fpath; _ } : Target_and_root.t) ->
               target_fpath)
      in
      let targets =
        pl_targets
        |> List_.map
             (fun ({ target_fpath; target_proj_path; _ } : Target_and_root.t) ->
               Target.mk_target ~project_root:cwd ~target_proj_path xlang
                 target_fpath)
      in
      (* Every case must state its intent: without at least one
         annotation, a case that produces no findings passes even when
         the engine is broken. *)
      let annotation_regexp =
        Str.regexp ".*\\b\\(ruleid\\|ok\\|todook\\|todoruleid\\):"
      in
      let has_annotation (file : Fpath.t) =
        UFile.cat file
        |> List.exists (fun line ->
               Str.string_match annotation_regexp line 0)
      in
      if not (List.exists has_annotation pl_files) then
        failwith
          (spf
             "interfile case %s has no ruleid:/ok: annotations; add a \
              positive control or an explicit negative marker"
             !!test_dir);
      let regexp = ".*\\b\\(ruleid\\|todook\\):.*" in
      (* The scanning root is absolute, so the targets and the findings are
         reported absolute; both sides are compared relative to it. *)
      let relative_to_cwd (file : Fpath.t) : Fpath.t =
        match Fpath.rem_prefix cwd file with
        | Some rel -> rel
        | None -> file
      in
      let expected =
        TCM.expected_error_lines_of_files ~regexp pl_files
        |> List_.map (fun ((file : Fpath.t), (line : int)) ->
               (relative_to_cwd file, line))
      in
      let expected_errors_file = Fpath.(cwd / "expected_errors.txt") in
      let expected_errors : (Fpath.t * int) list =
        if Sys.file_exists !!expected_errors_file then
          UFile.cat expected_errors_file
          |> List_.map (fun (line : string) ->
                 match String.rindex_opt line ':' with
                 | Some i ->
                     ( Fpath.v (String.sub line 0 i),
                       int_of_string
                         (String.sub line (i + 1) (String.length line - i - 1))
                     )
                 | None ->
                     failwith
                       (spf "%s: a line is <file>:<line>, got %s"
                          !!expected_errors_file line))
        else []
      in

      let config =
        Core_scan_config.{
          default with
          rule_source = Rule_file rule_file;
          target_source = Targets targets;
          output_format = Text (* NoOutput *);
          taint_intrafile;
          enable_interfile;
          taint_interfile_depth;
          engine_config = Engine_config.default;
        }
      in

      let result =
        match Core_scan.scan caps config with
        | Ok r -> r
        | Error e -> Exception.reraise e
      in

      let actual =
        result.RP.processed_matches
        |> List_.map (fun (pm : RP.processed_match) ->
               let (file, line) = TCM.location_of_pm pm.RP.pm in
               (relative_to_cwd file, line))
      in
      let actual_errors =
        result.RP.errors
        |> List.filter (fun (err : Core_error.t) ->
               match err.Core_error.typ with
               | Semgrep_output_v1_t.PartialParsing _ -> true
               | _ -> false)
        |> List_.map (fun (err : Core_error.t) ->
               let (file, line) = TCM.location_of_core_error err in
               (relative_to_cwd file, line))
      in
      (* The comparison below is one of sets, so a repeated error is checked
         here. *)
      let compare_error ((file1, line1) : Fpath.t * int)
          ((file2, line2) : Fpath.t * int) : int =
        match Fpath.compare file1 file2 with
        | 0 -> Int.compare line1 line2
        | order -> order
      in
      let error_is_repeated =
        not
          (Int.equal 0
             (List.compare_lengths actual_errors
                (List.sort_uniq compare_error actual_errors)))
      in
      (* Reset globals (even on failure) so cases stay isolated. *)
      Fun.protect
        ~finally:(fun () -> Globals.reset ())
        (fun () ->
          if error_is_repeated then
            failwith
              (spf "interfile case %s reports a parse error more than once"
                 !!test_dir);
          TCM.compare_actual_to_expected_for_alcotest
            ~to_location:Fun.id actual expected;
          TCM.compare_actual_to_expected_for_alcotest
            ~to_location:Fun.id actual_errors expected_errors))

(* Cases that need a scan configuration other than the one of the discovered
   fixtures, which run with enable_interfile set and no scan depth: a rule's
   taint_interfile_depth applies, or Limits_semgrep.taint_INTERFILE_DEPTH. *)
let regression_tests (caps : Core_scan.caps) : Testo.t list =
  let root = Fpath.v interfile_tests_path in
  [
    (* Negative depth = unbounded; must still pull dispatch impls in. *)
    Testo.create "regression: negative depth still pulls dispatch impls"
      (run_test ~taint_interfile_depth:(-1) caps
         Fpath.(root / "go" / "dispatch_closure_pulls_impls"));
    (* Interfile OFF but project root set: intrafile cross-function must still resolve (tokens absolutified by project_root). *)
    Testo.create "regression: intrafile cross-function with project root"
      (run_test ~enable_interfile:false caps
         Fpath.(root / "python" / "intrafile_cross_function"));
    (* No config-level taint_intrafile: the rule's own
       [taint_interfile: true] option must imply taint_intrafile in the
       per-rule merge, else the rule is dispatched with the signature
       machinery off and instantiates nothing. *)
    Testo.create "regression: rule-option interfile implies intrafile"
      (run_test ~taint_intrafile:false caps
         Fpath.(root / "python" / "mutual_recursion"));
    (* The same for [interfile: true], the alias of the option. *)
    Testo.create "regression: rule-option interfile alias implies intrafile"
      (run_test ~taint_intrafile:false caps
         Fpath.(root / "python" / "interfile_option_alias"));
    (* The scan's depth applies to a rule without one: four hops need a
       depth of four, and a negative depth is unbounded. *)
    Testo.create "regression: scan depth reaches a four-hop sink"
      (run_test ~taint_interfile_depth:4 ~rule_file:"rule_default.yaml" caps
         Fpath.(root / "python" / "depth_unbounded"));
    Testo.create "regression: negative scan depth is unbounded"
      (run_test ~taint_interfile_depth:(-1) ~rule_file:"rule_default.yaml"
         caps
         Fpath.(root / "python" / "depth_unbounded"));
    (* A depth set by the scan overrides the rule's taint_interfile_depth,
       whether it is lower than the rule's (3 against unbounded, the sink is
       not reached) or higher (unbounded against 3, the sink is reached). *)
    Testo.create "regression: scan depth overrides a deeper rule depth"
      (run_test ~taint_interfile_depth:3 ~rule_file:"rule_unbounded.yaml" caps
         Fpath.(root / "python" / "depth_cutoff"));
    Testo.create "regression: scan depth overrides a shallower rule depth"
      (run_test ~taint_interfile_depth:(-1) ~rule_file:"rule_shallow.yaml"
         caps
         Fpath.(root / "python" / "depth_unbounded"));
  ]

let tests (caps : Core_scan.caps) : Testo.t list =
  let root = Fpath.v interfile_tests_path in
  let cases = discover_test_cases root in
  let by_lang : (string * (string * Fpath.t) list) list =
    cases
    |> List_.map (fun ((lang : string), (case_name : string), (path : Fpath.t)) ->
           (lang, (case_name, path)))
    |> Assoc.group_assoc_bykey_eff
  in
  Testo.categorize_suites "interfile taint"
    (Testo.categorize "regression" (regression_tests caps)
     :: List_.map
       (fun ((lang : string), (cases : (string * Fpath.t) list)) ->
         Testo.categorize lang
           (List_.map
              (fun ((case_name : string), (case_path : Fpath.t)) ->
                Testo.create case_name (run_test caps case_path))
              cases))
       by_lang)
