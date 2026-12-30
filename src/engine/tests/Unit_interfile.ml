(* Each case is a dir tests/interfile/<lang>/<case>/ with rule.yaml + annotated sources. *)

open Common
open Fpath_.Operators
module TCM = Test_compare_matches
module RP = Core_result
module PI = Opengrep_project_index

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
    ?(extra_exts : Lang.extra_exts = [])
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
          { Find_targets.default_conf with lang_extra_exts = extra_exts }
          [ Scanning_root.of_fpath cwd ]
      in
      (* The scan's own selection of a rule's targets; the annotations are
         read from those files. *)
      let pl_targets =
        found
        |> List.filter (fun ({ target_fpath; _ } : Target_and_root.t) ->
               Filter_target.filter_target_for_xlang ~extra_exts xlang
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
          targeting_conf =
            { default.targeting_conf with lang_extra_exts = extra_exts };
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

(* The module that a specifier in [current_file] refers to, given synthetic
   project files [files] and path mappings [paths]. The files exist only in
   the map, so their paths may hold a ':'. *)
let module_of_specifier_for ~(cfg : PI.Index_lang_rules.t)
    ~(extra_exts : string list) ~(paths : (string * string list) list)
    ~(current_file : Fpath.t) (files : Fpath.t list) (specifier : string) :
    Names.Module_qn.t option =
  let resolution =
    PI.Module_paths.specifier_resolution_of_files ~cfg ~extra_exts
      ~project_root:(Fpath.v "/project") ~paths files
  in
  PI.Module_paths.module_name_string ~cfg ~resolution ~current_file
    ~current_module_path:Names.Module_qn.empty
    ~own_module_names:SMap.empty ~is_init_file:false
    (AST_generic.FileName (specifier, Tok.unsafe_fake_tok specifier))

let typescript_module_of_specifier (files : Fpath.t list) (specifier : string)
    : Names.Module_qn.t option =
  module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
    ~extra_exts:[] ~paths:[ ("*", [ "/project/src/*" ]) ]
    ~current_file:(Fpath.v "/project/src/main.ts")
    files specifier

let lua_module_of_specifier (files : Fpath.t list) (specifier : string)
    : Names.Module_qn.t option =
  module_of_specifier_for ~cfg:PI.Index_lang_rules.lua
    ~extra_exts:[] ~paths:[ ("*", [ "/project/*" ]) ]
    ~current_file:(Fpath.v "/project/main.lua")
    files specifier

let dart_module_of_specifier (files : Fpath.t list) (specifier : string)
    : Names.Module_qn.t option =
  module_of_specifier_for ~cfg:PI.Index_lang_rules.dart ~extra_exts:[]
    ~paths:[ ("package:app/*", [ "/project/lib/*" ]) ]
    ~current_file:(Fpath.v "/project/lib/main.dart")
    files specifier

let specifier_tests : Testo.t list =
  [
    Testo.create "typescript: a node: specifier refers to no project file"
      (fun () ->
        Alcotest.(check bool)
          "node:child_process resolves to a project file" false
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/node:child_process.ts" ]
                "node:child_process")));
    Testo.create "typescript: a bare specifier refers to the file of its path"
      (fun () ->
        Alcotest.(check bool)
          "child_process resolves to a project file" true
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/child_process.ts" ]
                "child_process")));
    Testo.create
      "typescript: a specifier without extension resolves to .mjs and prefers \
       .ts"
      (fun () ->
        Alcotest.(check bool)
          "./foo resolves to foo.mjs" true
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.mjs" ]
                "./foo"));
        Alcotest.(check bool)
          "./foo resolves to foo.mts" true
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.mts" ]
                "./foo"));
        Alcotest.(check bool)
          "./foo resolves to foo.cjs" true
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.cjs" ]
                "./foo")));
    Testo.create "typescript: a URL specifier refers to no project file"
      (fun () ->
        Alcotest.(check bool)
          "https://esm.sh/x resolves to a project file" false
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/https:/esm.sh/x.ts" ]
                "https://esm.sh/x")));
    Testo.create "typescript: a .mjs specifier refers to no .ts file"
      (fun () ->
        Alcotest.(check bool)
          "./foo.mjs resolves to foo.ts" false
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.ts" ]
                "./foo.mjs")));
    Testo.create "typescript: a .mjs specifier refers to the .mts file"
      (fun () ->
        Alcotest.(check bool)
          "./foo.mjs resolves to foo.mts" true
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.mts" ]
                "./foo.mjs")));
    Testo.create "typescript: an absolute specifier refers to the file of its path"
      (fun () ->
        Alcotest.(check bool)
          "/project/src/util resolves to a project file" true
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/util.ts" ]
                "/project/src/util")));
    Testo.create
      "typescript: a single-segment absolute specifier does not resolve \
       relative to the importer"
      (fun () ->
        Alcotest.(check bool)
          "/foo does not resolve to /project/src/foo.ts" false
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.ts" ]
                "/foo"));
        Alcotest.(check bool)
          "/foo resolves to /foo.ts" true
          (Option.is_some
             (typescript_module_of_specifier [ Fpath.v "/foo.ts" ] "/foo")));
    Testo.create
      "typescript: an explicit .ts or .mts specifier refers to no .js or .mjs \
       file"
      (fun () ->
        Alcotest.(check bool)
          "./foo.ts resolves to foo.js" false
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.js" ]
                "./foo.ts"));
        Alcotest.(check bool)
          "./foo.mts resolves to foo.mjs" false
          (Option.is_some
             (typescript_module_of_specifier
                [ Fpath.v "/project/src/foo.mjs" ]
                "./foo.mts")));
    Testo.create "typescript: paths wildcard with prefix and suffix resolves"
      (fun () ->
        Alcotest.(check bool)
          "@app/util resolves to /project/src/mod-util.ts" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[] ~paths:[ ("@app/*", [ "/project/src/mod-*.ts" ]) ]
                ~current_file:(Fpath.v "/project/src/main.ts")
                [ Fpath.v "/project/src/mod-util.ts" ]
                "@app/util")));
    Testo.create
      "typescript: paths aliases with scheme, leading slash, or boundary \
       slash resolve"
      (fun () ->
        Alcotest.(check bool)
          "app:util resolves via app:* path entry" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[] ~paths:[ ("app:*", [ "/project/src/lib/*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.ts")
                [ Fpath.v "/project/src/lib/util.ts" ]
                "app:util"));
        Alcotest.(check bool)
          "/@/utils/a resolves via /@/* path entry" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[] ~paths:[ ("/@/*", [ "/project/src/*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.ts")
                [ Fpath.v "/project/src/utils/a.ts" ]
                "/@/utils/a"));
        Alcotest.(check bool)
          "@app/foo resolves via @app* -> /project/src/app*" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[] ~paths:[ ("@app*", [ "/project/src/app*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.ts")
                [ Fpath.v "/project/src/app/foo.ts" ]
                "@app/foo")));
    Testo.create "lua: dotted module specifier resolves under project root"
      (fun () ->
        Alcotest.(check bool)
          "a.b resolves to /project/a/b.lua" true
          (Option.is_some
             (lua_module_of_specifier
                [ Fpath.v "/project/a/b.lua" ]
                "a.b")));
    Testo.create "lua: mixed dot and slash specifier resolves under project root"
      (fun () ->
        Alcotest.(check bool)
          "a.b/c resolves to /project/a/b/c.lua" true
          (Option.is_some
             (lua_module_of_specifier
                [ Fpath.v "/project/a/b/c.lua" ]
                "a.b/c")));
    Testo.create "lua: colon in specifier stays under project root"
      (fun () ->
        Alcotest.(check bool)
          "a:b does not resolve to /project/b.lua" false
          (Option.is_some
             (lua_module_of_specifier
                [ Fpath.v "/project/b.lua" ]
                "a:b")));
    Testo.create
      "lua: relative ./ and ../ specifiers resolve from the importer directory"
      (fun () ->
        let resolve (files : Fpath.t list) (specifier : string) : bool =
          Option.is_some
            (module_of_specifier_for ~cfg:PI.Index_lang_rules.lua
               ~extra_exts:[] ~paths:[ ("*", [ "/project/*" ]) ]
               ~current_file:(Fpath.v "/project/sub/main.lua")
               files specifier)
        in
        Alcotest.(check bool)
          "./foo resolves to /project/sub/foo.lua" true
          (resolve [ Fpath.v "/project/sub/foo.lua" ] "./foo");
        Alcotest.(check bool)
          "./foo does not resolve to /foo.lua" false
          (resolve [ Fpath.v "/foo.lua" ] "./foo");
        Alcotest.(check bool)
          "../foo resolves to /project/foo.lua" true
          (resolve [ Fpath.v "/project/foo.lua" ] "../foo");
        Alcotest.(check bool)
          "../foo does not resolve to /foo.lua" false
          (resolve [ Fpath.v "/foo.lua" ] "../foo");
        Alcotest.(check bool)
          "./lib.util resolves to /project/sub/lib/util.lua" true
          (resolve [ Fpath.v "/project/sub/lib/util.lua" ] "./lib.util");
        Alcotest.(check bool)
          "../lib.util resolves to /project/lib/util.lua" true
          (resolve [ Fpath.v "/project/lib/util.lua" ] "../lib.util"));
    Testo.create "dart: dart: SDK scheme refers to no project file"
      (fun () ->
        Alcotest.(check bool)
          "dart:io resolves to a project file" false
          (Option.is_some
             (dart_module_of_specifier
                [ Fpath.v "/project/lib/dart:io.dart" ]
                "dart:io")));
    Testo.create "dart: package: URI resolves through package map"
      (fun () ->
        Alcotest.(check bool)
          "package:app/util.dart resolves to /project/lib/util.dart" true
          (Option.is_some
             (dart_module_of_specifier
                [ Fpath.v "/project/lib/util.dart" ]
                "package:app/util.dart")));
    Testo.create "dart: relative path with colon after slash stays relative"
      (fun () ->
        Alcotest.(check bool)
          "dir/a:b.dart resolves to /project/lib/dir/a:b.dart" true
          (Option.is_some
             (dart_module_of_specifier
                [ Fpath.v "/project/lib/dir/a:b.dart" ]
                "dir/a:b.dart")));
    Testo.create
      "javascript: an added extension resolves an extension-less import"
      (fun () ->
        Alcotest.(check bool)
          "./util resolves to /project/src/util.es6 with js:.es6" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[ ".es6" ]
                ~paths:[ ("*", [ "/project/src/*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.js")
                [ Fpath.v "/project/src/util.es6" ]
                "./util")));
    Testo.create "javascript: an import that refers to an added extension resolves"
      (fun () ->
        Alcotest.(check bool)
          "./util.es6 resolves to /project/src/util.es6" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[ ".es6" ]
                ~paths:[ ("*", [ "/project/src/*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.js")
                [ Fpath.v "/project/src/util.es6" ]
                "./util.es6")));
    Testo.create "lua: an added extension resolves a module specifier"
      (fun () ->
        Alcotest.(check bool)
          "a.b resolves to /project/a/b.luau with lua:.luau" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.lua
                ~extra_exts:[ ".luau" ]
                ~paths:[ ("*", [ "/project/*" ]) ]
                ~current_file:(Fpath.v "/project/main.lua")
                [ Fpath.v "/project/a/b.luau" ]
                "a.b")));
    Testo.create
      "lua: a sibling added-extension file ranks before a package index"
      (fun () ->
        let candidates =
          PI.Index_lang_rules.(
            lua.specifier_candidates ~extra_exts:[ ".luau" ] (Fpath.v "h1"))
        in
        Alcotest.(check (list string))
          "h1.luau precedes the h1/init.lua package index"
          [ "h1.lua"; "h1.luau"; "h1/init.lua"; "h1/init.luau" ]
          candidates);
    (* the path is used as it is: a directory with a dot in its name keeps it,
       so '..' from lib.v2/sub resolves to lib.v2/init.lua, not lib/v2 *)
    Testo.create "lua: require resolves an init file in a directory with a dot"
      (fun () ->
        Alcotest.(check bool)
          ".. resolves to /project/lib.v2/init.lua" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.lua
                ~extra_exts:[] ~paths:[ ("*", [ "/project/*" ]) ]
                ~current_file:(Fpath.v "/project/lib.v2/sub/main.lua")
                [ Fpath.v "/project/lib.v2/init.lua" ]
                "..")));
    Testo.create
      "javascript: an import of a multi-dot added extension resolves"
      (fun () ->
        Alcotest.(check bool)
          "./util.component.html resolves to /project/src/util.component.html"
          true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[ ".component.html" ]
                ~paths:[ ("*", [ "/project/src/*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.js")
                [ Fpath.v "/project/src/util.component.html" ]
                "./util.component.html")));
    Testo.create
      "javascript: an extension-less import resolves to a multi-dot added \
       extension"
      (fun () ->
        Alcotest.(check bool)
          "./util resolves to /project/src/util.component.html" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[ ".component.html" ]
                ~paths:[ ("*", [ "/project/src/*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.js")
                [ Fpath.v "/project/src/util.component.html" ]
                "./util")));
    (* the default config, used by languages such as Bash that import a file
       by its exact path, adds no extension: 'source ./helper' does not run
       helper.inc, so the index must not resolve it to one either *)
    Testo.create
      "default config: an extension-less import does not resolve to an added \
       extension"
      (fun () ->
        Alcotest.(check bool)
          "helper does not resolve to /project/helper.inc" false
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.default
                ~extra_exts:[ ".inc" ]
                ~paths:[ ("*", [ "/project/*" ]) ]
                ~current_file:(Fpath.v "/project/main.sh")
                [ Fpath.v "/project/helper.inc" ]
                "helper")));
    (* a redundant built-in extension must not disable the NodeNext candidates:
       './util.mjs' still resolves to util.mts as it does without the option *)
    Testo.create
      "javascript: a redundant built-in --lang-ext keeps the NodeNext candidates"
      (fun () ->
        Alcotest.(check bool)
          "./util.mjs resolves to /project/src/util.mts with js:.mjs" true
          (Option.is_some
             (module_of_specifier_for ~cfg:PI.Index_lang_rules.typescript
                ~extra_exts:[ ".mjs" ]
                ~paths:[ ("*", [ "/project/src/*" ]) ]
                ~current_file:(Fpath.v "/project/src/main.js")
                [ Fpath.v "/project/src/util.mts" ]
                "./util.mjs")));
  ]

(* --lang-ext cases: their fixtures use rule_lang_ext.yaml, not rule.yaml, so
   the discovered-case runner (which passes no extra extensions) skips them. *)
let lang_ext_tests (caps : Core_scan.caps) : Testo.t list =
  let root = Fpath.v interfile_tests_path in
  [
    (* a '.module' source and '.inc' sink, PHP targets only with --lang-ext *)
    Testo.create "lang-ext: php .module/.inc interfile flow"
      (run_test ~rule_file:"rule_lang_ext.yaml"
         ~extra_exts:[ (Lang.Php, [ ".module"; ".inc" ]) ]
         caps
         Fpath.(root / "php" / "lang_ext_added_ext"));
    (* an extension-less import resolving to an added '.es6' extension *)
    Testo.create "lang-ext: js extension-less import of an added extension"
      (run_test ~rule_file:"rule_lang_ext.yaml"
         ~extra_exts:[ (Lang.Js, [ ".es6" ]) ]
         caps
         Fpath.(root / "js" / "lang_ext_extless_import"));
    (* an extension-less import prefers a sibling '.es6' file over a
       directory's index.js, matching how the built-in extensions rank *)
    Testo.create "lang-ext: js added extension preferred over index file"
      (run_test ~rule_file:"rule_lang_ext.yaml"
         ~extra_exts:[ (Lang.Js, [ ".es6" ]) ]
         caps
         Fpath.(root / "js" / "lang_ext_prefers_added_ext"));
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
     :: Testo.categorize "specifier resolution" specifier_tests
     :: Testo.categorize "lang-ext" (lang_ext_tests caps)
     :: List_.map
       (fun ((lang : string), (cases : (string * Fpath.t) list)) ->
         Testo.categorize lang
           (List_.map
              (fun ((case_name : string), (case_path : Fpath.t)) ->
                Testo.create case_name (run_test caps case_path))
              cases))
       by_lang)
