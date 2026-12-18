(* Yoann Padioleau
 *
 * Copyright (C) 2024 Semgrep, Inc.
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

let t = Testo.create

module F = Testutil_files

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Testing end-to-end (e2e) the scan subcommand.
 *
 * Note that we already have lots of e2e pytest tests for the scan command, but
 * here we add a few tests using Testo and testing just osemgrep. Indeed,
 * in the past we had osemgrep regressions that could not be catched by our
 * pytests because many of those pytests are still marked as @osemfail and
 * so do not exercise osemgrep.
 *
 * This is similar to part of cli/tests/e2e/test_output.py
 * LATER: we should port all of test_output.py to Testo in this file.
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)
(* coupling: similar to cli/tests/.../rules/eqeq-basic.yaml *)
let eqeq_basic_content =
  {|
rules:
  - id: eqeq-bad
    patterns:
      - pattern: $X == $X
    message: "useless comparison"
    languages: [python]
    severity: ERROR
|}

let eqeq_with_max_match =
  {|
rules:
  - id: eqeq-bad
    options:
      max_match_per_file: 1
    patterns:
      - pattern: $X == $X
    message: "useless comparison"
    languages: [python]
    severity: ERROR
|}

(* The sink is reached only through a call from another file, so this finding
   comes out of interfile dispatch rather than a per-target scan. *)
let taint_interfile_content =
  {|
rules:
  - id: interfile-taint
    mode: taint
    options:
      taint_interfile: true
    pattern-sources:
      - pattern: source()
    pattern-sinks:
      - pattern: sink(...)
    message: "cross-file taint"
    languages: [python]
    severity: ERROR
|}

let interfile_caller_py_content = {|
from sinks import leak

def go():
    leak(source())
|}

let interfile_sink_py_content = {|
def leak(v):
    sink(v)
|}

(* Two call sites feeding the same sink: distinct sources, one sink line. *)
let interfile_two_sources_py_content = {|
from sinks import leak

def go():
    leak(source())

def go2():
    leak(source())
|}

(* Same taint rule but without the [taint_interfile] option: findings dedup
   on the sink alone. *)
let taint_intrafile_content =
  {|
rules:
  - id: intrafile-taint
    mode: taint
    pattern-sources:
      - pattern: source()
    pattern-sinks:
      - pattern: sink(...)
    message: "intrafile taint"
    languages: [python]
    severity: ERROR
|}

(* The interfile two-source shape folded into a single file. *)
let intrafile_two_sources_py_content = {|
def leak(v):
    sink(v)

def go():
    leak(source())

def go2():
    leak(source())
|}

(* The baseline revision of the helper: same signature, no sink yet. *)
let interfile_sink_py_baseline_content = {|
def leak(v):
    pass
|}

(* Cosmetically edited helper: the sink is untouched and stays on the same
   line, so any finding it carries is pre-existing rather than introduced. *)
let interfile_sink_py_touched_content = {|
def leak(v):
    sink(v)

# unrelated trailing comment added by this commit
|}

(* Caller at the repo ROOT, importing the helper from the app/ package: the
   companion supplying the taint sits outside the directory the scan is
   launched from in the subdirectory tests. *)
let interfile_caller_pkg_py_content = {|
from app.sinks import leak

def go():
    leak(source())
|}

(* coupling: similar to cli/tests/.../targets/basic/stupid.py *)
let stupid_py_content = {|
def foo(a, b):
    return a + b == a + b
|}

let stupid_py_content_ignore_pat = {|
def foo(a, b):
    # nosem
    return a + b == a + b

    # noopengrep
    return a + b == a + b

    # nosec
    return a + b == a + b

    # nosec2
    return a + b == a + b
|}

let py_content_nosem = {|
def foo(a, b):
    # nosem
    return a + b == a + b

def also-foo(a, b):
    # noopengrep
    return a + b == a + b

def bar (a, b):
    return a + b == a + b
|}

let java_arg_paren_yaml_content =
  {|
rules:
  - id: function-param
    patterns:
      - pattern: foo($X);
    message: "argument is: $X"
    languages: [java]
    severity: ERROR
|}

let java_arg_paren_java_content = {|
public class A {
  public void f() {
    foo((2+3)*(3+4));
  }
}
|}

let three_findings_py_content = {|
def foo(a, b):
    f = a + b == a + b
    g = a + b == a + b
    return a + b == a + b
|}

let terraform_aws_lb_yaml_content =
  {|
rules:
  - id: aws-lb-block
    pattern: |
      resource "aws_lb" $NAME {
        ...
      }
    message: "aws_lb block"
    languages: [terraform]
    severity: WARNING
|}

(* A 'resource' block that is never closed: the file ends mid-block. *)
let truncated_terraform_content =
  {|resource "aws_lb" "x" {
  internal = false
|}

let dummy_app_token = "FAKETESTINGAUTHTOKEN"

(* coupling: subset of cli/tests/conftest.py ALWAYS_MASK *)
let normalize =
  [
    Testutil_logs.mask_time;
    Test_scan_helpers.mask_test_temp_paths ();
    Testutil_git.mask_temp_git_hash;
    Testo.mask_line ~after:"Opengrep version: " ();
    Testo.mask_pcre_pattern {|\{"version":"([^"]+)","results":\[|}
  ]

(* [Testutil_git.mask_temp_git_hash] only masks the root commit's line.  A test
   that commits a second time prints [[main <short hash>] msg], whose hash
   varies per run and would otherwise make the snapshot unstable. *)
let normalize_multi_commit =
  normalize @ [ Testo.mask_line ~after:"[main " ~before:"]" () ]

let without_settings f =
  Semgrep_envvars.with_envvar "SEMGREP_SETTINGS_FILE" "nosettings.yaml" f

(* Please run all tests with this to ensure reproducibility from one
   host to another. *)
let with_env_app_token ?(token = dummy_app_token) f =
  Semgrep_envvars.with_envvar "SEMGREP_APP_TOKEN" token f

let with_no_color f = Semgrep_envvars.with_envvar "NO_COLOR" "1" f

(* The basic targets of the fixtures, scanned as a directory: files of
   several languages, without extension, binary, and a README. *)
let basic_targets_dir : F.t =
  F.dir "basic" (F.read Fpath.(Test_scan_helpers.fixtures_root / "targets" / "basic"))

(* Two rules under rules/two_rules, so that their ids take the same prefix
   from the config path as in the Python test. *)
let two_rules_dir : F.t =
  F.dir "rules"
    [
      F.dir "two_rules"
        (F.read Fpath.(Test_scan_helpers.fixtures_root / "rules" / "two_rules"));
    ]

(*****************************************************************************)
(* Tests *)
(*****************************************************************************)

let test_basic_output
    (caps : Scan_subcommand.caps)
    ?(rules_file = "rules.yml")
    ?(rules_content = eqeq_basic_content)
    ?(code_file = "stupid.py")
    ?(code_content = stupid_py_content)
    ?(extra_args : string list = [])
    () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File (rules_file, rules_content);
          F.File (code_file, code_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list
                     ([ "opengrep-scan"; "--config"; rules_file ]
                     @ extra_args)))
          in
          Exit_code.Check.ok exit_code))

let test_basic_output_enclosing_context (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", stupid_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--output-enclosing-context";
                    "--json"
                  |])
          in
          Exit_code.Check.ok exit_code))

let test_basic_output_max_match (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("code.py", three_findings_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--max-match-per-file"; "1"
                  |])
          in
          Exit_code.Check.ok exit_code))

let test_basic_output_max_match_in_rule (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_with_max_match);
          F.File ("code.py", three_findings_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml"
                  |])
          in
          Exit_code.Check.ok exit_code))

let test_basic_output_ignore_pattern (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", stupid_py_content_ignore_pat);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--opengrep-ignore-pattern"; "(nosec|nosec2)";
                    "--json"
                  |])
          in
          Exit_code.Check.ok exit_code))

let test_basic_output_nosem_incremental (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", py_content_nosem);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--incremental-output"; "--incremental-output-postprocess";
                    "--json"
                  |])
          in
          Exit_code.Check.ok exit_code))

let test_basic_output_nosem_incremental_disabled (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", py_content_nosem);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--incremental-output"; "--incremental-output-postprocess";
                    "--disable-nosem"; "--json"
                  |])
          in
          Exit_code.Check.ok exit_code))

(* This test fails for me (Martin) when run alone with e.g.

     ./test -s "basic verbose output"

   In this case, it fails to print these two lines that it normally prints
   when run as part of the full test suite ('./test'):

     [<MASKED TIMESTAMP>][INFO]: Running external command: 'git' 'ls-remote' '--get-url'
     [<MASKED TIMESTAMP>][INFO]: error output: fatal: No remote configured to list refs from.

   TODO: figure out why and fix it
*)
let test_basic_verbose_output (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", stupid_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan";
                    "--config";
                    "rules.yml";
                    "--verbose";
                  |])
          in
          Exit_code.Check.ok exit_code))

(* A truncated Terraform file whose 'resource' block is never closed. The
   parser's error recovery inserts a synthetic '}' at EOF, so a rule matching
   the block gets an end position one line past the file's content. Reading the
   lines around the match (for nosemgrep suppression and for the output) must
   not raise and abort the whole scan. *)
let test_truncated_terraform_block (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", terraform_aws_lb_yaml_content);
          F.File ("main.tf", truncated_terraform_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                  |])
          in
          Exit_code.Check.ok exit_code))

(* [--incremental-output] suppresses the final render on the assumption that
   every finding was already streamed per file.  Interfile dispatch produces its
   matches outside the per-target path, so unless it streams them too they are
   counted in the summary and the exit code but never printed. *)
let test_interfile_incremental_output (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--enable-interfile"; "--incremental-output";
                  |])
          in
          Exit_code.Check.ok exit_code))

(* The mode each taint rule option ends up in under every combination of
   --taint-intrafile, --enable-interfile and --disable-intrafile. local.py
   has a flow inside one function, which every mode finds, intra.py one only
   intrafile finds, and main.py -> sinks.py one only interfile finds. *)
let test_disable_taint_modes (caps : Scan_subcommand.caps) () =
  let rule (id : string) (options : string) =
    spf {|  - id: %s
    mode: taint
%s    pattern-sources:
      - pattern: source()
    pattern-sinks:
      - pattern: sink(...)
    message: m
    languages: [python]
    severity: ERROR
|} id options
  in
  let rule_options : (string * string) list =
    [
      ("no-option", "");
      ("intrafile-option", "    options:\n      taint_intrafile: true\n");
      ("interfile-option", "    options:\n      taint_interfile: true\n");
      ("interfile-alias", "    options:\n      interfile: true\n");
      ( "both-options",
        "    options:\n      taint_intrafile: true\n"
        ^ "      taint_interfile: true\n" );
    ]
  in
  let rules =
    "rules:\n"
    ^ String.concat ""
        (List_.map
           (fun ((id : string), (options : string)) -> rule id options)
           rule_options)
  in
  let local_py = {|
def go():
    sink(source())
|} in
  let intra_py = {|
def get():
    return source()

def use(x):
    sink(x)

def go():
    use(get())
|} in
  let files_of_mode (mode : string) : string list =
    match mode with
    | "intraprocedural" -> [ "local.py" ]
    | "intrafile" -> [ "intra.py"; "local.py" ]
    | "interfile" -> [ "intra.py"; "local.py"; "sinks.py" ]
    | _ -> failwith mode
  in
  (* (flags, the mode of each rule of [rule_options], in order) *)
  let cases : (string list * string list) list =
    let local = "intraprocedural" and intra = "intrafile"
    and inter = "interfile" in
    [
      ([], [ local; intra; local; local; intra ]);
      ([ "--disable-intrafile" ], [ local; local; local; local; local ]);
      ([ "--taint-intrafile" ], [ intra; intra; intra; intra; intra ]);
      ([ "--taint-intrafile"; "--disable-intrafile" ],
       [ local; local; local; local; local ]);
      ([ "--enable-interfile" ], [ local; intra; inter; inter; inter ]);
      ([ "--enable-interfile"; "--taint-intrafile" ],
       [ intra; intra; inter; inter; inter ]);
      ([ "--enable-interfile"; "--disable-intrafile" ],
       [ local; local; local; local; local ]);
    ]
  in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [
          F.File ("rules.yml", rules);
          F.File ("local.py", local_py);
          F.File ("intra.py", intra_py);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
        (fun _cwd ->
          cases
          |> List.iter (fun ((flags : string list), (modes : string list)) ->
                 let (), stdout_output =
                   Testo.with_capture stdout (fun () ->
                       without_settings (fun () ->
                           Scan_subcommand.main caps
                             (Array.of_list
                                ([ "opengrep-scan";
                                   "--config"; "rules.yml"; "--json" ]
                                @ flags)))
                       |> ignore)
                 in
                 let out =
                   Semgrep_output_v1_j.cli_output_of_string stdout_output
                 in
                 let files_of_rule (id : string) : string list =
                   out.results
                   |> List.filter (fun (m : Semgrep_output_v1_t.cli_match) ->
                          String.equal (Rule_ID.to_string m.check_id) id)
                   |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                          Fpath.to_string m.path)
                   |> List.sort String.compare
                 in
                 List.combine (List_.map fst rule_options) modes
                 |> List.iter (fun ((id : string), (mode : string)) ->
                        Alcotest.(check (list string))
                          (spf "%s with [%s] runs %s" id
                             (String.concat " " flags) mode)
                          (files_of_mode mode) (files_of_rule id)))))

(* Without --enable-interfile, the interfile rules that have a target are
   reported on stderr in one warning, one rule per line, at most five but
   all under --verbose, followed by a hint: not the interfile rule of a
   language with no target, nor a rule without the option, and nothing under
   --enable-interfile, --disable-intrafile or --quiet. *)
let test_interfile_rule_run_per_file_warning (caps : Scan_subcommand.caps) ()
    =
  let rule (id : string) (lang : string) (options : string) =
    spf {|  - id: %s
    mode: taint
%s    pattern-sources:
      - pattern: source()
    pattern-sinks:
      - pattern: sink(...)
    message: m
    languages: [%s]
    severity: ERROR
|} id options lang
  in
  let interfile = "    options:\n      interfile: true\n" in
  (* the lines of the warning and of the hint after it, without the prefix
     of a log line *)
  let warning (rules : string) (flags : string list) : string list =
    with_env_app_token (fun () ->
        Testutil_git.with_git_repo
          [
            F.File ("rules.yml", "rules:\n" ^ rules);
            F.File ("main.py", interfile_caller_py_content);
            F.File ("sinks.py", interfile_sink_py_content);
          ]
          (fun _cwd ->
            let (_ : Exit_code.t), stderr_output =
              Testo.with_capture stderr (fun () ->
                  without_settings (fun () ->
                      Scan_subcommand.main caps
                        (Array.of_list
                           ([ "opengrep-scan"; "--config"; "rules.yml" ]
                           @ flags))))
            in
            let after (term : string) (line : string) : string option =
              match Str.search_forward (Str.regexp_string term) line 0 with
              | i -> Some (Str.string_after line i)
              | exception Not_found -> None
            in
            let warning_start = "interfile mode not enabled"
            and hint = "use --enable-interfile" in
            let rec block (lines : string list) : string list =
              match lines with
              | [] -> []
              | line :: rest -> (
                  match after hint line with
                  | Some (text : string) -> [ text ]
                  | None -> String.trim line :: block rest)
            in
            let rec find (lines : string list) : string list =
              match lines with
              | [] -> []
              | line :: rest -> (
                  match after warning_start line with
                  | Some (text : string) -> text :: block rest
                  | None -> find rest)
            in
            find (String.split_on_char '\n' stderr_output)))
  in
  let hint = "use --enable-interfile for cross-file analysis" in
  let rules =
    rule "py-interfile" "python" interfile
    ^ rule "js-interfile" "javascript"
        "    options:\n      taint_interfile: true\n"
    ^ rule "py-plain" "python" ""
  in
  Alcotest.(check (list string))
    "without --enable-interfile"
    [ "interfile mode not enabled: 1 interfile rule runs per file only:"; "py-interfile";
      hint ]
    (warning rules []);
  Alcotest.(check (list string))
    "with --enable-interfile" [] (warning rules [ "--enable-interfile" ]);
  Alcotest.(check (list string))
    "with --disable-intrafile" [] (warning rules [ "--disable-intrafile" ]);
  (* An extract rule to javascript keeps a javascript job without targets:
     js-interfile is in it and runs on no file. *)
  let extract_to_javascript =
    {|  - id: extract-javascript
    mode: extract
    languages: [python]
    pattern: js($X)
    extract: $X
    dest-language: javascript
    message: m
    severity: INFO
|}
  in
  Alcotest.(check (list string))
    "with an extract rule to the language of no target"
    [ "interfile mode not enabled: 1 interfile rule runs per file only:";
      "py-interfile"; hint ]
    (warning (rules ^ extract_to_javascript) []);
  let six_rules =
    [ "r1"; "r2"; "r3"; "r4"; "r5"; "r6" ]
    |> List_.map (fun (id : string) -> rule id "python" interfile)
    |> String.concat ""
  in
  Alcotest.(check (list string))
    "six rules"
    [
      "interfile mode not enabled: 6 interfile rules run per file only:"; "r1"; "r2";
      "r3"; "r4"; "r5"; "and 1 more, see --verbose"; hint;
    ]
    (warning six_rules []);
  Alcotest.(check (list string))
    "six rules under --verbose"
    [
      "interfile mode not enabled: 6 interfile rules run per file only:"; "r1";
      "r2"; "r3"; "r4"; "r5"; "r6"; hint;
    ]
    (warning six_rules [ "--verbose" ]);
  Alcotest.(check (list string))
    "under --quiet" [] (warning six_rules [ "--quiet" ])

(* A language whose cross-function analysis is not fully supported is reported
   once, however many of its targets a taint rule analyses across functions:
   under --taint-intrafile, or by the rule's own option, and not without
   either, nor under --disable-intrafile, nor for a supported language. *)
let test_intrafile_unsupported_language_warning (caps : Scan_subcommand.caps)
    () =
  let rule (lang : string) (options : string) =
    spf {|rules:
  - id: taint
    mode: taint
%s    pattern-sources:
      - pattern: source
    pattern-sinks:
      - pattern: sink
    message: m
    languages: [%s]
    severity: ERROR
|} options lang
  in
  let intrafile_option = "    options:\n      taint_intrafile: true\n" in
  let warnings (rules : string) (flags : string list) : string list =
    with_env_app_token (fun () ->
        Testutil_git.with_git_repo
          [
            F.File ("rules.yml", rules);
            F.File ("a.sh", "echo $x\n");
            F.File ("b.sh", "echo $y\n");
            F.File ("c.py", "x = 1\n");
          ]
          (fun _cwd ->
            let (_ : Exit_code.t), stderr_output =
              Testo.with_capture stderr (fun () ->
                  without_settings (fun () ->
                      Scan_subcommand.main caps
                        (Array.of_list
                           ([ "opengrep-scan"; "--config"; "rules.yml" ]
                           @ flags))))
            in
            String.split_on_char '\n' stderr_output
            |> List.filter (fun (line : string) ->
                   String_.contains line ~term:"not fully supported for")))
  in
  let bash_warning =
    "cross-function taint analysis (--taint-intrafile) not fully supported \
     for Bash: results may be incomplete"
  in
  let count (lines : string list) : int =
    lines
    |> List.filter (fun (line : string) ->
           String_.contains line ~term:bash_warning)
    |> List.length
  in
  Alcotest.(check int)
    "under --taint-intrafile" 1
    (count (warnings (rule "bash" "") [ "--taint-intrafile" ]));
  Alcotest.(check int)
    "by the rule's option" 1
    (count (warnings (rule "bash" intrafile_option) []));
  Alcotest.(check (list string))
    "without either" [] (warnings (rule "bash" "") []);
  Alcotest.(check (list string))
    "under --disable-intrafile" []
    (warnings (rule "bash" "") [ "--taint-intrafile"; "--disable-intrafile" ]);
  Alcotest.(check (list string))
    "for a supported language" []
    (warnings (rule "python" "") [ "--taint-intrafile" ]);
  Alcotest.(check (list string))
    "for python3, which is python" []
    (warnings (rule "python3" "") [ "--taint-intrafile" ])

(* scan --test passes --enable-interfile and --interfile-depth on to the test
   run: main.py reaches the sink through a call into helper.py, so its
   annotation holds only under --enable-interfile with a depth above 0. *)
let test_scan_test_interfile_flags (caps : Scan_subcommand.caps) () =
  let caller_py = {|from helper import wrap

def go():
    # ruleid: interfile-taint
    sink(wrap())
|} in
  let helper_py = {|def wrap():
    return source()
|} in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", caller_py);
          F.File ("helper.py", helper_py);
        ]
        (fun _cwd ->
          let run (flags : string list) : Exit_code.t =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list
                     ([ "opengrep-scan"; "--test"; "--config"; "rules.yml" ]
                     @ flags @ [ "main.py" ])))
          in
          Exit_code.Check.findings (run []);
          Exit_code.Check.ok (run [ "--enable-interfile" ]);
          Exit_code.Check.findings
            (run [ "--enable-interfile"; "--interfile-depth"; "0" ])))

(* A self-recursive builder stores its own result under six fields of a
   fresh object. Its stored return shape is a six-way tree, and every
   fixpoint round grows it one level: cut at the depth a lookup can reach,
   the shape stays small and the sink is found within the time limit. *)
let test_interfile_recursive_builder_width (caps : Scan_subcommand.caps) () =
  let builder = {|<?php
function build($x, $n) {
    $node = new stdClass();
    if ($n > 0) {
        $node->a = build($x, $n - 1);
        $node->b = build($x, $n - 1);
        $node->c = build($x, $n - 1);
        $node->d = build($x, $n - 1);
        $node->e = build($x, $n - 1);
        $node->f = build($x, $n - 1);
    }
    $node->v = $x;
    return $node;
}
|} in
  let caller = {|<?php
require_once 'build.php';
function go() {
    $t = build(source(), 3);
    sink($t->a->b->v);
}
|} in
  let rules = {|rules:
  - id: builder
    languages: [php]
    severity: WARNING
    message: builder
    mode: taint
    options:
      taint_interfile: true
    pattern-sources:
      - pattern: source(...)
    pattern-sinks:
      - pattern: sink(...)
|} in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [ F.File ("rules.yml", rules); F.File ("build.php", builder);
          F.File ("main.php", caller) ]
        (fun _cwd ->
          let (), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--json"; "--enable-interfile";
                        "--interfile-timeout"; "10";
                      |])
                |> ignore)
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check (list string)) "no errors" []
            (out.errors
            |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
                   Option.value e.message ~default:"error"));
          Alcotest.(check (list string)) "the finding's file" [ "main.php" ]
            (out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   Fpath.to_string m.path))))

(* Two functions sink the same text, [sink($t->a->b->v)], one from a
   tainted build and one from a clean build, of a four-field recursive
   builder. The finding is at the tainted sink, whatever another function
   sinks: before the stored shapes were cut at the offset bound, the
   second function's analysis lost it. *)
let test_intrafile_same_sink_text_twice (caps : Scan_subcommand.caps) () =
  let source = {|<?php
function build($x, $n) {
    $node = new stdClass();
    if ($n > 0) {
        $node->a = build($x, $n - 1);
        $node->b = build($x, $n - 1);
        $node->c = build($x, $n - 1);
        $node->d = build($x, $n - 1);
    }
    $node->v = $x;
    return $node;
}

function tainted() {
    $t = build(source(), 3);
    sink($t->a->b->v);
}

function clean() {
    $t = build(1, 3);
    sink($t->a->b->v);
}
|} in
  let rules = {|rules:
  - id: same-text
    languages: [php]
    severity: WARNING
    message: same-text
    mode: taint
    options:
      taint_intrafile: true
    pattern-sources:
      - pattern: source(...)
    pattern-sinks:
      - pattern: sink(...)
|} in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [ F.File ("rules.yml", rules); F.File ("main.php", source) ]
        (fun _cwd ->
          let (), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--json";
                      |])
                |> ignore)
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check (list int)) "the finding's line" [ 16 ]
            (out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   m.start.line))))

(* Only the caller is a target; the sink is in a companion the scan did not
   ask for. A finding is reported in target files only, and never with a
   path outside the scanned set. *)
let test_interfile_finding_in_non_target (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
        (fun _cwd ->
          let (), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--json"; "--enable-interfile"; "main.py";
                      |])
                |> ignore)
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check (list string)) "scanned" [ "main.py" ]
            (out.paths.scanned |> List_.map Fpath.to_string);
          Alcotest.(check (list string)) "findings in targets only" []
            (out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   Fpath.to_string m.path))))

(* A rule's own [paths:] applies to an interfile rule as to any other: a
   file the rule excludes gets no finding of that rule. *)
let test_interfile_rule_paths (caps : Scan_subcommand.caps) () =
  let rules = {|rules:
  - id: excluded
    languages: [python]
    severity: WARNING
    message: excluded
    mode: taint
    options:
      taint_interfile: true
    paths:
      exclude:
        - sinks.py
    pattern-sources:
      - pattern: source(...)
    pattern-sinks:
      - pattern: sink(...)
|} in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [
          F.File ("rules.yml", rules);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
        (fun _cwd ->
          let (), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--json"; "--enable-interfile";
                      |])
                |> ignore)
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check (list string)) "no finding in an excluded file" []
            (out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   Fpath.to_string m.path))))

(* The scanning root as given may go through a symlink. The interfile graph
   is keyed on canonical paths; the findings must not depend on the
   form of the path, and no target may be reported as absent from the graph. *)
let test_interfile_symlinked_root (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
        (fun cwd ->
          UTmp.with_temp_dir (fun dir ->
              let link = Fpath.(dir / "repo") in
              Unix.symlink (Fpath.to_string cwd) (Fpath.to_string link);
              let (), stdout_output =
                Testo.with_capture stdout (fun () ->
                    without_settings (fun () ->
                        Scan_subcommand.main caps
                          [|
                            "opengrep-scan"; "--config";
                            "rules.yml"; "--json"; "--enable-interfile";
                            Fpath.to_string link;
                          |])
                    |> ignore)
              in
              let out =
                Semgrep_output_v1_j.cli_output_of_string stdout_output
              in
              Alcotest.(check (list string)) "no errors" []
                (out.errors
                |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
                       Option.value e.message ~default:"error"));
              Alcotest.(check (list string)) "the finding's file"
                [ "sinks.py" ]
                (out.results
                |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                       Fpath.basename m.path)))))

(* A file the index parsed is covered even when it holds nothing to index:
   an empty package file is not absent from the graph. *)
let test_interfile_empty_file_is_covered (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", "from pkg.sinks import leak\n\ndef go():\n    leak(source())\n");
          F.Dir
            ( "pkg",
              [
                F.File ("__init__.py", "");
                F.File ("sinks.py", interfile_sink_py_content);
              ] );
        ]
        (fun _cwd ->
          let (), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--json"; "--enable-interfile";
                      |])
                |> ignore)
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check (list string)) "no errors" []
            (out.errors
            |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
                   Option.value e.message ~default:"error"));
          Alcotest.(check (list string)) "the finding's file" [ "pkg/sinks.py" ]
            (out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   Fpath.to_string m.path))))

(* Targets the index leaves out, here two files a tsconfig excludes, are
   reported once per language and root, the files named, not once each. *)
let test_interfile_uncovered_targets_aggregated (caps : Scan_subcommand.caps)
    () =
  let rules = {|rules:
  - id: t
    languages: [typescript]
    severity: WARNING
    message: t
    mode: taint
    options:
      taint_interfile: true
    pattern-sources:
      - pattern: source(...)
    pattern-sinks:
      - pattern: sink(...)
|} in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        [
          F.File ("rules.yml", rules);
          F.File ("tsconfig.json", {|{ "exclude": ["gen/**"] }|});
          F.File ("main.ts", "import { run } from \"./sinks\";\nrun(source());\n");
          F.File ("sinks.ts", "export function run(x) { sink(x); }\n");
          F.Dir
            ( "gen",
              [
                F.File ("a.ts", "export const a = 1;\n");
                F.File ("b.ts", "export const b = 2;\n");
              ] );
        ]
        (fun _cwd ->
          let (), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--json"; "--enable-interfile";
                      |])
                |> ignore)
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check (list string)) "the finding's file" [ "sinks.ts" ]
            (out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   Fpath.to_string m.path));
          let messages =
            out.errors
            |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
                   Option.value e.message ~default:"error")
          in
          Alcotest.(check int) "one warning" 1 (List.length messages);
          List.iter
            (fun file ->
              Alcotest.(check bool) ("names " ^ file) true
                (List.for_all
                   (fun (m : string) -> String_.contains m ~term:file)
                   messages))
            [ "gen/a.ts"; "gen/b.ts" ]))

(* The search for tsconfig.json skips, without a warning, a broken symbolic
   link and a directory it cannot read; --verbose reports them. *)
let scan_ts_project (caps : Scan_subcommand.caps) ~(files : F.t list)
    (args : string list) : string list * string =
  let rules = {|rules:
  - id: t
    languages: [typescript]
    severity: WARNING
    message: t
    mode: taint
    pattern-sources:
      - pattern: source(...)
    pattern-sinks:
      - pattern: sink(...)
|} in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo
        ([
           F.File ("rules.yml", rules);
           F.File ("main.ts", "import { run } from \"./sinks\";\nrun(source());\n");
           F.File ("sinks.ts", "export function run(x) { sink(x); }\n");
         ]
        @ files)
        (fun _cwd ->
          let ((), stdout_output), stderr_output =
            Testo.with_capture stderr (fun () ->
                Testo.with_capture stdout (fun () ->
                    without_settings (fun () ->
                        Scan_subcommand.main caps
                          (Array.of_list
                             ([
                                "opengrep-scan"; "--experimental"; "--config";
                                "rules.yml"; "--json"; "--taint-interfile";
                              ]
                             @ args))
                        |> ignore)))
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          ( out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   Fpath.to_string m.path),
            stderr_output )))

let broken_symlink : F.t list = [ F.Symlink ("tool", "missing/tool.exe") ]

let unreadable_dir : F.t list = [ F.Unreadable_dir ("locked", []) ]

let test_interfile_broken_symlink_no_warning (caps : Scan_subcommand.caps) ()
    =
  let files, stderr_output =
    scan_ts_project caps ~files:broken_symlink []
  in
  Alcotest.(check (list string)) "the finding's file" [ "sinks.ts" ] files;
  Alcotest.(check bool) "no warning" false
    (String_.contains stderr_output ~term:"item skipped");
  Alcotest.(check bool) "no message about the link" false
    (String_.contains stderr_output ~term:"broken symbolic link")

let test_interfile_broken_symlink_verbose (caps : Scan_subcommand.caps) () =
  let files, stderr_output =
    scan_ts_project caps ~files:broken_symlink [ "--verbose" ]
  in
  Alcotest.(check (list string)) "the finding's file" [ "sinks.ts" ] files;
  Alcotest.(check bool) "the link is reported" true
    (String_.contains stderr_output
       ~term:"tool: broken symbolic link, not searched for tsconfig.json")

let test_interfile_unreadable_dir_no_warning (caps : Scan_subcommand.caps) ()
    =
  let files, stderr_output =
    scan_ts_project caps ~files:unreadable_dir []
  in
  Alcotest.(check (list string)) "the finding's file" [ "sinks.ts" ] files;
  Alcotest.(check bool) "no warning" false
    (String_.contains stderr_output ~term:"item skipped")

let test_interfile_unreadable_dir_verbose (caps : Scan_subcommand.caps) () =
  let files, stderr_output =
    scan_ts_project caps ~files:unreadable_dir [ "--verbose" ]
  in
  Alcotest.(check (list string)) "the finding's file" [ "sinks.ts" ] files;
  Alcotest.(check bool) "the directory is reported" true
    (String.split_on_char '\n' stderr_output
    |> List.exists (fun (line : string) ->
           String_.contains line ~term:"item skipped"
           && String_.contains line ~term:"locked"))

(* The scanning root given as an absolute path, and a commit that adds a
   second sink beside a pre-existing cross-file flow. The baseline replay
   rediscovers its targets inside the baseline worktree, so the root must
   be taken relative to the current directory there; taken as given, it
   names the head checkout, the replay sees both sinks, and the
   pre-existing one is reported as new beside the added one. *)
let test_interfile_diff_scan_absolute_root (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun cwd ->
          UFile.write_file ~file:(Fpath.v "sinks.py")
            "\ndef leak(v):\n    sink(v)\n    sink(v)\n";
          Git_wrapper.add [ Fpath.v "." ];
          Git_wrapper.commit "Add a second sink";
          let (), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--json"; "--enable-interfile";
                        "--baseline-commit"; "HEAD~1"; Fpath.to_string cwd;
                      |])
                |> ignore)
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check (list (pair string int))) "the added sink only"
            [ ("sinks.py", 4) ]
            (out.results
            |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                   (Fpath.basename m.path, m.start.line)))))

(* A chain of four calls from the source to the sink, one beyond the
   default depth: the scan finds nothing and reports why, one warning
   mentioning the rule and the depth flag; at depth four, and with the limit
   removed by the form the warning prints, it finds the sink and reports no
   warning. *)
let test_interfile_depth_bound_warning (caps : Scan_subcommand.caps) () =
  let chain = {|
def f1(x):
    f2(x)

def f2(x):
    f3(x)

def f3(x):
    f4(x)

def f4(x):
    sink(x)
|} in
  let caller = {|
from chain import f1

def handler():
    f1(source())
|} in
  let scan (args : string list) : Semgrep_output_v1_t.cli_output =
    with_env_app_token (fun () ->
        Testutil_git.with_git_repo
          [
            F.File ("rules.yml", taint_interfile_content);
            F.File ("main.py", caller);
            F.File ("chain.py", chain);
          ]
          (fun _cwd ->
            let (), stdout_output =
              Testo.with_capture stdout (fun () ->
                  without_settings (fun () ->
                      Scan_subcommand.main caps
                        (Array.of_list
                           ([
                              "opengrep-scan"; "--config";
                              "rules.yml"; "--json"; "--enable-interfile";
                            ]
                           @ args)))
                  |> ignore)
            in
            Semgrep_output_v1_j.cli_output_of_string stdout_output))
  in
  let messages (out : Semgrep_output_v1_t.cli_output) =
    out.errors
    |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
           Option.value e.message ~default:"error")
  in
  let files (out : Semgrep_output_v1_t.cli_output) =
    out.results
    |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
           Fpath.to_string m.path)
  in
  let at_default_depth = scan [] in
  Alcotest.(check (list string)) "nothing found at the default depth" []
    (files at_default_depth);
  Alcotest.(check int) "one warning" 1 (List.length (messages at_default_depth));
  Alcotest.(check bool) "the warning mentions the rule and the depth flag" true
    (List.for_all
       (fun (m : string) ->
         String_.contains m ~term:"--interfile-depth=-1"
         && String_.contains m ~term:"interfile-taint")
       (messages at_default_depth));
  let deep = scan [ "--interfile-depth"; "4" ] in
  Alcotest.(check (list string)) "found at depth four" [ "chain.py" ]
    (files deep);
  Alcotest.(check (list string)) "no warning at depth four" [] (messages deep);
  let unbounded = scan [ "--interfile-depth=-1" ] in
  Alcotest.(check (list string)) "found without a depth limit" [ "chain.py" ]
    (files unbounded);
  Alcotest.(check (list string)) "no warning without a depth limit" []
    (messages unbounded)

(* Sources and sinks are extracted only over the scan's target files, so a
   partial scan — one file here, but equally a diff scan or a CI changed-files
   run — sees just one side of the flow.  Scanning only the sink file must
   still follow the call back into the untargeted companion that supplies the
   taint, rather than concluding from the empty source list that no flow
   exists. *)
let test_interfile_partial_target (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--enable-interfile"; "sinks.py";
                  |])
          in
          Exit_code.Check.ok exit_code))

let test_interfile_source_sink_dedup (caps : Scan_subcommand.caps)
    (args : string list) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_two_sources_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list
                     ([
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--enable-interfile"; "--dataflow-traces";
                      ]
                     @ args)))
          in
          Exit_code.Check.ok exit_code))

(* A target counts as scanned when a rule applies to it, whether the rule
   runs per target or through interfile dispatch; the JSON paths.scanned
   and the byte counts of --time must be those of a plain scan. *)
let test_interfile_paths_scanned (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let exit_code, stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--json"; "--time";
                        "--config"; "rules.yml"; "--enable-interfile";
                      |]))
          in
          Exit_code.Check.ok exit_code;
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check int) "one interfile finding" 1 (List.length out.results);
          (* no per-target job ran: none could have reported an error *)
          Alcotest.(check int) "no errors" 0 (List.length out.errors);
          Alcotest.(check (list string))
            "both targets scanned" [ "main.py"; "sinks.py" ]
            (out.paths.scanned |> List_.map Fpath.to_string |> List_.sort);
          let (time : Semgrep_output_v1_t.profile) =
            match out.time with
            | Some time -> time
            | None -> Alcotest.fail "no --time profile in the output"
          in
          time.targets
          |> List.iter (fun (t : Semgrep_output_v1_t.target_times) ->
                 Alcotest.(check bool)
                   (spf "%s has a byte count" (Fpath.to_string t.path))
                   true (t.num_bytes > 0))))

(* A file the parser rejects is reported once, as the syntax error a
   per-target scan reports at the file; the other files are analysed and
   the cross-file flow between them is found. *)
let interfile_broken_py_content = {|
def broken(:
    sink(source(
|}

let test_interfile_parse_error (caps : Scan_subcommand.caps)
    (args : string list) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
          F.File ("broken.py", interfile_broken_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list
                     ([
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--enable-interfile";
                      ]
                     @ args)))
          in
          Exit_code.Check.ok exit_code))

(* A scan target the index does not discover, here a gitignored file named
   on the command line, has no node in the graph: it is reported as a
   warning at the file, the interfile rules do not run on it, and the
   flow between the other files is found. *)
let test_interfile_target_absent_from_graph (caps : Scan_subcommand.caps)
    (args : string list) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
          F.File (".gitignore", "gen/\n");
          F.Dir ("gen", [ F.File ("extra.py", interfile_caller_py_content) ]);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list
                     ([
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--enable-interfile";
                      ]
                     @ args
                     @ [ "main.py"; "sinks.py"; "gen/extra.py" ])))
          in
          Exit_code.Check.ok exit_code))

(* The interfile fixture scanned with the given arguments; the captured
   stdout and the exit code. *)
let interfile_scan_stdout (caps : Scan_subcommand.caps)
    ?(extra_files : F.t list = []) ?(rules = taint_interfile_content)
    (args : string list) : Exit_code.t * string =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", rules);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
        @ extra_files
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          Testo.with_capture stdout (fun () ->
              without_settings (fun () ->
                  Scan_subcommand.main caps
                    (Array.of_list
                       ([ "opengrep-scan"; "--config"; "rules.yml" ]
                       @ args))))))

(* The JSON output of an interfile scan: the finding's path, and a
   fingerprint that two runs agree on. *)
let test_interfile_json_output (caps : Scan_subcommand.caps) () =
  let scan () : Semgrep_output_v1_t.cli_match list =
    let exit_code, stdout_output =
      interfile_scan_stdout caps [ "--json"; "--enable-interfile" ]
    in
    Exit_code.Check.ok exit_code;
    (Semgrep_output_v1_j.cli_output_of_string stdout_output).results
  in
  let first = scan () in
  Alcotest.(check (list string)) "the finding's path" [ "sinks.py" ]
    (first
    |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
           Fpath.to_string m.path));
  let fingerprints (results : Semgrep_output_v1_t.cli_match list) =
    results
    |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) -> m.extra.fingerprint)
  in
  Alcotest.(check bool) "a fingerprint" true
    (List.for_all (fun (f : string) -> not (String.equal f "")) (fingerprints first));
  Alcotest.(check (list string)) "the same fingerprint on a second run"
    (fingerprints first) (fingerprints (scan ()))

(* The SARIF output of an interfile scan locates the finding in the sink
   file. *)
let test_interfile_sarif_output (caps : Scan_subcommand.caps) () =
  let exit_code, stdout_output =
    interfile_scan_stdout caps [ "--sarif"; "--enable-interfile" ]
  in
  Exit_code.Check.ok exit_code;
  let open Yojson.Safe.Util in
  let results =
    Yojson.Safe.from_string stdout_output
    |> member "runs" |> index 0 |> member "results" |> to_list
  in
  Alcotest.(check int) "one result" 1 (List.length results);
  let uri =
    List.hd results |> member "locations" |> index 0
    |> member "physicalLocation" |> member "artifactLocation" |> member "uri"
    |> to_string
  in
  Alcotest.(check string) "located in the sink file" "sinks.py" uri

(* A caller excluded by .semgrepignore supplies no taint: the index uses
   the scan's own target selection, so the flow is not reported and the
   file is not scanned. *)
let test_interfile_ignored_caller (caps : Scan_subcommand.caps) () =
  let exit_code, stdout_output =
    interfile_scan_stdout caps
      ~extra_files:[ F.File (".semgrepignore", "main.py\n") ]
      [ "--json"; "--enable-interfile" ]
  in
  Exit_code.Check.ok exit_code;
  let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
  Alcotest.(check int) "no finding" 0 (List.length out.results);
  Alcotest.(check (list string)) "the caller is not scanned" [ "sinks.py" ]
    (out.paths.scanned |> List_.map Fpath.to_string)

(* An interfile rule (by its own option, under --enable-interfile), a search
   rule and an intrafile taint rule over the same targets: each reports its own
   findings once, the intrafile rule sees no cross-file flow, and every
   target is scanned. *)
let mixed_rules_content =
  {|
rules:
  - id: interfile-taint
    mode: taint
    options:
      taint_interfile: true
    pattern-sources:
      - pattern: source()
    pattern-sinks:
      - pattern: sink(...)
    message: "cross-file taint"
    languages: [python]
    severity: ERROR
  - id: plain-sink
    pattern: sink(...)
    message: "a sink call"
    languages: [python]
    severity: WARNING
  - id: intrafile-taint
    mode: taint
    pattern-sources:
      - pattern: source()
    pattern-sinks:
      - pattern: sink(...)
    message: "intrafile taint"
    languages: [python]
    severity: ERROR
|}

let test_interfile_mixed_rules (caps : Scan_subcommand.caps) () =
  let exit_code, stdout_output =
    interfile_scan_stdout caps ~rules:mixed_rules_content
      [ "--json"; "--enable-interfile" ]
  in
  Exit_code.Check.ok exit_code;
  let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
  Alcotest.(check (list string)) "one finding per rule that applies"
    [ "interfile-taint"; "plain-sink" ]
    (out.results
    |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
           Rule_ID.to_string m.check_id)
    |> List_.sort);
  Alcotest.(check (list string)) "both targets scanned" [ "main.py"; "sinks.py" ]
    (out.paths.scanned |> List_.map Fpath.to_string |> List_.sort)

(* The process-wide [--max-memory] bounds the interfile graph build and
   dispatch too: exceeding it aborts the analysis of a rule, reported as an
   out-of-memory error against that rule; the rule then runs on no
   target. *)
let test_interfile_limits (caps : Scan_subcommand.caps) () =
  let scan (args : string list) : Semgrep_output_v1_t.cli_output * Exit_code.t =
    with_env_app_token (fun () ->
        let repo_files =
          [
            F.File ("rules.yml", taint_interfile_content);
            F.File ("main.py", interfile_caller_py_content);
            F.File ("sinks.py", interfile_sink_py_content);
          ]
        in
        Testutil_git.with_git_repo repo_files (fun _cwd ->
            let exit_code, stdout_output =
              Testo.with_capture stdout (fun () ->
                  without_settings (fun () ->
                      Scan_subcommand.main caps
                        (Array.of_list
                           ([
                              "opengrep-scan"; "--json";
                              "--config"; "rules.yml"; "--enable-interfile";
                            ]
                           @ args))))
            in
            (Semgrep_output_v1_j.cli_output_of_string stdout_output, exit_code)))
  in
  let out, exit_code = scan [ "--max-memory"; "1" ] in
  Exit_code.Check.ok exit_code;
  let errors =
    out.errors
    |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
           ( Error.string_of_error_type e.type_,
             Option.map Rule_ID.to_string e.rule_id ))
  in
  Alcotest.(check bool) "every error is the memory limit" true
    (errors <> []
    && List.for_all
         (fun ((type_, _) : string * string option) ->
           String.equal type_ "Out of memory")
         errors);
  Alcotest.(check bool) "the memory limit is reported against the rule" true
    (List.mem ("Out of memory", Some "interfile-taint") errors)

(* The intrafile counterpart of the test above: without interfile, the dedup
   key omits the source, so the same two flows collapse into one finding. *)
let test_intrafile_same_sink_dedup (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_intrafile_content);
          F.File ("code.py", intrafile_two_sources_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--taint-intrafile"; "--dataflow-traces";
                  |])
          in
          Exit_code.Check.ok exit_code))

(* The CI shape of a partial scan: a commit adds a sink to a helper that
   pre-existing, untouched code already feeds a source into.  Only the helper
   is added-or-modified, so the caller carrying the source is not a target and
   the flow is only found if companions are analysed.  The finding itself lands
   in the changed file, so it does belong in a diff scan's output. *)
let test_interfile_diff_scan (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_baseline_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          (* Second commit: introduce the sink, leaving main.py untouched. *)
          UFile.write_file ~file:(Fpath.v "sinks.py") interfile_sink_py_content;
          Git_wrapper.add [ Fpath.v "." ];
          Git_wrapper.commit "Add the sink";
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--enable-interfile"; "--baseline-commit"; "HEAD~1";
                  |])
          in
          Exit_code.Check.ok exit_code))

(* The reverse of the diff-scan test above: the cross-file flow already exists
   in the baseline and this commit only appends a comment, so the diff must
   report NOTHING.  The baseline replay has to rescan enough files to reproduce
   an interfile finding — replaying only the files that carry a match leaves out
   the caller supplying the taint, so the baseline comes up empty and a
   pre-existing finding is misreported as newly introduced. *)
let test_interfile_diff_scan_preexisting (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", taint_interfile_content);
          F.File ("main.py", interfile_caller_py_content);
          F.File ("sinks.py", interfile_sink_py_content);
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          UFile.write_file ~file:(Fpath.v "sinks.py")
            interfile_sink_py_touched_content;
          Git_wrapper.add [ Fpath.v "." ];
          Git_wrapper.commit "Touch the sink file";
          let exit_code =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  [|
                    "opengrep-scan"; "--config"; "rules.yml";
                    "--enable-interfile"; "--baseline-commit"; "HEAD~1";
                  |])
          in
          Exit_code.Check.ok exit_code))

(* A plain interfile scan launched from a repo SUBDIRECTORY: the index is
   built from the project root discovered by walking up from the targets, so
   the caller outside the launch directory must still be indexed and supply
   the taint.  Discovery used to return cwd-relative paths that consumers
   resolved against the project root — the two agree only when the scan runs
   from the root, so from a subdirectory every file failed to read and the
   index came out empty, silently downgrading the rule to intrafile. *)
let test_interfile_scan_from_subdir (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("main.py", interfile_caller_pkg_py_content);
          F.Dir
            ( "app",
              [
                F.File ("rules.yml", taint_interfile_content);
                F.File ("sinks.py", interfile_sink_py_content);
              ] );
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          let exit_code =
            F.with_chdir (Fpath.v "app") (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--enable-interfile";
                      |]))
          in
          Exit_code.Check.ok exit_code))

(* The diff-scan shape of the test above: the flow pre-exists and this commit
   only appends a comment, so the diff must report NOTHING.  The baseline
   replay must rediscover targets and project roots inside its worktree the
   same way the head scan discovered them in the real checkout — replaying
   bare paths with the launch cwd as the root builds the baseline graph
   without the out-of-subdirectory caller, fails to reproduce the
   pre-existing finding, and misreports it as newly introduced. *)
let test_interfile_diff_scan_subdir (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("main.py", interfile_caller_pkg_py_content);
          F.Dir
            ( "app",
              [
                F.File ("rules.yml", taint_interfile_content);
                F.File ("sinks.py", interfile_sink_py_content);
              ] );
        ]
      in
      Testutil_git.with_git_repo ~verbose:true repo_files (fun _cwd ->
          UFile.write_file
            ~file:(Fpath.v "app/sinks.py")
            interfile_sink_py_touched_content;
          Git_wrapper.add [ Fpath.v "." ];
          Git_wrapper.commit "Touch the sink file";
          let exit_code =
            F.with_chdir (Fpath.v "app") (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--config";
                        "rules.yml"; "--enable-interfile"; "--baseline-commit";
                        "HEAD~1";
                      |]))
          in
          Exit_code.Check.ok exit_code))

(*****************************************************************************)
(* Fingerprints *)
(*****************************************************************************)
(* The match-based ids below are the ones the Python wrapper computed for
 * these findings (cli/tests/default/e2e fixtures). The rule id and the
 * relative path are part of the hash, so the fixture layout is reproduced.
 * See Formula_string.ml. *)

let metavariable_regex_rule_content =
  {|
rules:
  - id: metavar-test
    patterns:
      - pattern: "metavariable_regex_test($X)"
      - metavariable-regex:
          metavariable: "$X"
          regex: '("test"|"example")'
    message: "Metavariable regex test"
    languages: [python]
    severity: ERROR
|}

let metavariable_regex_py_content =
  {|metavariable_regex_test("test")
metavariable_regex_test("example")
metavariable_regex_test(7)
|}

let taint_labels_rule_content =
  {|
rules:
  - id: taint-trace
    message: found an error
    languages:
      - cpp
      - c
    severity: WARNING
    mode: taint
    pattern-sources:
      - label: USER_CONTROLLED
        patterns:
          - pattern: SOURCE()
      - label: SCALAR
        requires: USER_CONTROLLED
        patterns:
          - pattern-either:
              - pattern: $LHS + $RHS
          - focus-metavariable:
              - $RHS
              - $LHS
    pattern-sinks:
      - requires: USER_CONTROLLED and SCALAR
        patterns:
          - pattern-either:
              - pattern: SINK(<... $SRC ...>)
          - focus-metavariable: $SRC
|}

let taint_labels_cpp_content =
  {|void foo() {
  void* curBase;
  size_t curLen;

  while (curIov < count) {
    ssize_t res1 = 0;
    ssize_t res2 = 0;

    if (isRead) {
      res1 = SOURCE();
    } else {
      res2 = pass_the_taint(curBase);
    }

    curBase = (void*)((char*)curBase + res1);

    SINK(res2);
  }
}
|}

let eqeq_is_bad_rule_content =
  {|
rules:
  - id: eqeq-is-bad
    patterns:
      - pattern-not-inside: |
          def __eq__(...):
              ...
      - pattern-not-inside: assert(...)
      - pattern-not-inside: assertTrue(...)
      - pattern-not-inside: assertFalse(...)
      - pattern-either:
          - pattern: $X == $X
          - pattern: $X != $X
          - patterns:
              - pattern-inside: |
                  def __init__(...):
                      ...
              - pattern: self.$X == self.$X
      - pattern-not: 1 == 1
    message: "useless comparison operation `$X == $X` or `$X != $X`"
    languages: [python]
    severity: ERROR
|}

let cwe_tag_rule_content =
  {|
rules:
  - id: rule-with-cwe-tag
    pattern: $X + $Y
    message: Fake message.
    metadata:
      cwe:
        - "CWE-99999999: Fake CWE"
        - "CWE-99999999: Fake CWE"
        - "CWE-88888888: Another fake CWE"
    languages:
      - python
    severity: ERROR
|}

(* two rules with the same pattern: the index suffix counts per rule and
 * per file *)
let duplicates_rule_content =
  {|
rules:
  - id: eqeq-bad
    patterns:
      - pattern: $X == $X
    message: "useless comparison"
    languages: [python]
    severity: ERROR
  - id: eqeq-bad-dup
    patterns:
      - pattern: $X == $X
    message: "useless comparison"
    languages: [python]
    severity: ERROR
|}

let duplicates_py_content =
  {|if 5 == 5:
    print("True!")

if 5 == 5:
    print("False!")
|}

(* (path, line, fingerprint) of the findings of a --json scan of the
 * targets, sorted.
 * [roots] builds the roots the scan is given, from the repository's own
 * directory as the file system reports it, and defaults to the paths of the
 * targets; [chdir] is the directory of the repository the scan runs from;
 * [added] are files written and committed on top of the repository's first
 * commit, which a scan with '--baseline-commit HEAD~1' then reports alone.
 *)
let fingerprints_of_scan (caps : Scan_subcommand.caps)
    ?(config : string option) ?(chdir : string option)
    ?(roots : (Fpath.t -> string list) option)
    ?(added : (string * string) list = []) ?(extra_args : string list = [])
    ~(rule_path : string) ~(rule : string)
    ~(targets : (string * string) list) () : (string * int * string) list =
  (* the form of the --config path, which the rule ids and so the fingerprints
     depend on; the rule file itself is always written at rule_path *)
  let config : string = Option.value config ~default:rule_path in
  let rec tree (path : string list) (contents : string) : F.t =
    match path with
    | [ file ] -> F.File (file, contents)
    | dir :: rest -> F.Dir (dir, [ tree rest contents ])
    | [] -> assert false
  in
  let repo_files =
    tree (String.split_on_char '/' rule_path) rule
    :: List_.map
         (fun ((path : string), (contents : string)) ->
           tree (String.split_on_char '/' path) contents)
         targets
  in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo repo_files (fun (_repo : Fpath.t) ->
          added
          |> List.iter (fun ((path : string), (contents : string)) ->
                 UFile.write_file ~file:(Fpath.v path) contents);
          if not (List_.null added) then (
            Git_wrapper.add [ Fpath.v "." ];
            Git_wrapper.commit "another finding");
          let roots : string list =
            match roots with
            (* the repository as the scan itself sees it: the temporary
               directory can be reached through a symbolic link, and a root
               given through that link is not under the current
               directory *)
            | Some roots -> roots (Fpath.v (Sys.getcwd ()))
            | None -> List_.map fst targets
          in
          let scan () : string =
            let (), stdout_output =
              Testo.with_capture stdout (fun () ->
                  let exit_code =
                    without_settings (fun () ->
                        Scan_subcommand.main caps
                          (Array.of_list
                             ([
                                "opengrep-scan";
                                "--json";
                                "--config";
                                config;
                              ]
                             @ extra_args @ roots)))
                  in
                  Exit_code.Check.ok exit_code)
            in
            stdout_output
          in
          let stdout_output : string =
            match chdir with
            | None -> scan ()
            | Some dir -> F.with_chdir (Fpath.v dir) scan
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          out.results
          |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
                 (Fpath.to_string m.path, m.start.line, m.extra.fingerprint))
          |> List.sort compare))

let test_fingerprints (caps : Scan_subcommand.caps) () =
  let check name ?config expected ~rule_path ~rule ~targets =
    Alcotest.(check (list (triple string int string)))
      name expected
      (fingerprints_of_scan caps ?config ~rule_path ~rule ~targets ())
  in
  check "search rule" ~rule_path:"rules/eqeq.yaml" ~rule:eqeq_is_bad_rule_content
    ~targets:[ ("targets/basic/stupid.py", stupid_py_content) ]
    [
      ( "targets/basic/stupid.py",
        3,
        "62b4a09c4569768898c43c09fa0a5b95b7e93257ef3a0911a5c379b6265b4d49fa4aecd5782461632e9aef4779af02d7cad4405b9a5318a0e5ffe9a5bd8daeae_0"
      );
    ];
  (* the './' of a config path is not a directory of the rule id, so the
     fingerprint is the one the plain path gives; python:
     convert_config_id_to_prefix strips the leading '.' and '/' *)
  check "config path written with './'" ~config:"./rules/eqeq.yaml"
    ~rule_path:"rules/eqeq.yaml" ~rule:eqeq_is_bad_rule_content
    ~targets:[ ("targets/basic/stupid.py", stupid_py_content) ]
    [
      ( "targets/basic/stupid.py",
        3,
        "62b4a09c4569768898c43c09fa0a5b95b7e93257ef3a0911a5c379b6265b4d49fa4aecd5782461632e9aef4779af02d7cad4405b9a5318a0e5ffe9a5bd8daeae_0"
      );
    ];
  check "two matches of one rule on one line" ~rule_path:"rules/cwe_tag.yaml"
    ~rule:cwe_tag_rule_content
    ~targets:[ ("targets/basic/stupid.py", stupid_py_content) ]
    [
      ( "targets/basic/stupid.py",
        3,
        "c14751d4f27243ab3fc24c8e9993358c58673b1f8cb907fc90f66a33826c9183a0386cc160cf4457cf7e175c9efb083d250a3b52fe3154a003fc9b9955802118_0"
      );
      ( "targets/basic/stupid.py",
        3,
        "c14751d4f27243ab3fc24c8e9993358c58673b1f8cb907fc90f66a33826c9183a0386cc160cf4457cf7e175c9efb083d250a3b52fe3154a003fc9b9955802118_1"
      );
    ];
  check "metavariable-regex condition"
    ~rule_path:"rules/metavariable-regex/metavariable-regex.yaml"
    ~rule:metavariable_regex_rule_content
    ~targets:
      [ ("targets/basic/metavariable-regex.py", metavariable_regex_py_content) ]
    [
      ( "targets/basic/metavariable-regex.py",
        1,
        "6c1d60637645bb7356297820f59fc963e19fdcb7f1da555aedcf2a1c3bd5e7f9c867e98545763e8296b507e40e8bb6a606e19e1c885e95b15b688355e8c5be22_0"
      );
      ( "targets/basic/metavariable-regex.py",
        2,
        "603d26223512a912db15b1640ce11cb5d1f9de820739bcfe80e6374ca148282f14fab86f0d6a92f8d62817739c3ccc2be025d884abea7ba8c8b37f9633cfa14d_0"
      );
    ];
  check "taint with labels" ~rule_path:"rules/taint_trace.yaml"
    ~rule:taint_labels_rule_content
    ~targets:[ ("targets/taint/taint_trace.cpp", taint_labels_cpp_content) ]
    [
      ( "targets/taint/taint_trace.cpp",
        17,
        "c103a760f6ce7176c2d5127a8c5afa47e83d41bef95586322d99febf0f148c2808bc6b168b31948e8fd10576f7f4edd69fb6d341c25ed9c259cde4e9164d7b96_0"
      );
    ];
  check "duplicate matches indexed per rule and file"
    ~rule_path:"rules/match_based_id/duplicates.yaml"
    ~rule:duplicates_rule_content
    ~targets:
      [
        ("targets/match_based_id/duplicates/duplicate1.py", duplicates_py_content);
        ("targets/match_based_id/duplicates/duplicate2.py", duplicates_py_content);
      ]
    [
      ( "targets/match_based_id/duplicates/duplicate1.py",
        1,
        "35c3c5253d3c06bda40ad1ba791b92585b9e5de07d9118cc4301f4e8cb955a1d6e510fe59341c04c6a8fb964918e1909590e37bd76511b7705d604438be156ca_0"
      );
      ( "targets/match_based_id/duplicates/duplicate1.py",
        1,
        "f0ff0732807b02ac1b1c69b85f9530b42e70ee5b9dcd8caab9c9238bb0c0768bf0a638f45379b4ce9d37ab209c712ee2ae1585ecf0bc2ea77b5fa55cce7371ec_0"
      );
      ( "targets/match_based_id/duplicates/duplicate1.py",
        4,
        "35c3c5253d3c06bda40ad1ba791b92585b9e5de07d9118cc4301f4e8cb955a1d6e510fe59341c04c6a8fb964918e1909590e37bd76511b7705d604438be156ca_1"
      );
      ( "targets/match_based_id/duplicates/duplicate1.py",
        4,
        "f0ff0732807b02ac1b1c69b85f9530b42e70ee5b9dcd8caab9c9238bb0c0768bf0a638f45379b4ce9d37ab209c712ee2ae1585ecf0bc2ea77b5fa55cce7371ec_1"
      );
      ( "targets/match_based_id/duplicates/duplicate2.py",
        1,
        "76ef6b1c1d5e528a4653a7700d0f8d3c6096fac1e5ae06cae9546f6eb4b3db95a9221562cb7ad517f2d5936284f6bc1439a4e1d4b4831820a946d5a6e618cb2e_0"
      );
      ( "targets/match_based_id/duplicates/duplicate2.py",
        1,
        "d3d094efc363029d2993f4b046b759137f3eb9fd4e950c3bc62256f104919f35ea8e7e07412c9514d682f0d83f84d40cd19fc3aa98c278dff16152a0d851d7fb_0"
      );
      ( "targets/match_based_id/duplicates/duplicate2.py",
        4,
        "76ef6b1c1d5e528a4653a7700d0f8d3c6096fac1e5ae06cae9546f6eb4b3db95a9221562cb7ad517f2d5936284f6bc1439a4e1d4b4831820a946d5a6e618cb2e_1"
      );
      ( "targets/match_based_id/duplicates/duplicate2.py",
        4,
        "d3d094efc363029d2993f4b046b759137f3eb9fd4e950c3bc62256f104919f35ea8e7e07412c9514d682f0d83f84d40cd19fc3aa98c278dff16152a0d851d7fb_1"
      );
    ];
  (* The ids of the scans below, whose reported paths hold the temporary
     directory of the repository and so cannot be compared. *)
  let check_ids (name : string) ?config ?chdir ?roots ?added ?extra_args
      (expected : string list) ~rule_path ~rule ~targets : unit =
    Alcotest.(check (list string))
      name expected
      (fingerprints_of_scan caps ?config ?chdir ?roots ?added ?extra_args
         ~rule_path ~rule ~targets ()
      |> List_.map (fun ((_ : string), (_ : int), (fingerprint : string)) ->
             fingerprint))
  in
  let stupid_target : (string * string) list =
    [ ("targets/basic/stupid.py", stupid_py_content) ]
  in
  (* the id of that finding when the scan runs from the repository, the same
     for every form of the root below *)
  let stupid_id : string =
    "62b4a09c4569768898c43c09fa0a5b95b7e93257ef3a0911a5c379b6265b4d49fa4aecd5782461632e9aef4779af02d7cad4405b9a5318a0e5ffe9a5bd8daeae_0"
  in
  let eqeq (name : string) ?config ?chdir ?roots ?added ?extra_args
      (expected : string list) : unit =
    check_ids name ?config ?chdir ?roots ?added ?extra_args expected
      ~rule_path:"rules/eqeq.yaml" ~rule:eqeq_is_bad_rule_content
      ~targets:stupid_target
  in
  (* The id hashes the path relative to the current directory, so the
     form of the root does not change it. *)
  eqeq "root given as a directory" [ stupid_id ] ~roots:(fun (_ : Fpath.t) ->
      [ "targets/basic" ]);
  eqeq "root given as an absolute directory" [ stupid_id ]
    ~roots:(fun (repo : Fpath.t) ->
      [ Fpath.to_string Fpath.(repo / "targets" / "basic") ]);
  eqeq "target given with a leading './'" [ stupid_id ]
    ~roots:(fun (_ : Fpath.t) -> [ "./targets/basic/stupid.py" ]);
  eqeq "target given with an inner '/./'" [ stupid_id ]
    ~roots:(fun (_ : Fpath.t) -> [ "targets/./basic/stupid.py" ]);
  eqeq "target given as an absolute file" [ stupid_id ]
    ~roots:(fun (repo : Fpath.t) ->
      [ Fpath.to_string Fpath.(repo / "targets" / "basic" / "stupid.py") ]);
  (* A root that is not under the current directory is reported as it was
     written: pysemgrep's relative_to() raises on such a path and falls back
     to it. The id below differs from the one above because the reported
     path does. *)
  eqeq "root above the current directory"
    [
      "ba5ad896ebd37521d1c548b334317c5fb1792ea6c7e94aabd73fa203d8e899d55fc9cb471567cf5b9948b40799e087d913f84a6eadf1e85ee3c619af055b009d_0";
    ]
    ~chdir:"targets/basic" ~config:"../../rules/eqeq.yaml"
    ~roots:(fun (_ : Fpath.t) -> [ "../basic" ]);
  (* A finding of a file added after the baseline commit gets the same id
     whether or not the scan is limited to what changed since. *)
  let new_target : (string * string) list =
    [ ("targets/basic/new.py", stupid_py_content) ]
  in
  let new_id : string =
    "618629a708295579efc9cb5cd5bed4ea2dcd9abadee1f78d6e3b0aeea31536ecc720f30d085d8a2a9e055ebd4a91af591d89397f104aaea5ebefdd5746157620_0"
  in
  eqeq "a finding added on top of the baseline commit" [ new_id; stupid_id ]
    ~added:new_target ~roots:(fun (_ : Fpath.t) -> [ "targets/basic" ]);
  eqeq "the same finding under --baseline-commit" [ new_id ] ~added:new_target
    ~extra_args:[ "--baseline-commit"; "HEAD~1" ]
    ~roots:(fun (_ : Fpath.t) -> [ "targets/basic" ])

(* Match-based ids survive changes of formatting and of the code an
 * ellipsis spans, and change with the matched code and the metavariable
 * contents. Both versions of a target are scanned at the same path, as the
 * path is part of the id. *)

let formatting_change_rule_content =
  {|
rules:
  - id: formatting-change
    patterns:
      - pattern: $X = 1+1;... $X = 2+2;
    message: "useless comparison"
    languages: [c]
    severity: ERROR
|}

let operator_change_rule_content =
  {|
rules:
  - id: operator-change
    pattern-either:
      - pattern: $Y = 1+1
      - pattern: $X = 2+2
    message: "useless"
    languages: [c]
    severity: ERROR
|}

let classic_taint_rule_content =
  {|
rules:
  - id: classic
    mode: taint
    pattern-sources:
      - pattern: source(...)
      - pattern: source1(...)
    pattern-sinks:
      - pattern: sink(...)
      - pattern: sink1(...)
      - pattern: eval(...)
    pattern-sanitizers:
      - pattern: sanitize(...)
      - pattern: sanitize1(...)
    message: A user input source() went into a dangerous sink()
    languages: [python, javascript]
    severity: WARNING
|}

(* (name, rule, target extension, before, after, the id changes) *)
let id_change_cases =
  [
    ( "formatting",
      formatting_change_rule_content,
      "c",
      "int main(){ int x = 0; x = 1+1; x = 2+2; }\n",
      "int main() {\n  int x = 0;\n  x = 1 + 1;\n  x = 2 + 2;\n}\n",
      false );
    ( "code spanned by an ellipsis",
      formatting_change_rule_content,
      "c",
      {|int main() {
  int x = 0;
  x = 1 + 1;
  int useless_var = 1;
  if(1==1){
    //...
  }
  x = 2 + 2;
}
|},
      {|int main() {
  int x = 0;
  x = 1 + 1;
  int useless_var = 1;
  if(1==1){
    //...
  }
  if (1 == 1) {
    if (1 == 1) {
      //...
      if (1 == 1) {
        //...
      }
    }
    //...
  }
  x = 2 + 2;
}
|},
      false );
    ( "other source and sink of the same taint rule",
      classic_taint_rule_content,
      "py",
      "a = source()\nb = a\nsink(b)\n",
      "a = source1()\nb = a\nsink1(b)\n",
      false );
    ( "other pattern of a pattern-either",
      operator_change_rule_content,
      "c",
      "int main() {\n  int x = 0;\n  x = 1 + 1;\n}\n",
      "int main() {\n  int x = 0;\n  x = 2 + 2;\n}\n",
      true );
    ( "metavariable content",
      formatting_change_rule_content,
      "c",
      "int main() {\n  int x = 0;\n  x = 1 + 1;\n  x = 2 + 2;\n}\n",
      "int main() {\n  int y = 0;\n  y = 1 + 1;\n  y = 2 + 2;\n}\n",
      true );
  ]

let test_id_change (caps : Scan_subcommand.caps) () =
  id_change_cases
  |> List.iter (fun (name, rule, ext, before, after, changes) ->
         let fingerprint (target : string) : string =
           match
             fingerprints_of_scan caps ~rule_path:"rules.yaml" ~rule
               ~targets:[ ("targets/match_based_id." ^ ext, target) ]
               ()
           with
           | [ (_, _, fingerprint) ] -> fingerprint
           | _ -> failwith (name ^ ": expected exactly one finding")
         in
         Alcotest.(check bool)
           name changes
           (not (String.equal (fingerprint before) (fingerprint after))))

(*****************************************************************************)
(* Text output *)
(*****************************************************************************)

let two_rules_same_message_content =
  {|
rules:
  - id: rule1
    pattern: print(...)
    message: Same message as other rule.
    languages: [python]
    severity: ERROR
  - id: rule2
    pattern: print(...)
    message: Same message as other rule.
    languages: [python]
    severity: ERROR
|}

let autofix_rules_content =
  {|
rules:
  - id: use-dict-get
    patterns:
      - pattern: $DICT[$KEY]
    fix: |
      $DICT.get(
        $KEY)
    message: Use `.get()` method to avoid a KeyNotFound error
    languages: [python]
    severity: ERROR
  - id: no-debug
    pattern: debug(...)
    fix: ""
    message: Remove the debug call
    languages: [python]
    severity: WARNING
|}

let autofix_py_content = {|inputs = {}
x = inputs["key"]
debug(x)
|}

(* longer than the width the text output wraps at *)
let long_word = String.make 70 'a'

let long_rule_id_content =
  spf
    {|
rules:
  - id: rule-%s
    pattern: $X == $X
    message: A message with a long word %s in it.
    severity: WARNING
    languages: [python]
|}
    long_word long_word

let long_line_py_content =
  spf {|print("id = 1 AND %s = TRUE" == "id = 1 AND %s = TRUE")
|} long_word
    long_word

(* the times of the --time summary *)
let mask_times =
  Testo.mask_pcre_pattern ~replace:(fun _ -> "x.xxx") {|[0-9]+\.[0-9]+|}

(* --time: the JSON carries the times of the command and of the rule
   parsing next to the engine's *)
let test_time_json (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", stupid_py_content);
        ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let exit_code, stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--json"; "--time";
                        "--config"; "rules.yml";
                      |]))
          in
          Exit_code.Check.ok exit_code;
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          match out.time with
          | None -> Alcotest.fail "no time field"
          | Some time ->
              Alcotest.(check (list string))
                "the times of the command"
                [ "config_time"; "core_time"; "ignores_time"; "total_time" ]
                (List_.map fst time.profiling_times);
              Alcotest.(check bool)
                "the rules were parsed" true
                (time.rules_parse_time > 0.0);
              match time.targets with
              | [ target ] ->
                  Alcotest.(check string)
                    "the target" "stupid.py"
                    (Fpath.to_string target.path);
                  Alcotest.(check (list string))
                    "the rule that ran on it, with its matching time"
                    [ "eqeq-bad" ]
                    (target.match_times
                    |> List_.filter_map
                         (fun ((id : Rule_ID.t), (match_time : float)) ->
                           if match_time > 0.0 then Some (Rule_ID.to_string id)
                           else None));
                  Alcotest.(check bool)
                    "the target was parsed" true (target.parse_time > 0.0);
                  Alcotest.(check bool)
                    "the run covers parsing and matching" true
                    (target.run_time >= target.parse_time)
              | targets ->
                  Alcotest.fail
                    (spf "expected one target, got %d" (List.length targets))))

(* --time reports the times of a scan that found nothing, as the Python
 * wrapper did: the field is about the run, not about the findings. *)
let test_time_json_no_findings (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("nothing.py", "x = 1\n");
        ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let exit_code, stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--json"; "--time";
                        "--config"; "rules.yml";
                      |]))
          in
          Exit_code.Check.ok exit_code;
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          Alcotest.(check int) "no finding" 0 (List.length out.results);
          match out.time with
          | None -> Alcotest.fail "no time field"
          | Some time ->
              Alcotest.(check (list string))
                "the times of the command"
                [ "config_time"; "core_time"; "ignores_time"; "total_time" ]
                (List_.map fst time.profiling_times)))

(*****************************************************************************)
(* Text taken from a target that is not UTF-8 *)
(*****************************************************************************)
(* Nothing makes a target UTF-8, but every output format has to be: the
 * bytes that cannot be decoded become U+FFFD, as they did in pysemgrep,
 * which read its targets with errors="replace".
 *)
let latin1_rule_content =
  {|
rules:
  - id: find-eval
    pattern: eval($X)
    fix: safe_eval($X)
    message: found
    languages: [python]
    severity: WARNING
|}

(* 0xff, 0xfe and 0xe9 are not valid UTF-8; each becomes one U+FFFD *)
let latin1_py_content : string = "eval(\"\xff\xfe caf\xe9\") # bad\n"
let replacement : string = "\xef\xbf\xbd"

let test_invalid_utf8 (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", latin1_rule_content);
          F.File ("badline.py", latin1_py_content);
        ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let exit_code, stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--json";
                        "--config"; "rules.yml"; "badline.py";
                      |]))
          in
          Exit_code.Check.ok exit_code;
          Alcotest.(check string)
            "the output is valid UTF-8" stdout_output
            (Utf8.sanitize stdout_output);
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          match out.results with
          | [ m ] ->
              Alcotest.(check string)
                "the matched line"
                (spf "eval(\"%s%s caf%s\") # bad" replacement replacement
                   replacement)
                m.extra.lines;
              Alcotest.(check (option string))
                "the autofix"
                (Some
                   (spf "safe_eval(\"%s%s caf%s\")" replacement replacement
                      replacement))
                m.extra.fix
          | results ->
              Alcotest.fail
                (spf "expected one finding, got %d" (List.length results))))

(* An error entry quotes text of the target too: a parse error names what it
 * choked on, and the whole document is undecodable when those bytes reach
 * it raw. *)
let latin1_syntax_error_content : string = "x = '\xff\xfe'\nbad_\xff == bad_\xff\n"

let test_invalid_utf8_in_error (caps : Scan_subcommand.caps) () =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", latin1_rule_content);
          F.File ("badsyntax.py", latin1_syntax_error_content);
        ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let (_ : Exit_code.t), stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      [|
                        "opengrep-scan"; "--json";
                        "--config"; "rules.yml"; "badsyntax.py";
                      |]))
          in
          Alcotest.(check string)
            "the output is valid UTF-8" stdout_output
            (Utf8.sanitize stdout_output);
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          match out.errors with
          | [ e ] ->
              Alcotest.(check bool)
                "the parse error quotes replacement characters" true
                (String_.contains
                   ~term:(spf "bad_%s == bad_%s" replacement replacement)
                   (Option.value ~default:"" e.message))
          | errors ->
              Alcotest.fail
                (spf "expected one error, got %d" (List.length errors))))

(*****************************************************************************)
(* Severities that never run *)
(*****************************************************************************)

let inventory_rule_content =
  {|
rules:
  - id: inventory
    pattern: print(...)
    message: inventory
    languages: [python]
    severity: INVENTORY
|}

let mixed_severities_rule_content =
  {|
rules:
  - id: shown
    pattern: print(...)
    message: shown
    languages: [python]
    severity: ERROR
  - id: inventory
    pattern: print(...)
    message: inventory
    languages: [python]
    severity: INVENTORY
  - id: experiment
    pattern: print(...)
    message: experiment
    languages: [python]
    severity: EXPERIMENT
|}

(* the check ids of the findings of a --json scan and its exit code *)
(* the JSON document of a scan of target.py with the rules given *)
let json_scan_output (caps : Scan_subcommand.caps) ~(rule : string)
    ~(target : string) (extra_args : string list) :
    Semgrep_output_v1_t.cli_output * Exit_code.t =
  with_env_app_token (fun () ->
      let repo_files =
        [ F.File ("rules.yml", rule); F.File ("target.py", target) ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let exit_code, stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      (Array.of_list
                         ([ "opengrep-scan"; "--json"; "--config"; "rules.yml" ]
                         @ extra_args @ [ "target.py" ]))))
          in
          (Semgrep_output_v1_j.cli_output_of_string stdout_output, exit_code)))

(* the ids of the findings of such a scan *)
let json_scan (caps : Scan_subcommand.caps) ~(rule : string) ~(target : string)
    (extra_args : string list) : string list * Exit_code.t =
  let out, exit_code = json_scan_output caps ~rule ~target extra_args in
  ( out.results
    |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
           Rule_ID.to_string m.check_id),
    exit_code )

let test_inventory_and_experiment_rules_never_run
    (caps : Scan_subcommand.caps) () =
  let target = "print(1)\n" in
  let check_ids, exit_code =
    json_scan caps ~rule:mixed_severities_rule_content ~target [ "--error" ]
  in
  Exit_code.Check.findings exit_code;
  Alcotest.(check (list string)) "only the ERROR rule ran" [ "shown" ] check_ids;
  (* a config made only of such rules is valid, finds nothing, and its
     target is still listed as scanned; python: test_omit_inventory *)
  let out, exit_code =
    json_scan_output caps ~rule:inventory_rule_content ~target [ "--error" ]
  in
  Exit_code.Check.ok exit_code;
  Alcotest.(check (list string)) "no findings" [] (out.results |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) -> Rule_ID.to_string m.check_id));
  Alcotest.(check (list string))
    "the target was scanned" [ "target.py" ]
    (out.paths.scanned |> List_.map Fpath.to_string)

(*****************************************************************************)
(* Rule errors *)
(*****************************************************************************)
(* A rule that cannot be loaded is reported in the JSON errors with the
 * type and code of the error, which is also the exit code of the scan.
 *)

let unknown_language_rule_content =
  {|
rules:
  - id: arg-reassign
    pattern: $X = 1
    message: "$X is being assigned to one"
    languages: [intercal]
    severity: WARNING
|}

(* a 'pattern' has no semantic meaning for a regex-only rule *)
let pattern_in_regex_rule_content =
  {|
rules:
  - id: bad
    message: cannot use 'pattern' with language 'regex'
    languages: [regex]
    severity: WARNING
    patterns:
      - pattern: $X
|}

let invalid_pattern_rule_content =
  {|
rules:
  - id: bad-pat
    pattern: "("
    message: cannot be parsed
    languages: [python]
    severity: WARNING
|}

(* the (type, code, rule id) of the JSON errors of the scan and its exit
 * code; the rule is passed with --config, or with -e when it is None *)
let json_errors (caps : Scan_subcommand.caps) ~(rule : string option)
    (extra_args : string list) : (string * int * string option) list * Exit_code.t
    =
  with_env_app_token (fun () ->
      let rule_files, config_args =
        match rule with
        | Some rule -> ([ F.File ("rules.yml", rule) ], [ "--config"; "rules.yml" ])
        | None -> ([], [])
      in
      let repo_files = rule_files @ [ F.File ("target.py", stupid_py_content) ] in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let exit_code, stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      (Array.of_list
                         ([ "opengrep-scan"; "--json" ]
                         @ config_args @ extra_args @ [ "target.py" ]))))
          in
          let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
          ( out.errors
            |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
                   ( Error.string_of_error_type e.type_,
                     e.code,
                     Option.map Rule_ID.to_string e.rule_id )),
            exit_code )))

let test_rule_errors (caps : Scan_subcommand.caps) () =
  let check name ~rule extra_args expected_errors
      (expected_exit : Exit_code.t -> unit) =
    let errors, exit_code = json_errors caps ~rule extra_args in
    Alcotest.(check (list (triple string int (option string))))
      name expected_errors errors;
    expected_exit exit_code
  in
  (* The run aborts on the configuration with the code of its last error of
     severity Error, which pysemgrep gave only to an unknown language and to
     a pattern that does not parse: it raised MISSING_CONFIG_EXIT_CODE over
     every other kind of configuration error. The code of each entry names
     the kind. *)
  check "unknown language" ~rule:(Some unknown_language_rule_content) []
    [ ("Unknown language", 8, Some "arg-reassign") ]
    Exit_code.Check.invalid_language;
  check "pattern in a regex rule" ~rule:(Some pattern_in_regex_rule_content) []
    [ ("Invalid rule schema", 4, Some "bad") ]
    Exit_code.Check.missing_config;
  check "invalid pattern in a rule" ~rule:(Some invalid_pattern_rule_content) []
    [ ("Rule parse error", 2, Some "bad-pat") ]
    Exit_code.Check.fatal;
  check "invalid -e pattern" ~rule:None [ "-e"; "("; "-l"; "python" ]
    [ ("Rule parse error", 2, Some "-") ]
    Exit_code.Check.fatal

(*****************************************************************************)
(* nosem with an invalid or unknown rule id *)
(*****************************************************************************)
(* A 'nosem' comment whose id is not a valid rule id, or matches no rule,
 * suppresses nothing. Under --strict, each such comment is a warning in the
 * errors and the file counts as partially analysed; without it, the scan
 * reports nothing about them. python: test_nosem_rule__invalid_id
 *)

let nosem_rule_content =
  {|
rules:
  - id: test-nosem
    message: test-nosem-message
    severity: WARNING
    languages: [javascript]
    pattern: test_nosem_func(...)
|}

(* the scan of tests/nosemgrep/nosem_invalid_id.js: its exit code, and its
 * stdout when captured (for the JSON), "" otherwise (for a snapshot) *)
let scan_nosem_invalid_id (caps : Scan_subcommand.caps) ~(capture_stdout : bool)
    (format_args : string list) : Exit_code.t * string =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", nosem_rule_content);
          F.File
            ( "nosem_invalid_id.js",
              UFile.read_file (Fpath.v "tests/nosemgrep/nosem_invalid_id.js") );
        ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let scan () : Exit_code.t =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list
                     ([ "opengrep-scan"; "--config"; "rules.yml" ]
                     @ format_args @ [ "nosem_invalid_id.js" ])))
          in
          if capture_stdout then Testo.with_capture stdout scan
          else (scan (), "")))

let test_nosem_invalid_id_json (caps : Scan_subcommand.caps) () =
  let errors_of (format_args : string list) :
      (string * Fpath.t option) list * string list * Exit_code.t =
    let exit_code, stdout_output =
      scan_nosem_invalid_id caps ~capture_stdout:true format_args
    in
    let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
    ( out.errors
      |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
             (Error.string_of_error_type e.type_, e.path)),
      out.results
      |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) ->
             Int.to_string m.start.line),
      exit_code )
  in
  let path = Some (Fpath.v "nosem_invalid_id.js") in
  let errors, lines, exit_code = errors_of [ "--json"; "--strict" ] in
  Exit_code.Check.fatal exit_code;
  Alcotest.(check (list string)) "the findings, none suppressed"
    [ "2"; "6"; "12" ] lines;
  Alcotest.(check (list (pair string (option (testable Fpath.pp Fpath.equal)))))
    "one warning per unknown or invalid id with --strict"
    [
      ("SemgrepWarning", path); ("SemgrepWarning", path); ("SemgrepWarning", path);
    ]
    errors;
  let errors, lines, exit_code = errors_of [ "--json" ] in
  (* WARNING findings do not fail the scan without --error *)
  Exit_code.Check.ok exit_code;
  Alcotest.(check (list string)) "the same findings" [ "2"; "6"; "12" ] lines;
  Alcotest.(check int) "no warning without --strict" 0 (List.length errors)

(* the text output with --strict, with the partially analysed summary line *)
let test_nosem_invalid_id_text (caps : Scan_subcommand.caps) () =
  let exit_code, _no_stdout =
    scan_nosem_invalid_id caps ~capture_stdout:false [ "--strict" ]
  in
  Exit_code.Check.fatal exit_code

(*****************************************************************************)
(* Log file *)
(*****************************************************************************)
(* $OPENGREP_LOG_FILE (or $SEMGREP_LOG_FILE) gets a copy of the logs at the
 * level of stderr; its directory is created. python: test_last_log_exists
 *)
let scan_for_log_file (caps : Scan_subcommand.caps) (extra_args : string list) :
    Exit_code.t =
  let exit_code, _stdout =
    Testo.with_capture stdout (fun () ->
        without_settings (fun () ->
            Scan_subcommand.main caps
              (Array.of_list
                 ([
                    "opengrep-scan";
                    "--json";
                    "--config";
                    "rules.yml";
                  ]
                 @ extra_args @ [ "stupid.py" ]))))
  in
  exit_code

let with_log_file_repo (f : Fpath.t -> unit) : unit =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", stupid_py_content);
        ]
      in
      Testutil_git.with_git_repo repo_files f)

let test_log_file (caps : Scan_subcommand.caps) () =
  with_log_file_repo (fun (cwd : Fpath.t) ->
      let log_file = Fpath.(cwd / "logs" / "nested" / "opengrep.log") in
      Semgrep_envvars.with_envvar "OPENGREP_LOG_FILE"
        (Fpath.to_string log_file)
        (fun () -> ignore (scan_for_log_file caps [ "--verbose" ]));
      let contents = UFile.read_file log_file in
      Alcotest.(check bool)
        "info records with --verbose" true
        (String_.contains ~term:"[INFO]" contents);
      Alcotest.(check bool)
        "no debug records with --verbose" false
        (String_.contains ~term:"[DEBUG]" contents);
      (* the file is truncated by the next run, at the default level *)
      Semgrep_envvars.with_envvar "SEMGREP_LOG_FILE" (Fpath.to_string log_file)
        (fun () -> ignore (scan_for_log_file caps []));
      let contents = UFile.read_file log_file in
      Alcotest.(check bool)
        "no info records at the default level" false
        (String_.contains ~term:"[INFO]" contents))

(* A log file that cannot be created is a diagnostic that is lost, not a scan
 * that fails. *)
let test_log_file_unwritable (caps : Scan_subcommand.caps) () =
  with_log_file_repo (fun (cwd : Fpath.t) ->
      (* stupid.py is a regular file, so it cannot hold a directory *)
      let log_file = Fpath.(cwd / "stupid.py" / "opengrep.log") in
      Semgrep_envvars.with_envvar "OPENGREP_LOG_FILE"
        (Fpath.to_string log_file)
        (fun () -> Exit_code.Check.ok (scan_for_log_file caps []));
      Alcotest.(check bool)
        "no log file was created" false
        (Sys.file_exists (Fpath.to_string log_file)))


(*****************************************************************************)
(* Process limits *)
(*****************************************************************************)
(* --timeout, --timeout-threshold and --max-memory on the rules and targets
 * of tests/process_limits, whose rules time out on open_redirect.py.
 * python: test_process_limits.py
 *)

let process_limits_root : Fpath.t = Fpath.v "tests/process_limits"

(* the scan of the files of tests/process_limits copied into a temp repo;
 * the JSON errors (type, rule id) and the exit code when captured, else the
 * output on stdout and stderr for a snapshot *)
let scan_process_limits (caps : Scan_subcommand.caps) ~(capture_stdout : bool)
    (args : string list) : (string * string option) list * Exit_code.t =
  let read (rel : string) : string =
    UFile.read_file Fpath.(process_limits_root // v rel)
  in
  let repo_files =
    [
      F.Dir
        ( "rules",
          [
            F.File ("long.yaml", read "rules/long.yaml");
            F.File ("multiple-long.yaml", read "rules/multiple-long.yaml");
          ] );
      F.Dir
        ( "targets",
          [
            F.File ("open_redirect.py", read "targets/open_redirect.py");
            F.File ("gnu-lgplv2.txt", read "targets/gnu-lgplv2.txt");
          ] );
    ]
  in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let scan () : Exit_code.t =
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list ([ "opengrep-scan"; "-j"; "1" ] @ args)))
          in
          if capture_stdout then
            let exit_code, stdout_output = Testo.with_capture stdout scan in
            let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
            ( out.errors
              |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
                     ( Error.string_of_error_type e.type_,
                       Option.map Rule_ID.to_string e.rule_id )),
              exit_code )
          else ([], scan ())))

let test_process_limits_json (caps : Scan_subcommand.caps) () =
  let check name (args : string list) expected =
    let errors, exit_code = scan_process_limits caps ~capture_stdout:true args in
    Exit_code.Check.ok exit_code;
    Alcotest.(check (list (pair string (option string)))) name expected errors
  in
  let multiple_long = [ "--json"; "--timeout"; "1"; "--config"; "rules/multiple-long.yaml"; "targets/open_redirect.py" ] in
  (* the rules run in the order of the file: the threshold stops the file
     after the first ones *)
  check "timeout threshold 1"
    ([ "--timeout-threshold"; "1" ] @ multiple_long)
    [ ("Timeout", Some "rules.forcetimeout") ];
  check "timeout threshold 2"
    ([ "--timeout-threshold"; "2" ] @ multiple_long)
    [ ("Timeout", Some "rules.forcetimeout"); ("Timeout", Some "rules.forcetimeout2") ];
  check "spacegrep timeout"
    [ "--json"; "--timeout"; "1"; "-l"; "generic"; "-e"; "$A ... $B ... $C ... Frob ... Yoyodyne"; "targets/gnu-lgplv2.txt" ]
    [ ("Timeout", Some "-") ];
  (* the limit strikes when memprof samples an allocation: during the
     parsing of the target, with no rule to attribute the error to, or
     while the rule runs *)
  let errors, exit_code =
    scan_process_limits caps ~capture_stdout:true
      [ "--json"; "--max-memory"; "1"; "--config"; "rules/long.yaml"; "targets/open_redirect.py" ]
  in
  Exit_code.Check.ok exit_code;
  Alcotest.(check (list string)) "max memory: the error" [ "Out of memory" ]
    (List_.map fst errors);
  Alcotest.(check bool) "max memory: the rule, if any" true
    (List.for_all
       (fun (_type, rule_id) ->
         match rule_id with
         | None
         | Some "rules.forcetimeout" ->
             true
         | Some _ -> false)
       errors)

(* $SEMGREP_TIMEOUT and its $OPENGREP_TIMEOUT alias set --timeout; the flag
 * wins over both, and the alias wins over the legacy name.
 * python: scan.py declared envvar="SEMGREP_TIMEOUT" on --timeout.
 * The spacegrep pattern below needs about forty seconds on this target, so a
 * one-second limit that was honoured reports a timeout at once, and a limit
 * that was not honoured shows up as the absence of the error.
 *)
let test_timeout_env (caps : Scan_subcommand.caps) () =
  let slow_scan (args : string list) : string list =
    let errors, exit_code =
      scan_process_limits caps ~capture_stdout:true
        ([
           "--json"; "-l"; "generic"; "-e";
           "$A ... $B ... $C ... Frob ... Yoyodyne";
         ]
        @ args
        @ [ "targets/gnu-lgplv2.txt" ])
    in
    Exit_code.Check.ok exit_code;
    List_.map fst errors
  in
  let check (name : string) (vars : (string * string) list)
      (args : string list) : unit =
    let run () =
      Alcotest.(check (list string)) name [ "Timeout" ] (slow_scan args)
    in
    List.fold_right
      (fun ((var : string), (value : string)) (k : unit -> unit) () ->
        Semgrep_envvars.with_envvar var value k)
      vars run ()
  in
  check "SEMGREP_TIMEOUT is honoured" [ ("SEMGREP_TIMEOUT", "1") ] [];
  check "OPENGREP_TIMEOUT is honoured" [ ("OPENGREP_TIMEOUT", "1") ] [];
  check "--timeout wins over the variable"
    [ ("SEMGREP_TIMEOUT", "600") ]
    [ "--timeout"; "1" ];
  check "OPENGREP_TIMEOUT wins over SEMGREP_TIMEOUT"
    [ ("SEMGREP_TIMEOUT", "600"); ("OPENGREP_TIMEOUT", "1") ]
    []

(* Opengrep has no version check, so the variable pysemgrep validated is
 * ignored rather than failing the scan on a value it cannot read. *)
let test_version_check_env_ignored (caps : Scan_subcommand.caps) () =
  with_log_file_repo (fun (_cwd : Fpath.t) ->
      [ "SEMGREP_ENABLE_VERSION_CHECK"; "OPENGREP_ENABLE_VERSION_CHECK" ]
      |> List.iter (fun (var : string) ->
             Semgrep_envvars.with_envvar var "notabool" (fun () ->
                 Exit_code.Check.ok (scan_for_log_file caps []))))

(* the text output: the timeout warning, the stopped file and the verbose
   listing of the partially analysed file with its rule *)
let test_process_limits_text (caps : Scan_subcommand.caps) () =
  let _no_errors, exit_code =
    scan_process_limits caps ~capture_stdout:false
      [ "--verbose"; "--timeout"; "1"; "--timeout-threshold"; "1"; "--config"; "rules/multiple-long.yaml"; "targets/open_redirect.py" ]
  in
  Exit_code.Check.ok exit_code

(*****************************************************************************)
(* YAML block scalars *)
(*****************************************************************************)
(* The findings of key: $VALUE on tests/yaml/target.yaml, whose values are
 * block scalars: the lines of a finding end at its last non-blank
 * character, the message is the metavariable content and the content
 * spans exactly its offsets. python: test_yaml_metavariables and
 * test_quiet_mode_has_empty_stderr
 *)
let yaml_fixtures_root : Fpath.t = Fpath.v "tests/yaml"

let read_yaml_fixture (rel : string) : string =
  UFile.read_file Fpath.(yaml_fixtures_root / rel)

let with_yaml_repo ~(target : string) ~(target_content : string)
    (f : unit -> 'a) : 'a =
  let repo_files =
    [
      F.File ("yaml_key.yaml", read_yaml_fixture "yaml_key.yaml");
      F.File (target, target_content);
    ]
  in
  with_env_app_token (fun () ->
      Testutil_git.with_git_repo repo_files (fun _cwd -> f ()))

let scan_yaml (caps : Scan_subcommand.caps) ~(target : string)
    (args : string list) : Exit_code.t =
  without_settings (fun () ->
      Scan_subcommand.main caps
        (Array.of_list
           ([ "opengrep-scan"; "--json"; "--config"; "yaml_key.yaml" ]
           @ args @ [ target ])))

let scan_yaml_target (caps : Scan_subcommand.caps) (args : string list) :
    Exit_code.t * string * string =
  with_yaml_repo ~target:"target.yaml"
    ~target_content:(read_yaml_fixture "target.yaml") (fun () ->
      let (exit_code, stdout_output), stderr_output =
        Testo.with_capture stderr (fun () ->
            Testo.with_capture stdout (fun () ->
                scan_yaml caps ~target:"target.yaml" args))
      in
      (exit_code, stdout_output, stderr_output))

let test_yaml_block_scalars (caps : Scan_subcommand.caps) () =
  let exit_code, stdout_output, _stderr = scan_yaml_target caps [] in
  Exit_code.Check.ok exit_code;
  let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
  Alcotest.(check (list string))
    "the lines of each finding"
    [
      {|- key: "one"|};
      {|- key: 'two'|};
      "- key: |\n    three";
      "- key: |\n   four";
      "- key: |       \n    fi\n\n    ve";
      "- key: |\n    si\n\n      x";
      "- key: >\n    seven";
      "- key: >\n    eig\n\n    ht";
    ]
    (out.results |> List_.map (fun (m : Semgrep_output_v1_t.cli_match) -> m.extra.lines));
  out.results
  |> List.iter (fun (m : Semgrep_output_v1_t.cli_match) ->
         let (value : Semgrep_output_v1_t.metavar_value) =
           match m.extra.metavars with
           | Some metavars -> List.assoc "$VALUE" metavars
           | None -> Alcotest.fail "no metavariables in the finding"
         in
         let content = value.abstract_content in
         Alcotest.(check string) "the message is the value" (content ^ "\n")
           m.extra.message;
         Alcotest.(check int) "the value spans its offsets"
           (value.end_.offset - value.start.offset)
           (String.length content))

(* --quiet prints nothing on stderr, so that the JSON is usable where the
   two streams are mixed *)
let test_quiet_json (caps : Scan_subcommand.caps) () =
  let exit_code, stdout_output, stderr_output =
    scan_yaml_target caps [ "--quiet" ]
  in
  Exit_code.Check.ok exit_code;
  Alcotest.(check string) "empty stderr" "" stderr_output;
  ignore (Semgrep_output_v1_j.cli_output_of_string stdout_output)

(*****************************************************************************)
(* YAML alias expansion *)
(*****************************************************************************)

let aliased_target (anchored : string) (uses : int) : string =
  String.concat "\n"
    (("x-shared: &shared " ^ anchored)
    :: "x-uses:"
    :: List.init uses (fun (_ : int) -> "  - *shared"))
  ^ "\n"

let test_yaml_alias_expansion (caps : Scan_subcommand.caps) (target : string)
    (target_content : string) () =
  with_yaml_repo ~target ~target_content (fun () ->
      let exit_code = scan_yaml caps ~target [] in
      UCommon.pr (spf "exit code: %d" (Exit_code.to_int exit_code)))

(*****************************************************************************)
(* Missing scanning roots *)
(*****************************************************************************)

(* the scan of the roots, with a rule and one existing target; the JSON on
 * stdout and the exit code *)
let scan_roots (caps : Scan_subcommand.caps) ~(format_args : string list)
    (roots : string list) : string * Exit_code.t =
  with_env_app_token (fun () ->
      let repo_files =
        [
          F.File ("rules.yml", eqeq_basic_content);
          F.File ("stupid.py", stupid_py_content);
        ]
      in
      Testutil_git.with_git_repo repo_files (fun _cwd ->
          let exit_code, stdout_output =
            Testo.with_capture stdout (fun () ->
                without_settings (fun () ->
                    Scan_subcommand.main caps
                      (Array.of_list
                         ([ "opengrep-scan"; "--config"; "rules.yml" ]
                         @ format_args @ roots))))
          in
          (stdout_output, exit_code)))

let test_missing_roots_json (caps : Scan_subcommand.caps) () =
  let stdout_output, exit_code =
    scan_roots caps ~format_args:[ "--json" ] [ "nope.py"; "stupid.py"; "nope/" ]
  in
  Exit_code.Check.fatal exit_code;
  let out = Semgrep_output_v1_j.cli_output_of_string stdout_output in
  Alcotest.(check (list string))
    "one fatal error per missing root"
    [
      "2 `Error Semgrep_output_v1_t.SemgrepError File not found: nope.py";
      (* the trailing slash of the root is not part of the path, and the
         Python wrapper dropped it from this message too *)
      "2 `Error Semgrep_output_v1_t.SemgrepError File not found: nope";
    ]
    (out.errors
    |> List_.map (fun (e : Semgrep_output_v1_t.cli_error) ->
           spf "%d %s %s %s" e.code
             (Semgrep_output_v1_t.show_error_severity e.level)
             (Semgrep_output_v1_t.show_error_type e.type_)
             (e.message ||| "<no message>")));
  Alcotest.(check int) "no results" 0 (List.length out.results);
  Alcotest.(check (list string)) "nothing scanned" [] (out.paths.scanned |> List_.map Fpath.to_string)

let test_missing_roots_text (caps : Scan_subcommand.caps) () =
  match scan_roots caps ~format_args:[] [ "nope.py"; "stupid.py" ] with
  | exception Error.Semgrep_error (msg, Some exit_code) ->
      Exit_code.Check.fatal exit_code;
      Alcotest.(check string) "the error message" "File not found: nope.py" msg
  | _ -> Alcotest.fail "expected the scan to abort"

let test_missing_roots_test_mode (caps : Scan_subcommand.caps) () =
  match scan_roots caps ~format_args:[ "--test" ] [ "stupid.py"; "nope.py" ] with
  | exception Error.Semgrep_error (msg, None) ->
      Alcotest.(check string) "the error message" "File not found: nope.py" msg
  | _ -> Alcotest.fail "expected the test run to abort"

(*****************************************************************************)
(* A dataflow trace through a call *)
(*****************************************************************************)

(* A function that the taint goes through, in by its parameter and out by
   its return, between the source and the sink. *)
let through_call_rule =
  {|
rules:
  - id: through-call
    mode: taint
    options:
      taint_intrafile: true
    pattern-sources:
      - pattern: source()
    pattern-sinks:
      - pattern: sink(...)
    message: "tainted data reaches a sink"
    languages: [python]
    severity: ERROR
|}

let through_call_py =
  {|def pass_taint(x):
    y = x
    return y

def go():
    a = source()
    b = pass_taint(a)
    sink(b)
|}

let scan_files_with_traces (caps : Scan_subcommand.caps) ~(rule : string)
    ~(files : F.t list) (args : string list) : string =
  Testutil_git.with_git_repo
    (F.File ("rules.yml", rule) :: files)
    (fun _cwd ->
      let exit_code, output =
        Testo.with_capture stdout (fun () ->
            without_settings (fun () ->
                Scan_subcommand.main caps
                  (Array.of_list
                     ([
                        "opengrep-scan"; "--experimental"; "--config";
                        "rules.yml"; "--dataflow-traces";
                      ]
                     @ args))))
      in
      Exit_code.Check.ok exit_code;
      output)

let scan_with_traces (caps : Scan_subcommand.caps) ~(target : string)
    (args : string list) : string =
  scan_files_with_traces caps ~rule:through_call_rule
    ~files:[ F.File ("t.py", target) ]
    args

let scan_through_call (caps : Scan_subcommand.caps) (args : string list) :
    string =
  scan_with_traces caps ~target:through_call_py args

let kind : Semgrep_output_v1_t.match_dataflow_step_kind Alcotest.testable =
  Alcotest.testable Semgrep_output_v1_t.pp_match_dataflow_step_kind
    (fun (a : Semgrep_output_v1_t.match_dataflow_step_kind) b ->
      Int.equal (Semgrep_output_v1_t.compare_match_dataflow_step_kind a b) 0)

(* a step of a trace: its depth in the tree, its kind, its content and its
   line *)
type flat_step =
  int * Semgrep_output_v1_t.match_dataflow_step_kind * string * int

let flat_step : flat_step Alcotest.testable =
  Alcotest.testable
    (fun (ppf : Format.formatter) ((depth, k, content, line) : flat_step) ->
      Format.fprintf ppf "(%d, %a, %S, %d)" depth (Alcotest.pp kind) k content
        line)
    (fun ((d1, k1, c1, l1) : flat_step) ((d2, k2, c2, l2) : flat_step) ->
      Int.equal d1 d2 && Alcotest.equal kind k1 k2 && String.equal c1 c2
      && Int.equal l1 l2)

(* the steps of a trace, each step before the steps under it *)
let rec flat_steps ?(depth = 0) (trace : Semgrep_output_v1_t.match_dataflow_trace)
    : flat_step list =
  trace
  |> List.concat_map (fun (step : Semgrep_output_v1_t.match_dataflow_step) ->
         (depth, step.kind, step.content, step.location.start.line)
         :: flat_steps ~depth:(depth + 1) step.children)

(* The steps of the trace of a finding. *)
let trace_steps (m : Semgrep_output_v1_t.cli_match) : flat_step list =
  match m.extra.dataflow_trace with
  | Some trace -> flat_steps trace
  | None -> []

(* the order in which the taint goes from the source to the sink: the call,
   then under it the parameter, the variables inside and the return, then
   the variable that receives the result *)
let through_call_path : flat_step list =
  [
    (0, Source, "source()", 6);
    (0, Through, "a", 6);
    (0, ThroughCall, "pass_taint", 7);
    (1, Parameter, "x", 1);
    (1, Through, "y", 2);
    (1, Return, "return", 3);
    (0, Through, "b", 7);
    (0, Sink, "sink(b)", 8);
  ]

(* The JSON output carries the trace as a tree of steps, in that order. *)
let test_json_trace_through_call (caps : Scan_subcommand.caps) () =
  let out =
    Semgrep_output_v1_j.cli_output_of_string
      (scan_through_call caps [ "--json" ])
  in
  Alcotest.(check (list (list flat_step)))
    "the steps, in execution order" [ through_call_path ]
    (out.results |> List_.map trace_steps)

(* the line, the nesting level and the kinds of each location of the thread
   flow of the SARIF output of a scan of [target] *)
let sarif_steps (caps : Scan_subcommand.caps) ~(target : string) :
    (int * int * string list) list =
  let open Yojson.Safe.Util in
  Yojson.Safe.from_string (scan_with_traces caps ~target [ "--sarif" ])
  |> member "runs" |> index 0 |> member "results" |> index 0
  |> member "codeFlows" |> index 0 |> member "threadFlows" |> index 0
  |> member "locations" |> to_list
  |> List_.map (fun (step : Yojson.Safe.t) ->
         ( step |> member "location" |> member "physicalLocation"
           |> member "region" |> member "startLine" |> to_int,
           step |> member "nestingLevel" |> to_int,
           match member "kinds" step with
           | `Null -> []
           | kinds -> kinds |> to_list |> List_.map to_string ))

(* The thread flow of the SARIF output is the tree flattened, from the
   source to the sink, with the depth of each step as its level. *)
let test_sarif_trace_through_call (caps : Scan_subcommand.caps) () =
  Alcotest.(check (list (triple int int (list string))))
    "the source, the variables and the sink"
    [
      (6, 0, []);
      (6, 0, []);
      (7, 0, [ "call" ]);
      (1, 1, [ "enter" ]);
      (2, 1, []);
      (3, 1, [ "exit" ]);
      (7, 0, []);
      (8, 0, []);
    ]
    (sarif_steps caps ~target:through_call_py)

(* The source is two calls down, and the sink one call down. *)
let source_and_sink_calls_py =
  {|def deep():
    d = source()
    return d

def read():
    r = deep()
    return r

def run(cmd):
    q = cmd
    sink(q)

def go():
    a = read()
    run(a)
|}

(* Each call is followed by the locations inside the function called, one
   level deeper. *)
let test_sarif_trace_source_and_sink_calls (caps : Scan_subcommand.caps) () =
  Alcotest.(check (list (triple int int (list string))))
    "the calls, the source, the variables and the sink"
    [
      (14, 0, [ "call" ]);
      (6, 1, [ "call" ]);
      (2, 2, []);
      (2, 2, []);
      (3, 2, [ "exit" ]);
      (6, 1, []);
      (7, 1, [ "exit" ]);
      (14, 0, []);
      (15, 0, [ "call" ]);
      (9, 1, [ "enter" ]);
      (10, 1, []);
      (11, 1, []);
    ]
    (sarif_steps caps ~target:source_and_sink_calls_py)

(* The steps of the trace of each finding in the JSON output of a scan of
   [target]. *)
let check_json_trace (caps : Scan_subcommand.caps) ~(target : string)
    (expected : flat_step list) : unit =
  let out =
    Semgrep_output_v1_j.cli_output_of_string
      (scan_with_traces caps ~target [ "--json" ])
  in
  Alcotest.(check (list (list flat_step)))
    "the steps of the trace" [ expected ]
    (out.results |> List_.map trace_steps)

(* The steps inside a call to a function in which the source or the sink
   is are under the call. *)
let test_json_trace_source_and_sink_calls (caps : Scan_subcommand.caps) () =
  check_json_trace caps ~target:source_and_sink_calls_py
    [
      (0, SourceInCall, "read", 14);
      (1, SourceInCall, "deep", 6);
      (2, Source, "source()", 2);
      (2, Through, "d", 2);
      (2, Return, "return", 3);
      (1, Through, "r", 6);
      (1, Return, "return", 7);
      (0, Through, "a", 14);
      (0, SinkInCall, "run", 15);
      (1, Parameter, "cmd", 9);
      (1, Through, "q", 10);
      (1, Sink, "sink(q)", 11);
    ]

(* The taint is returned inside an object. *)
let returned_object_py =
  {|class Box:
    def __init__(self):
        self.k = None

def wrap(x):
    d = Box()
    z = x
    d.k = z
    return d

def go():
    a = source()
    w = wrap(a)
    sink(w.k)
|}

let test_json_trace_returned_object (caps : Scan_subcommand.caps) () =
  check_json_trace caps ~target:returned_object_py
    [
      (0, Source, "source()", 12);
      (0, Through, "a", 12);
      (0, ThroughCall, "wrap", 13);
      (1, Parameter, "x", 5);
      (1, Through, "z", 7);
      (1, Through, "d", 8);
      (1, Return, "return", 9);
      (0, Sink, "sink(w.k)", 14);
    ]

(* The taint is passed to a callback. *)
let callback_py =
  {|def apply(f, x):
    y = x
    z = y
    f(z)

def snk(v):
    sink(v)

def go():
    a = source()
    apply(snk, a)
|}

let test_json_trace_callback (caps : Scan_subcommand.caps) () =
  check_json_trace caps ~target:callback_py
    [
      (0, Source, "source()", 10);
      (0, Through, "a", 10);
      (0, ThroughCall, "apply", 11);
      (1, Parameter, "x", 1);
      (1, Through, "y", 2);
      (1, Through, "z", 3);
      (0, SinkInCall, "f", 4);
      (1, Parameter, "v", 6);
      (1, Sink, "sink(v)", 7);
    ]

(* The source is in a function that returns it inside an object. *)
let returned_source_py =
  {|class Box:
    def __init__(self):
        self.k = None

def make():
    t = source()
    d = Box()
    d.k = t
    return d

def go():
    m = make()
    sink(m.k)
|}

let test_json_trace_returned_source (caps : Scan_subcommand.caps) () =
  check_json_trace caps ~target:returned_source_py
    [
      (0, SourceInCall, "make", 12);
      (1, Source, "source()", 6);
      (1, Through, "t", 6);
      (1, Through, "d", 8);
      (1, Return, "return", 9);
      (0, Sink, "sink(m.k)", 13);
    ]

(* The taint is written to a field of an argument. *)
let field_written_py =
  {|class Box:
    def __init__(self):
        self.k = None

def fill(box, v):
    box.k = v

def go():
    b = source()
    c = Box()
    fill(c, b)
    sink(c.k)
|}

let test_json_trace_field_written (caps : Scan_subcommand.caps) () =
  check_json_trace caps ~target:field_written_py
    [
      (0, Source, "source()", 9);
      (0, Through, "b", 9);
      (0, ThroughCall, "fill", 11);
      (1, Parameter, "v", 5);
      (1, Through, "box", 6);
      (0, Through, "c", 11);
      (0, Sink, "sink(c.k)", 12);
    ]

(* --incremental-output prints each finding as it is found, with its trace
   as the JSON output carries it. *)
let test_incremental_trace_through_call (caps : Scan_subcommand.caps) () =
  let output = scan_through_call caps [ "--incremental-output"; "--json" ] in
  let first_line =
    match String.split_on_char '\n' output with
    | line :: _ -> line
    | [] -> ""
  in
  Alcotest.(check (list flat_step))
    "the steps of the finding printed first" through_call_path
    (trace_steps (Semgrep_output_v1_j.cli_match_of_string first_line))

(* A function in another file that the taint goes through: in an interfile
   scan, the steps inside it carry the path of that file. *)
let test_interfile_json_trace_through_call (caps : Scan_subcommand.caps) () =
  let helper_py = {|def pass_taint(x):
    y = x
    return y
|}
  and main_py =
    {|from helper import pass_taint

def go():
    a = source()
    b = pass_taint(a)
    sink(b)
|}
  in
  let out =
    Semgrep_output_v1_j.cli_output_of_string
      (scan_files_with_traces caps ~rule:taint_interfile_content
         ~files:[ F.File ("helper.py", helper_py); F.File ("main.py", main_py) ]
         [ "--json"; "--enable-interfile" ])
  in
  let steps =
    out.results
    |> List.concat_map (fun (m : Semgrep_output_v1_t.cli_match) ->
           match m.extra.dataflow_trace with
           | Some trace -> Semgrep_output_utils.flat_dataflow_steps trace
           | None -> [])
    |> List_.map (fun (step : Semgrep_output_v1_t.match_dataflow_step) ->
           ( Fpath.to_string step.location.path,
             step.content,
             step.location.start.line ))
  in
  Alcotest.(check (list (triple string string int)))
    "the steps, with their files"
    [
      ("main.py", "source()", 4);
      ("main.py", "a", 4);
      ("main.py", "pass_taint", 5);
      ("helper.py", "x", 1);
      ("helper.py", "y", 2);
      ("helper.py", "return", 3);
      ("main.py", "b", 5);
      ("main.py", "sink(b)", 6);
    ]
    steps

(* The legacy report prints the same variables as one flat step. *)
let test_legacy_trace_through_call (caps : Scan_subcommand.caps) () =
  print_string (scan_through_call caps [])

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let tests (caps : < Scan_subcommand.caps >) =
  Testo.categorize "Osemgrep Scan (e2e)"
    [
      t "basic output" ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output caps);
      t "the JSON dataflow trace of a call that the taint goes through"
        (test_json_trace_through_call caps);
      t "the JSON dataflow trace of calls to the source and the sink"
        (test_json_trace_source_and_sink_calls caps);
      t "the JSON dataflow trace of a call that returns an object"
        (test_json_trace_returned_object caps);
      t "the JSON dataflow trace of a call to a callback"
        (test_json_trace_callback caps);
      t "the JSON dataflow trace of a source returned in an object"
        (test_json_trace_returned_source caps);
      t "the JSON dataflow trace of a call that writes a field"
        (test_json_trace_field_written caps);
      t "an incremental dataflow trace through a call"
        (test_incremental_trace_through_call caps);
      t "an interfile JSON dataflow trace through a call"
        (test_interfile_json_trace_through_call caps);
      t "the SARIF thread flow of a call that the taint goes through"
        (test_sarif_trace_through_call caps);
      t "the SARIF thread flow of calls to the source and the sink"
        (test_sarif_trace_source_and_sink_calls caps);
      t "a legacy dataflow trace through a call"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_legacy_trace_through_call caps);
      t "basic output with --output-enclosing-context" ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output_enclosing_context caps);
      t "basic output with --opengrep-ignore-pattern" ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output_ignore_pattern caps);
      t "incremental output with --incremental-output-postprocess"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output_nosem_incremental caps);
      t "interfile pre-existing findings are not reported by a diff scan"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize:normalize_multi_commit
        (test_interfile_diff_scan_preexisting caps);
      t "interfile findings when scanning from a subdirectory"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_scan_from_subdir caps);
      t "interfile diff scan from a subdirectory reports nothing pre-existing"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize:normalize_multi_commit
        (test_interfile_diff_scan_subdir caps);
      t "interfile findings in a diff scan"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize:normalize_multi_commit
        (test_interfile_diff_scan caps);
      t "interfile findings from a partial target set"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_partial_target caps);
      t
        "an interfile scan of two sources that reach one sink in another file \
         reports one finding under the default"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_source_sink_dedup caps []);
      t
        "an interfile scan of two sources that reach one sink in another file \
         reports one finding per source under --interfile-dedup-by source-sink"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_source_sink_dedup caps
           [ "--interfile-dedup-by"; "source-sink" ]);
      t "interfile targets are scanned targets"
        (test_interfile_paths_scanned caps);
      t "interfile parse error on one file"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_parse_error caps []);
      t "interfile parse error on one file, JSON"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_parse_error caps [ "--json" ]);
      t "interfile target absent from the graph"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_target_absent_from_graph caps []);
      t "interfile target absent from the graph, JSON"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_target_absent_from_graph caps [ "--json" ]);
      t "interfile JSON output" (test_interfile_json_output caps);
      t "interfile recursive builder of width six"
        (test_interfile_recursive_builder_width caps);
      t "intrafile same sink text in two functions"
        (test_intrafile_same_sink_text_twice caps);
      t "interfile finding in a non-target companion"
        (test_interfile_finding_in_non_target caps);
      t "interfile rule paths" (test_interfile_rule_paths caps);
      t "interfile findings through a symlinked root"
        (test_interfile_symlinked_root caps);
      t "interfile empty file is covered"
        (test_interfile_empty_file_is_covered caps);
      t "interfile uncovered targets aggregated"
        (test_interfile_uncovered_targets_aggregated caps);
      t "interfile broken symbolic link: no warning"
        (test_interfile_broken_symlink_no_warning caps);
      t "interfile broken symbolic link: reported with --verbose"
        (test_interfile_broken_symlink_verbose caps);
      t "interfile unreadable directory: no warning"
        ?skipped:Test_scan_helpers.unless_root
        (test_interfile_unreadable_dir_no_warning caps);
      t "interfile unreadable directory: reported with --verbose"
        ?skipped:Test_scan_helpers.unless_root
        (test_interfile_unreadable_dir_verbose caps);
      t "interfile diff scan with an absolute root"
        (test_interfile_diff_scan_absolute_root caps);
      t "interfile depth bound warning" (test_interfile_depth_bound_warning caps);
      t "interfile SARIF output" (test_interfile_sarif_output caps);
      t "interfile ignored caller" (test_interfile_ignored_caller caps);
      t "interfile with search and intrafile rules"
        (test_interfile_mixed_rules caps);
      t "interfile limits: memory" (test_interfile_limits caps);
      t "intrafile same-sink findings dedup to one"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_intrafile_same_sink_dedup caps);
      t "interfile findings with --incremental-output"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_interfile_incremental_output caps);
      t "--enable-interfile and --disable-intrafile against the taint flags \
         and rule options" (test_disable_taint_modes caps);
      t "scan --test with --enable-interfile and --interfile-depth"
        (test_scan_test_interfile_flags caps);
      t "the interfile rules with a target are reported in one warning as \
         run per file without --enable-interfile"
        (test_interfile_rule_run_per_file_warning caps);
      t "a language whose cross-function taint analysis is not fully supported \
         is reported once"
        (test_intrafile_unsupported_language_warning caps);
      t "incremental output with --incremental-output-postprocess and --disable-nosem"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output_nosem_incremental_disabled caps);
      t "basic verbose output"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_verbose_output caps);
      t "precise range for parenthesized expression" ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output caps
           ~rules_file:"java_arg_paren.yaml"
           ~rules_content:java_arg_paren_yaml_content
           ~code_file:"java_arg_paren.java"
           ~code_content:java_arg_paren_java_content);
      t "basic output with --max-match-per-file" ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output_max_match caps);
      t "basic output with max-match-per-file rule option" ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output_max_match_in_rule caps);
      t "truncated terraform block does not abort scan"
        (test_truncated_terraform_block caps);
      t "fingerprints equal the python wrapper's" (test_fingerprints caps);
      t "fingerprints change with the match, not the formatting"
        (test_id_change caps);
      t "text output: two rules with the same message"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output caps ~rules_content:two_rules_same_message_content
           ~code_content:"print(1 == 1)\n");
      t "text output: the autofix line" ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize
        (test_basic_output caps ~rules_content:autofix_rules_content
           ~code_content:autofix_py_content);
      t "text output: long rule ids, messages and lines are wrapped"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output caps ~rules_content:long_rule_id_content
           ~code_content:long_line_py_content
           ~extra_args:[ "--max-chars-per-line"; "60" ]);
      t "--time: the summary of the text output"
        ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize:(mask_times :: normalize)
        (test_basic_output caps ~extra_args:[ "--time" ]);
      (* the captured output is not a tty, so colour only appears when forced *)
      t "colour: --force-color styles the text output"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_basic_output caps ~extra_args:[ "--force-color" ]);
      t "colour: NO_COLOR gives plain output" ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize
        (fun () -> with_no_color (test_basic_output caps));
      t "colour: --force-color wins over NO_COLOR"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (fun () ->
          with_no_color (test_basic_output caps ~extra_args:[ "--force-color" ]));
      t "--time: the times in the JSON output" (test_time_json caps);
      t "--time: the times of a scan without a finding"
        (test_time_json_no_findings caps);
      t "a target that is not UTF-8 is reported with replacement characters"
        (test_invalid_utf8 caps);
      t "a parse error of a target that is not UTF-8 is reported with \
         replacement characters"
        (test_invalid_utf8_in_error caps);
      t "$SEMGREP_TIMEOUT and $OPENGREP_TIMEOUT set the timeout"
        (test_timeout_env caps);
      t "$SEMGREP_ENABLE_VERSION_CHECK is ignored"
        (test_version_check_env_ignored caps);
      t "INVENTORY and EXPERIMENT rules never run"
        (test_inventory_and_experiment_rules_never_run caps);
      t "rule errors: type, code and exit code" (test_rule_errors caps);
      t "nosem with an invalid or unknown id: JSON warnings with --strict"
        (test_nosem_invalid_id_json caps);
      t "log file: a copy of the logs at the level of stderr"
        (test_log_file caps);
      t "log file: an unwritable path warns and the scan carries on"
        (test_log_file_unwritable caps);
      t "yaml: the lines of a match on a block" ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize
        (test_basic_output caps ~rules_file:"yaml_capture.yaml"
           ~rules_content:(read_yaml_fixture "yaml_capture.yaml")
           ~code_file:"yaml_capture_target.yaml"
           ~code_content:(read_yaml_fixture "yaml_capture_target.yaml"));
      t "yaml block scalars: lines, message and offsets of the findings"
        (test_yaml_block_scalars caps);
      t "--quiet: nothing on stderr with the JSON" (test_quiet_json caps);
      t "yaml alias expansion: a target with an expansion ratio above the \
         maximum is rejected"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_yaml_alias_expansion caps "alias_expansion_nested.yaml"
           (read_yaml_fixture "alias_expansion_nested.yaml"));
      t "yaml alias expansion: a target within both maximums is scanned"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_yaml_alias_expansion caps "alias_expansion_within_limits.yaml"
           (read_yaml_fixture "alias_expansion_within_limits.yaml"));
      t "yaml alias expansion: a target with an expansion difference above \
         the maximum and an expansion ratio within it is rejected"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_yaml_alias_expansion caps "alias_expansion_difference.yaml"
           (aliased_target
              (String.concat "\n"
                 ("|" :: List.init 600 (fun (_ : int) -> "  " ^ String.make 100 'a')))
              90));
      t "yaml alias expansion: a target with a long string aliased to an \
         expansion ratio above the maximum is rejected"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_yaml_alias_expansion caps "alias_expansion_long_string.yaml"
           (aliased_target (String.make 1000 'a') 1000));
      t "yaml alias expansion: a target with a long number aliased to an \
         expansion ratio above the maximum is rejected"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_yaml_alias_expansion caps "alias_expansion_long_number.yaml"
           (aliased_target (String.make 1000 '1') 1000));
      t "process limits: timeouts and memory limit in the JSON errors"
        (test_process_limits_json caps);
      t "process limits: timeout warnings in the text output"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_process_limits_text caps);
      t "nosem with an invalid or unknown id: text output with --strict"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (test_nosem_invalid_id_text caps);
      t "missing scanning roots: fatal error reported in the JSON output"
        (test_missing_roots_json caps);
      t "missing scanning roots: fatal error with text output"
        (test_missing_roots_text caps);
      t "missing scanning roots: fatal error with --test"
        (test_missing_roots_test_mode caps);
      (* The text output of a scan of a directory, with colour.
         python: test_terminal_output *)
      t "text output of a directory scan" ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize
        (Test_scan_helpers.run_scan caps ~format_args:[] ~rule:"rules/eqeq.yaml"
           ~targets:[]
           ~extra_files:[ F.dir "targets" [ basic_targets_dir ] ]
           ~extra_args:[ "--force-color"; "targets/basic" ]);
      (* python: test_terminal_output_quiet *)
      t "text output of a directory scan with --quiet"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (Test_scan_helpers.run_scan caps ~format_args:[] ~rule:"rules/eqeq.yaml"
           ~targets:[]
           ~extra_files:[ F.dir "targets" [ basic_targets_dir ] ]
           ~extra_args:[ "--force-color"; "--quiet"; "targets/basic" ]);
      (* python: test_verbose *)
      t "verbose text output of a file scan" ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize
        (Test_scan_helpers.run_scan caps ~format_args:[]
           ~rule:"rules/basic.yaml" ~targets:[ "targets/basic.py" ]
           ~extra_args:[ "--force-color"; "--verbose" ]);
      (* python: test_show_supported_languages *)
      t "--show-supported-languages" ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize
        (Test_scan_helpers.run_scan caps ~format_args:[]
           ~rule:"rules/basic.yaml" ~targets:[ "targets/basic.py" ]
           ~extra_args:[ "--show-supported-languages" ]);
      (* python: test_sort_text_findings *)
      t "text output: the findings sorted" ~checked_output:(Testo.split_stdout_stderr ())
        ~normalize
        (Test_scan_helpers.run_scan caps ~format_args:[]
           ~rule:"rules/sort-findings.yaml" ~targets:[]
           ~extra_files:[ Test_scan_subcommand_findings.sort_findings_dir ]
           ~extra_args:[ "sort-findings" ]);
      (* An error the engine attaches to a file does not fail the scan.
         python: test_exit_code_warning_error *)
      t "target error: the scan still ends with 0"
        (Test_scan_helpers.run_scan caps ~format_args:[]
           ~rule:"rules/stuff_stmt.yaml"
           ~targets:[ "targets/error_management/r2c_was_fatal.py" ]
           ~extra_args:[ "--verbose" ]);
      (* ... but --strict turns it into a fatal error.
         python: test_exit_code_with_strict *)
      t "target error: --strict makes it fatal"
        (Test_scan_helpers.run_scan caps ~format_args:[]
           ~rule:"rules/stuff_stmt.yaml"
           ~targets:[ "targets/error_management/r2c_was_fatal.py" ]
           ~extra_args:[ "--verbose"; "--strict" ]
           ~check:Exit_code.Check.fatal);
      (* A file that does not parse is reported once even though two rules
         run over it.
         differs from the Python wrapper: it counts the skipped lines next
         to the file name
         python: test_parse_errors *)
      t "text output: a target parse error reported once"
        ~checked_output:(Testo.split_stdout_stderr ()) ~normalize
        (Test_scan_helpers.run_scan caps ~format_args:[] ~targets:[]
           ~extra_files:
             [
               two_rules_dir;
               F.File
                 ( "invalid_javascript.js",
                   Test_scan_helpers.read_fixture
                     "targets/bad/invalid_javascript.js" );
             ]
           ~extra_args:
             [
               "--config"; "rules/two_rules/"; "--force-color"; "--verbose";
               "invalid_javascript.js";
             ]);
    ]
