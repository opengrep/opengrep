(* Nat Mote
 *
 * Copyright (C) 2019-2024 Semgrep Inc.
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

module Out = Semgrep_output_v1_j

let ( let* ) = Option.bind
let key = Alcotest.testable Core_json_output.pp_key ( = )
let key_not_equal = Alcotest.testable Core_json_output.pp_key ( <> )

(* this makes an artificial Core_result.processed_match that we can feed
   into Core_json_output.matches_to_matches to see that the metadata is no
   longer 'json $VAR' but 'json php' *)
let make_core_result ~(taint_trace : Taint_trace.t Lazy.t option) :
    Core_result.processed_match =
  let file =
    Fpath.v
      "tests/rules/null-coallesce.php"
  in
  let startloc = Tok.{ str = ""; pos = Pos.make ~line:1 ~column:1 file 0 } in
  let endloc = Tok.{ str = ""; pos = Pos.make ~line:2 ~column:3 file 5 } in
  let pos = { Pos.bytepos = 2; line = 1; column = 2; file } in
  let pm =
    Core_match.
      {
        rule_id =
          {
            id = Rule_ID.of_string_exn "aa";
            message = "test $VAR";
            metadata = Some (JSON.String "json $VAR");
            fix = None;
            fix_regexp = None;
            langs = [];
            pattern_string = "";
            options = None;
          };
        env =
          [
            ( "$VAR",
              Metavariable.(
                Id (("test", Tok.OriginTok Tok.{ str = "php"; pos }), None)) );
          ];
        path = { origin = Origin.File file; internal_path_to_content = file };
        range_loc = (startloc, endloc);
        enclosure = None;
        ast_node = None;
        tokens = lazy [];
        taint_trace;
        sca_match = None;
        redirected_command_range_loc = None;
        partial_target = false;
        validation_state = `Confirmed_valid;
        severity_override = None;
        metadata_override = None;
        fix_text = None;
        facts = [];
      }
  in
  Core_result.{ pm; is_ignored = false; autofix_edit = None }

let make_core_match ?(check_id = "fake-rule-id") ?annotated_rule_id
    ?(src = "unchanged") () : Out.core_match =
  let annotated_rule_id = Option.value annotated_rule_id ~default:check_id in
  let metadata : JSON.t =
    JSON.(
      Object
        [
          ( "semgrep.dev",
            Object
              [
                ("src", String src);
                ("rule", Object [ ("rule_name", String annotated_rule_id) ]);
              ] );
        ])
  in
  let extra : Out.core_match_extra =
    Out.
      {
        message = None;
        metadata = Some (JSON.to_yojson metadata);
        severity = None;
        metavars = [];
        fix = None;
        engine_kind = "Opengrep";
        dataflow_trace = None;
        is_ignored = false;
        sca_match = None;
        validation_state = None;
        historical_info = None;
        extra_extra = None;
        enclosing_context = None;
      }
  in
  Out.
    {
      check_id = Rule_ID.of_string_exn check_id;
      path = Fpath.v "/fake/path/to/target";
      start = { line = 1; col = 1; offset = 1 };
      end_ = { line = 1; col = 2; offset = 2 };
      extra;
    }

let make_json_test () =
  Testo.create "json_test" (fun () ->
      let result = make_core_result ~taint_trace:None in
      let modified_result =
        Core_json_output.matches_to_matches ~inline:true [ result ]
      in
      let json =
        match modified_result with
        | [ Ok z ] -> z.extra.metadata
        | _ -> failwith "failed test"
      in
      let string_json =
        match json with
        | Some json -> Out.string_of_raw_json json
        | None -> ""
      in
      Alcotest.(
        check string "failed to modify the metadata" string_json "\"json php\""))

(* The first match has a step of its dataflow trace past the end of its file;
   the steps of the second are the "bad" at byte 55, line 5, of the file *)
let test_trace_step_not_in_file () =
  Testo.create "trace step not in its file" (fun () ->
      let file = Fpath.v "tests/rules/null-coallesce.php" in
      let token (bytepos : int) (line : int) : Tok.t =
        Tok.OriginTok
          Tok.{ str = "bad"; pos = Pos.make ~line ~column:4 file bytepos }
      in
      let trace (source : Tok.t) : Taint_trace.t Lazy.t option =
        Some
          (lazy
            [
              {
                Taint_trace.source_trace = Toks [ source ];
                tokens = Nil;
                sink_trace = Toks [ token 55 5 ];
              };
            ])
      in
      let outside = make_core_result ~taint_trace:(trace (token 10_000 500)) in
      let inside = make_core_result ~taint_trace:(trace (token 55 5)) in
      match Core_json_output.matches_to_matches [ outside; inside ] with
      | [ Error (error : Core_error.t); Ok (m : Out.core_match) ] ->
          (match error.typ with
          | Out.SemgrepWarning -> ()
          | (_ : Out.error_type) -> Alcotest.fail "expected a SemgrepWarning");
          Alcotest.(check (option (pair string int)))
            "the location of the warning, the start of the match"
            (Some ("tests/rules/null-coallesce.php", 0))
            (Option.map
               (fun (loc : Tok.location) ->
                 (Fpath.to_string loc.pos.file, loc.pos.bytepos))
               error.loc);
          Alcotest.(check bool)
            "the warning starts with the rule" true
            (String.starts_with ~prefix:"rule aa: " error.msg);
          let contents =
            m.extra.dataflow_trace |> Option.to_list
            |> List.concat_map (fun (steps : Out.match_dataflow_trace) ->
                   List_.map
                     (fun (step : Out.match_dataflow_step) -> step.content)
                     steps)
          in
          Alcotest.(check (list string))
            "the contents of the steps" [ "bad"; "bad" ] contents
      | _ ->
          Alcotest.fail
            "expected a warning for the first match and the second match")

let make_test_case test_name key_testable msg match1 match2 =
  Testo.create test_name (fun () ->
      let key1 = Core_json_output.test_core_unique_key match1 in
      let key2 = Core_json_output.test_core_unique_key match2 in
      Alcotest.(check key_testable msg key1 key2))

let test_core_unique_key =
  Testo.categorize "test_core_unique_key"
  @@ [make_json_test ();
      test_trace_step_not_in_file ();
       (let match1 = make_core_match ~check_id:"rule1" () in
        let match2 = make_core_match ~check_id:"rule1" () in
        make_test_case "same-rule-matches" key "keys should match" match1 match2);
       (let match1 = make_core_match ~check_id:"rule1" () in
        let match2 = make_core_match ~check_id:"rule2" () in
        make_test_case "different-rule-matches" key_not_equal
          "keys should not match" match1 match2);
       (let match1 =
          make_core_match ~check_id:"orig-rule-name" ~src:"new-rule" ()
        in
        let match2 =
          make_core_match ~check_id:"mangled-rule-name" ~src:"previous-scan"
            ~annotated_rule_id:"orig-rule-name" ()
        in
        make_test_case "previous-scan match deduplication" key_not_equal
          "keys should not match" match1 match2);
     ]

let tests = Testo.categorize "Core_json_output" test_core_unique_key
