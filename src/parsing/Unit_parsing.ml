open Common
open Fpath_.Operators
module E = Core_error

let t = Testo.create

(*****************************************************************************)
(* Purpose *)
(*****************************************************************************)
(* Unit (and integration) tests exercising the parsers *)

(*****************************************************************************)
(* Constants *)
(*****************************************************************************)

(* ran from the root of the semgrep repository *)
let tests_path = Fpath.v "tests"
let tests_path_parsing = tests_path / "parsing"
let tests_path_parsing_missing = tests_path / "parsing_missing"
let tests_path_parsing_partial = tests_path / "parsing_partial"
let tests_path_parsing_todo = tests_path / "parsing_todo"

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

type error_tolerance = Strict | Missing_tokens | Partial_parsing | Todo

(*
   Strict parsing: errors due to missing (inserted) tokens are not tolerated
   in these tests.
*)
let parsing_tests_for_lang ?expected_outcome files lang =
  files
  |> List_.map (fun file ->
         Testo.create ?expected_outcome ~tags:(Test_tags.tags_of_lang lang)
           (Filename.basename file) (fun () ->
             Parse_target.parse_and_resolve_name_strict lang (Fpath.v file)
             |> ignore))

(* Parsing is expected to succeed with only tolerable parsing errors
   (assumed to be "missing token" nodes inserted by tree-sitter) *)
let missing_tokens_tests_for_lang files lang =
  files
  |> List_.map (fun file ->
         Testo.create ~tags:(Test_tags.tags_of_lang lang)
           (Filename.basename file) (fun () ->
             let { Parsing_result2.errors; tolerated_errors; _ } =
               Parse_target.parse_and_resolve_name lang (Fpath.v file)
             in
             (match errors with
             | [] -> ()
             | _ ->
                 Alcotest.fail
                   ("parsing errors: " ^ Parsing_result2.format_errors errors));
             match tolerated_errors with
             | [] -> Alcotest.fail "no 'missing token' errors. Was it fixed?"
             | _ :: _ ->
                 print_endline
                   ("tolerated errors: "
                   ^ Parsing_result2.format_errors tolerated_errors)))

(* Parsing is expected to fail with at least one parsing error. *)
let partial_parsing_tests_for_lang files lang =
  files
  |> List_.map (fun file ->
         Testo.create ~tags:(Test_tags.tags_of_lang lang)
           ~expected_outcome:
             (Should_fail
                "tree-sitter parsing error is expected: skipped tokens or \
                 missing tokens") (Filename.basename file) (fun () ->
             let { Parsing_result2.errors; tolerated_errors; _ } =
               Parse_target.parse_and_resolve_name lang (Fpath.v file)
             in
             let all_errors = errors @ tolerated_errors in
             match all_errors with
             | [] -> ()
             | _ ->
                 Alcotest.fail
                   ("parsing errors: "
                   ^ Parsing_result2.format_errors all_errors)))

let parsing_tests_for_lang error_tolerance files lang =
  match error_tolerance with
  | Strict -> parsing_tests_for_lang files lang
  | Missing_tokens -> missing_tokens_tests_for_lang files lang
  | Partial_parsing -> partial_parsing_tests_for_lang files lang
  | Todo ->
      parsing_tests_for_lang ~expected_outcome:(Should_fail "to do") files lang

(*****************************************************************************)
(* Tests *)
(*****************************************************************************)

let pack_parsing_tests_for_lang ?(error_tolerance = Strict) lang =
  let slang = Lang.show lang in
  let dir = Lang.to_lowercase_alnum lang in
  let exts = Lang.ext_of_lang lang in
  let dir, subcategory =
    match error_tolerance with
    | Strict -> (tests_path_parsing / dir, None)
    | Missing_tokens -> (tests_path_parsing_missing / dir, Some "missing tokens")
    | Partial_parsing ->
        (tests_path_parsing_partial / dir, Some "partial parsing")
    | Todo -> (tests_path_parsing_todo / dir, None)
  in
  let check_ext file =
    if
      not
        (List.exists
           (fun ext ->
             let regex = spf {|.*%s$|} (Str.quote ext) in
             file =~ regex)
           exts)
    then
      failwith (spf "Unrecognized extension for file %s for lang %s" file slang)
  in
  (* Get all files then check extensions *)
  let pattern = spf "%s/**/*" !!dir in
  let files = Common2.glob pattern in
  if files =*= [] then
    (* No test files found; return an empty suite rather than crashing *)
    []
  else begin
    List.iter check_ext files;
    let tests = parsing_tests_for_lang error_tolerance files lang in
    (match subcategory with
    | None -> tests
    | Some cat -> Testo.categorize cat tests)
    |> Testo.categorize slang
  end

(* Note that here we also use tree-sitter to parse; certain files were not
 * parsing with pfff but parses here
 *)
let lang_parsing_tests langs_with_error_tolerance : Testo.t list =
  langs_with_error_tolerance
  |> List_.map (fun (lang, error_tolerance) ->
         pack_parsing_tests_for_lang ~error_tolerance lang)
  |> Testo.categorize_suites "lang parsing"

(* It's important that our parsers generate classic parsing errors
 * exns (e.g., Parsing_error, Lexical_error), otherwise semgrep
 * will report some "Fatal error" and abort.
 *)
let parsing_error_tests () =
  let dir = tests_path / "parsing_errors" in
  let tags_of_file file =
    match Fpath.to_string file with
    (* For some reason, we can get a `Parsing_error.Syntax_error
       from this test in JS, despite the fact that the `try` makes this
       blatantly impossible.
       I suspect a `jsoo` bug.
    *)
    | file when file =~ ".*/foo.c" -> [ Test_tags.todo_js ]
    | _ -> []
  in
  Testo.categorize "Parsing error detection"
    (let tests = Common2.glob (spf "%s/*" !!dir) in
     tests |> Fpath_.of_strings
     |> List_.map (fun file ->
            t ~tags:(tags_of_file file) (Fpath.basename file) (fun () ->
                try
                  let lang = Lang.lang_of_filename_exn file in
                  let res = Parse_target.just_parse_with_lang lang file in
                  if res.skipped_tokens =*= [] then
                    Alcotest.fail
                      "it should raise a standard parsing error exn or return \
                       partial errors "
                with
                | Parsing_error.Lexical_error _
                | Parsing_error.Syntax_error _ ->
                    ())))

let parsing_rules_tests () =
  let dir = tests_path / "rule_formats" in
  Testo.categorize "Parsing rules"
    (let tests =
       Common2.glob (spf "%s/*.yaml" !!dir)
       @ Common2.glob (spf "%s/*.json" !!dir)
       (* skipped for now to avoid adding jsonnet as a dependency in our
        * CI: Common2.glob (spf "%s/*.jsonnet" dir)
        *)
     in
     tests |> Fpath_.of_strings
     |> List_.map (fun file ->
            t (Fpath.basename file) (fun () ->
                let res = Parse_rule.parse file in
                match res with
                | Ok _ -> ()
                | Error err ->
                    failwith
                      (spf "error %s while parsing %s" (Rule_error.show err)
                         !!file))))

(* Opengrep does not support supply-chain rules: a rule matching on the
 * project's dependencies is skipped, and the other rules of its file load.
 *)
let supply_chain_rules_tests () =
  let dir = tests_path / "rule_formats" in
  let rule_ids (rules : Rule.rules) : string list =
    rules
    |> List_.map (fun (rule : Rule.t) -> Rule_ID.to_string (fst rule.Rule.id))
  in
  let test_skipped (file : string) ~(loaded : string list) ~(skipped : string)
      () : unit =
    let file = dir / file in
    match Parse_rule.parse_and_filter_invalid_rules file with
    | Error err ->
        failwith (spf "error %s while parsing %s" (Rule_error.show err) !!file)
    | Ok (rules, invalid_rules) -> (
        Alcotest.(check (list string))
          "the rules that load" loaded (rule_ids rules);
        match invalid_rules with
        | [ ((Rule_error.UnsupportedSupplyChainRule key, rule_id, _tok) as
             invalid_rule) ] ->
            Alcotest.(check string)
              "the skipped rule" skipped
              (Rule_ID.to_string rule_id);
            Alcotest.(check string)
              "the unsupported key" "r2c-internal-project-depends-on" key;
            (* the type the JSON errors carry *)
            Alcotest.(check string)
              "the reported error type" {|"Unsupported supply-chain rule"|}
              (Semgrep_output_v1_j.string_of_error_type
                 (E.error_of_invalid_rule invalid_rule).typ)
        | _ ->
            failwith (spf "expected one skipped supply-chain rule in %s" !!file))
  in
  Testo.categorize "Supply-chain rules"
    [
      t "a rule matching on dependencies is skipped"
        (test_skipped "depends_on_with_other_rule.yaml" ~loaded:[ "plain-rule" ]
           ~skipped:"depends-on-requests");
      t "a rule with only a dependency formula is skipped"
        (test_skipped "sca_version_no_space.yaml" ~loaded:[]
           ~skipped:"some-rule");
    ]

(* A 'pattern' in a rule whose own 'languages' is regex-only would be read
 * as a regex with no error, so it is rejected. The accepted cases, where a
 * language is in effect, are in tests/rules/metavar_pattern_lang_regex.yaml
 * and tests/rules/regex_rule_metavar_pattern_lang.yaml.
 *)
let regex_only_rules_tests () =
  let test_rejected (rule : string) () : unit =
    UTmp.with_temp_file ~contents:rule ~suffix:".yaml" (fun file ->
        match Parse_rule.parse file with
        | Error { Rule_error.kind = InvalidRule (InvalidOther _, _, _); _ } ->
            ()
        | Error err ->
            failwith
              (spf "unexpected error for a regex-only rule: %s"
                 (Rule_error.show err))
        | Ok _ -> failwith "the regex-only rule should have been rejected")
  in
  Testo.categorize "Regex-only rules"
    [
      t "a 'pattern' at the top level is rejected"
        (test_rejected
           {|
rules:
  - id: toplevel-regex-pattern
    languages: [regex]
    severity: INFO
    message: found
    pattern: secret
|});
      t "a 'pattern' nested without a language is rejected"
        (test_rejected
           {|
rules:
  - id: regex-rule-nested-nolang
    languages: [regex]
    severity: INFO
    message: found
    patterns:
      - pattern-regex: foo\((?P<X>.*)\)
      - metavariable-pattern:
          metavariable: $X
          pattern: secret
|});
    ]

let parsing_rules_with_atd_tests () =
  let dir = tests_path / "rules_v2" in
  let tests1 =
    Common2.glob (spf "%s/*.yaml" !!dir) @ Common2.glob (spf "%s/*.json" !!dir)
  in
  let dir = tests_path / "syntax_v2" in
  let tests2 =
    Common2.glob (spf "%s/*.yaml" !!dir) @ Common2.glob (spf "%s/*.json" !!dir)
  in
  Testo.categorize "Parsing rules with rule_schema_v2.atd"
    (tests1 @ tests2 |> Fpath_.of_strings
    |> List_.map (fun file ->
           t !!file (fun () ->
               Parse_rules_with_atd.parse_rules_v2 file |> ignore)))

(*****************************************************************************)
(* Tests *)
(*****************************************************************************)

let yaml_unicode_tests () =
  let yaml = t ~tags:(Test_tags.tags_of_lang Lang.Yaml) in
  let max_expansion_ratio = Limits_semgrep.yaml_MAX_EXPANSION_RATIO in
  let max_expansion_difference = Limits_semgrep.yaml_MAX_EXPANSION_DIFFERENCE in
  let program =
    Yaml_to_generic.program ~max_expansion_ratio ~max_expansion_difference
  in
  let check_containers (first : string) : unit =
    let open AST_generic in
    let last = "- é: 😀" in
    let contents = first ^ last ^ " # trailing comment\n" in
    let pos (tok : Tok.t) =
      let { Tok.pos; _ } = Tok.unsafe_loc_of_tok tok in
      (pos.bytepos, pos.line, pos.column)
    in
    let check = Alcotest.(check (triple int int int)) in
    UTmp.with_temp_file ~contents ~suffix:".yaml" (fun (file : Fpath.t) ->
        match program file with
        | [
         {
           s =
             ExprStmt
               ({ e = Container (Array, (left, [ _; dict ], right)); _ }, _);
           _;
         };
        ] -> (
            check "sequence start" (0, 1, 0) (pos left);
            let offset = String.length first in
            let column = String.length last - 1 in
            let finish = (offset + column, 2, column) in
            check "sequence end" finish (pos right);
            match dict.e with
            | Container (Dict, (start, [ entry ], stop)) -> (
                check "mapping start" (offset + 2, 2, 2) (pos start);
                check "mapping end" finish (pos stop);
                match entry.e with
                | Container
                    ( Tuple,
                      (_, [ { e = L (String (_, (key, _), _)); _ }; _ ], _) ) ->
                    Alcotest.(check string) "Unicode key" "é" key
                | _ -> Alcotest.fail "Expected a string key")
            | _ -> Alcotest.fail "Expected one mapping entry")
        | _ -> Alcotest.fail "Expected a sequence of two elements")
  in
  [
    yaml "YAML preserves tag identity during Unicode anchor recovery" (fun () ->
        let open AST_generic in
        let check (source : string) (expected : string) =
          let check_tag (expr : AST_generic.expr) =
            match expr.e with
            | Cast ({ t = TyN (Id ((tag, _), _)); _ }, _, _) ->
                Alcotest.(check string) "tag" expected tag
            | _ -> Alcotest.fail "Expected a tagged node"
          in
          UTmp.with_temp_file ~contents:source ~suffix:".yaml"
            (fun (file : Fpath.t) ->
              match program file with
              | [ { s = ExprStmt (expr, _); _ } ] -> check_tag expr
              | _ -> Alcotest.fail "Expected a YAML target");
          match
            Yaml_to_generic.any ~max_expansion_ratio ~max_expansion_difference
              source
          with
          | E expr -> check_tag expr
          | _ -> Alcotest.fail "Expected a YAML pattern"
        in
        check "!α &β \"é\"" "α";
        check "&größe !α [é]" "α";
        check "!α {key: é}" "α";
        check "!0r &β value" "0r";
        check "!!π &β value" "tag:yaml.org,2002:π";
        check "!foo%3Aα &β value" "foo:α";
        check "%TAG !α! tag:e,1:\n---\n!α!test &β value" "tag:e,1:test";
        check "!%CE%B1 &β value" "α";
        check "!<tag:example.org,2026:α> &β value" "tag:example.org,2026:α";
        check "%TAG !t! tag:e,1:α\n---\n!t!β &größe value" "tag:e,1:αβ");
    yaml "YAML rejects undeclared tag handles with identical masks" (fun () ->
        List.iter
          (fun (contents : string) ->
            UTmp.with_temp_file ~contents ~suffix:".yaml"
              (fun (file : Fpath.t) ->
                match program file with
                | exception Parsing_error.Other_error _ -> ()
                | _ -> Alcotest.fail "Expected an undefined tag handle"))
          [
            "%TAG !α! tag:a:\n---\n!β!a value";
            "%TAG !xx! tag:a:\n---\n!α!a value";
            "%TAG !α! tag:a:\n---\n!xx!a value";
          ]);
    yaml "YAML locates the source tag and its scalar independently" (fun () ->
        let open AST_generic in
        let check (properties : string) (raw : string) (offset : int) =
          let contents = properties ^ "ok\n" in
          let location (t : Tok.t) =
            let loc = Tok.unsafe_loc_of_tok t in
            (loc.str, loc.pos.bytepos)
          in
          let check_token = Alcotest.(check (pair string int)) in
          UTmp.with_temp_file ~contents ~suffix:".yaml" (fun (file : Fpath.t) ->
              match program file with
              | [ { s = ExprStmt ({ e = Cast (_, token, value); _ }, _); _ } ]
                -> (
                  check_token "source tag" (raw, offset) (location token);
                  match value.e with
                  | L (String (_, ("ok", t), _)) ->
                      check_token "value"
                        ("ok", String.length properties)
                        (location t)
                  | _ -> Alcotest.fail "Expected a plain string")
              | _ -> Alcotest.fail "Expected one tagged scalar")
        in
        check "!!str &β " "!!str" 0;
        check "!%CE%B1 &β " "!%CE%B1" 0;
        check "&β !α " "!α" 4;
        check "&β # α\n\u{feff}  !α " "!α" (String.length "&β # α\n\u{feff}  "));
    yaml "YAML preserves a long tagged mapping key" (fun () ->
        let open AST_generic in
        let tag = String.concat "" (List.init 200 (fun (_ : int) -> "α")) in
        let contents = "!" ^ tag ^ " key: value\n" in
        UTmp.with_temp_file ~contents ~suffix:".yaml" (fun (file : Fpath.t) ->
            match program file with
            | [
             {
               s = ExprStmt ({ e = Container (Dict, (_, [ entry ], _)); _ }, _);
               _;
             };
            ] -> (
                match entry.e with
                | Container (Tuple, (_, [ key; _ ], _)) -> (
                    match key.e with
                    | Cast ({ t = TyN (Id ((actual, _), _)); _ }, _, _) ->
                        Alcotest.(check string) "tag on key" tag actual
                    | _ -> Alcotest.fail "Expected a tagged key")
                | _ -> Alcotest.fail "Expected a key and a value")
            | _ -> Alcotest.fail "Expected a mapping"));
    yaml "YAML container ranges after a Unicode tag" (fun () ->
        check_containers "- !α &β \"é\"\n");
    yaml "YAML container ranges after a Unicode anchor and alias" (fun () ->
        check_containers "- [&α x, *α]\n");
    yaml "YAML container ranges after a Latin-1 byte" (fun () ->
        check_containers "- \"caf\xe9\"\n");
    yaml "YAML container ranges after a C1 control" (fun () ->
        check_containers "- \"a\u{80}b\"\n");
    yaml "YAML container ranges after Unicode separators" (fun () ->
        List.iter
          (fun (sep : string) ->
            check_containers ("- \"a" ^ sep ^ "b\"\n");
            check_containers ("- a # text" ^ sep ^ " stray: value\r\n"))
          [ "\u{85}"; "\u{2028}"; "\u{2029}" ]);
    yaml "YAML loads UTF-16 rules in either byte order" (fun () ->
        let rule =
          {|rules:
  - id: unicode
    languages: [yaml]
    message: "é😀"
    severity: WARNING
    pattern: 'key: first'
|}
        in
        List.iter
          (fun (add : Buffer.t -> Uchar.t -> unit) ->
            let buf = Buffer.create 256 in
            add buf Uchar.bom;
            Utf8.fold
              (fun () (_ : int) (dec : Uchar.utf_decode) ->
                add buf (Uchar.utf_decode_uchar dec))
              () rule;
            UTmp.with_temp_file ~contents:(Buffer.contents buf) ~suffix:".yaml"
              (fun (file : Fpath.t) ->
                match Parse_rule.parse file with
                | Ok [ rule ] ->
                    Alcotest.(check string)
                      "rule message" "é😀" rule.Rule.message
                | Ok _ -> Alcotest.fail "Expected one rule"
                | Error err -> Alcotest.fail (Rule_error.show err)))
          [ Buffer.add_utf_16le_uchar; Buffer.add_utf_16be_uchar ]);
    yaml "YAML rejects aliases without a matching anchor in the document"
      (fun () ->
        List.iter
          (fun (contents : string) ->
            UTmp.with_temp_file ~contents ~suffix:".yaml"
              (fun (file : Fpath.t) ->
                match program file with
                | exception Parsing_error.Other_error _ -> ()
                | _ -> Alcotest.fail "Expected an unbound alias"))
          [
            "a: &xx first\nb: &0r second\nkey: *α\n";
            "a: &α first\n---\nkey: *α\n";
          ]);
    yaml "YAML retains a quoted BOM and ends a block before the next BOM"
      (fun () ->
        let block = "key: |\n  abc\n" in
        let contents =
          block ^ "\u{feff}next: &α\n\u{feff}  \"a\n\u{feff}b\"\n"
        in
        let open AST_generic in
        UTmp.with_temp_file ~contents ~suffix:".yaml" (fun (file : Fpath.t) ->
            match program file with
            | [
             {
               s =
                 ExprStmt
                   ({ e = Container (Dict, (_, [ first; second ], _)); _ }, _);
               _;
             };
            ] -> (
                match (first.e, second.e) with
                | ( Container
                      ( Tuple,
                        ( _,
                          [ _; { e = L (String (_, (_, token), _)); _ } ],
                          stop ) ),
                    Container
                      ( Tuple,
                        (_, [ _; { e = L (String (_, (value, _), _)); _ } ], _)
                      ) ) ->
                    Alcotest.(check int)
                      "block end"
                      (String.length block - 1)
                      (Tok.unsafe_loc_of_tok stop).pos.bytepos;
                    Alcotest.(check string)
                      "block text" "\n  abc\n" (Tok.unsafe_loc_of_tok token).str;
                    Alcotest.(check string) "quoted BOM" "a \u{feff}b" value
                | _ -> Alcotest.fail "Expected two string values")
            | _ -> Alcotest.fail "Expected one mapping"));
    yaml "YAML rejects incomplete UTF-16 rules" (fun () ->
        List.iter
          (fun (contents : string) ->
            UTmp.with_temp_file ~contents ~suffix:".yaml"
              (fun (file : Fpath.t) ->
                match
                  Yaml_to_generic.rule_file ~max_expansion_ratio
                    ~max_expansion_difference file
                with
                | exception Parsing_error.Other_error _ -> ()
                | _ -> Alcotest.fail "Expected a UTF-16 parse error"))
          [ "\xff\xfer"; "\xfe\xff\xd8\x00" ]);
    yaml "YAML rejects UTF-16 without byte positions" (fun () ->
        List.iter
          (fun (contents : string) ->
            UTmp.with_temp_file ~contents ~suffix:".yaml"
              (fun (file : Fpath.t) ->
                match program file with
                | exception Parsing_error.Other_error _ -> ()
                | _ -> Alcotest.fail "Expected a UTF-16 parse error"))
          [ "\xff\xfek\x00:\x00 \x00v\x00"; "\xfe\xff\x00k\x00:\x00 \x00v" ]);
    yaml "YAML preserves Unicode values and byte locations" (fun () ->
        let value = "tøkęn_śęçrėt_ẃïth_ŭñïçődė_123456" in
        let check (bom : string) (newline : string) (next_bom : string) : unit =
          let first = bom ^ "é: \"" ^ value ^ "\"" ^ newline ^ next_bom in
          let text = first ^ "other: \"😀\"" ^ newline in
          let expected =
            [
              ("é", "é", String.length bom, 1, String.length bom);
              ( value,
                "\"" ^ value ^ "\"",
                String.length bom + 4,
                1,
                String.length bom + 4 );
              ("other", "other", String.length first, 2, String.length next_bom);
              ( "😀",
                "\"😀\"",
                String.length first + 7,
                2,
                String.length next_bom + 7 );
            ]
          in
          let check_ast (ast : AST_generic.any) : unit =
            let actual = ref [] in
            let visitor =
              object
                inherit [_] AST_generic.iter_no_id_info as super

                method! visit_literal () (literal : AST_generic.literal) =
                  (match literal with
                  | AST_generic.String (_, (value, tok), _) ->
                      let { Tok.str; pos } = Tok.unsafe_loc_of_tok tok in
                      actual :=
                        (value, str, pos.bytepos, pos.line, pos.column)
                        :: !actual
                  | _ -> ());
                  super#visit_literal () literal
              end
            in
            visitor#visit_any () ast;
            let actual = List.rev !actual in
            Alcotest.(check int)
              "scalar count" (List.length expected) (List.length actual);
            List.iter2
              (fun ((value, raw, offset, line, column) :
                     string * string * int * int * int)
                   (( actual_value,
                      actual_raw,
                      actual_offset,
                      actual_line,
                      actual_column ) :
                     string * string * int * int * int) ->
                Alcotest.(check string) "scalar value" value actual_value;
                Alcotest.(check string) "token source" raw actual_raw;
                Alcotest.(check int) "byte offset" offset actual_offset;
                Alcotest.(check int) "line" line actual_line;
                Alcotest.(check int) "byte column" column actual_column)
              expected actual
          in
          UTmp.with_temp_file ~contents:text ~suffix:".yaml"
            (fun (file : Fpath.t) ->
              check_ast (AST_generic.Pr (program file));
              if String.equal next_bom "" then
                check_ast
                  (AST_generic.Pr
                     (Yaml_to_generic.rule_file ~max_expansion_ratio
                        ~max_expansion_difference file)));
          check_ast
            (Yaml_to_generic.any ~max_expansion_ratio ~max_expansion_difference
               text)
        in
        List.iter
          (fun (bom : string) ->
            List.iter
              (fun (newline : string) ->
                List.iter (check bom newline) [ ""; "\u{feff}" ])
              [ "\n"; "\r\n" ])
          [ ""; "\239\187\191" ]);
  ]

let make_tests langs_with_tolerance =
  List_.flatten
    [
      lang_parsing_tests langs_with_tolerance;
      parsing_error_tests ();
      parsing_rules_tests ();
      supply_chain_rules_tests ();
      regex_only_rules_tests ();
      parsing_rules_with_atd_tests ();
      yaml_unicode_tests ();
    ]

let langs_with_error_tolerance =
  [
    (* languages with only a tree-sitter parser *)
    (Lang.Apex, Strict);
    (Lang.Bash, Strict);
    (Lang.Elixir, Strict);
    (Lang.Csharp, Strict);
    (Lang.Crystal, Strict);
    (Lang.Dockerfile, Strict);
    (Lang.Lua, Strict);
    (Lang.Lua, Todo);
    (Lang.Move_on_aptos, Strict);
    (Lang.Circom, Strict);
    (Lang.Rust, Strict);
    (Lang.Cairo, Strict);
    (Lang.Swift, Strict);
    (Lang.Kotlin, Strict);
    (Lang.Hack, Strict);
    (Lang.Html, Strict);
    (Lang.Xml, Strict);
    (Lang.R, Strict);
    (Lang.Solidity, Strict);
    (Lang.Julia, Strict);
    (Lang.Jsonnet, Strict);
    (Lang.Dart, Strict);
    (Lang.Json, Strict);
    (Lang.Yaml, Strict);
    (* TODO: Move_on_sui has non-.move files in its test dir (TODO/) *)
    (* (Lang.Move_on_sui, Strict); *)
    (Lang.Ql, Strict);
    (* here we have both a Pfff and tree-sitter parser *)
    (Lang.Java, Strict);
    (Lang.Go, Strict);
    (Lang.Ruby, Strict);
    (Lang.Js, Strict);
    (Lang.Ts, Strict);
    (Lang.Python, Strict);
    (Lang.C, Strict);
    (Lang.Cpp, Strict);
    (Lang.Php, Strict);
    (Lang.Ocaml, Strict);
    (* recursive descent parser *)
    (Lang.Scala, Strict);
    (Lang.Clojure, Strict);
    (Lang.Protobuf, Strict);
    (Lang.Protobuf, Todo);
    (Lang.Promql, Strict);
    (Lang.Terraform, Strict);
    (* a few parsing tests where we expect some partials
     * See cpp/parsing_partial/
     *)
    (Lang.Cpp, Partial_parsing);
    (* the shell program of an instruction does not parse *)
    (Lang.Dockerfile, Partial_parsing);
    (* a few parsing tests where we rely on "missing tokens" being
       inserted by tree-sitter.
       See cpp/parsing_missing/
    *)
    (Lang.C, Missing_tokens);
    (Lang.Cpp, Missing_tokens);
  ]

let tests () = make_tests langs_with_error_tolerance
