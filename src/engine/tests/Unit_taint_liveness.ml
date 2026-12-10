(* Opengrep authors
 *
 * Copyright (C) 2026 Opengrep authors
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

(* The taint analysis with and without the liveness of its temporaries
   (Match_env.xconfig.taint_liveness): the temporaries that carry the taint
   of the source are in the environment at the exit of the function only
   without it, and the variable of the source code is in both. *)

module G = AST_generic

let rule_text =
  {|rules:
  - id: taint-liveness
    mode: taint
    languages: [python]
    message: tainted
    severity: ERROR
    pattern-sources:
      - pattern: source(...)
    pattern-sinks:
      - pattern: sink(...)
|}

let target_text = "def f():\n    x = g(h(source()))\n    sink(x)\n"

(* The tainted names of the environment at the exit of the function of
   [target_text], analysed with [taint_liveness] *)
let tainted_at_exit ~(taint_liveness : bool) : IL.name list =
  UTmp.with_temp_file ~contents:rule_text ~suffix:".yaml"
    (fun (rule_file : Fpath.t) ->
      UTmp.with_temp_file ~contents:target_text ~suffix:".py"
        (fun (file : Fpath.t) ->
          let rule =
            match Parse_rule.parse rule_file with
            | Ok (rules : Rule.rules) -> (
                match Rule.partition_rules rules with
                | _, [ (taint_rule : Rule.taint_rule) ], _, _ -> taint_rule
                | _ -> failwith "expected one taint rule")
            | Error (error : Rule_error.t) ->
                failwith (Rule_error.string_of_error error)
          in
          let ast =
            Parse_target.parse_and_resolve_name_warn_if_partial Lang.Python
              file
          in
          let fdef =
            match ast with
            | [ { G.s = G.DefStmt (_, G.FuncDef fdef); _ } ] -> fdef
            | _ -> failwith "expected one function"
          in
          let xconf = { Match_env.default_xconfig with taint_liveness } in
          let taint_inst, _, _ =
            Match_taint_spec.taint_config_of_rule
              ~per_file_formula_cache:
                (Formula_cache.mk_specialized_formula_cache [])
              ~lazy_linecol:(lazy (Pos.full_converters_large file))
              xconf Lang.Python file (ast, []) rule
            |> Option.get
          in
          let name : IL.name =
            {
              ident = ("f", Tok.unsafe_fake_tok "f");
              sid = G.SId.unsafe_default;
              id_info = G.empty_id_info ();
            }
          in
          let fun_cfg, _, mapping =
            Match_tainting_mode.check_fundef taint_inst name fdef
          in
          mapping.(fun_cfg.cfg.exit).Dataflow_core.out_env
          |> Taint_lval_env.seq_of_tainted
          |> Seq.map (fun ((var, _) : IL.name * _) -> var)
          |> List.of_seq))

let temporaries (names : IL.name list) : IL.name list =
  List.filter (fun (name : IL.name) -> G.SId.is_temp name.sid) names

(* The identifiers of the names of [names] that are not temporaries, sorted:
   the two runs analyse copies of the target in different files *)
let other_names (names : IL.name list) : string list =
  names
  |> List.filter (fun (name : IL.name) -> not (G.SId.is_temp name.sid))
  |> List_.map (fun (name : IL.name) -> fst name.ident)
  |> List.sort String.compare

let has_source_variable (names : IL.name list) : bool =
  List.exists
    (fun (name : IL.name) -> String.equal (fst name.ident) "x")
    names

let test_taint_liveness () =
  let without = tainted_at_exit ~taint_liveness:false in
  let with_liveness = tainted_at_exit ~taint_liveness:true in
  Alcotest.(check bool)
    "without the liveness, tainted temporaries remain at the exit" true
    (not (List_.null (temporaries without)));
  Alcotest.(check (list string))
    "with the liveness, no tainted temporary remains at the exit" []
    (temporaries with_liveness |> List_.map IL.str_of_name);
  Alcotest.(check bool)
    "the variable of the source code is tainted at the exit without the \
     liveness"
    true
    (has_source_variable without);
  Alcotest.(check bool)
    "the variable of the source code is tainted at the exit with the liveness"
    true
    (has_source_variable with_liveness);
  Alcotest.(check (list string))
    "the tainted names that are not temporaries are the same in both"
    (other_names without) (other_names with_liveness)

let tests () =
  Testo.categorize "taint liveness"
    [
      Testo.create "the liveness of the temporaries removes them, and only them"
        test_taint_liveness;
    ]
