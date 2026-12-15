(* Yoann Padioleau
 *
 * Copyright (C) 2019-2023 r2c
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
open Pfff_or_tree_sitter

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Most of the code here used to be in Parse_target.ml, but was moved
 * to make the engine/ language independent so that we can generate
 * a smaller engine.js file.
 *
 * TODO: at some point maybe leverage Parsing_plugin instead of
 * modifying refs as currently done in Parsing_init.ml
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let lang_to_python_parsing_mode = function
  | Lang.Python -> Parse_python.Python
  | Lang.Python2 -> Parse_python.Python2
  | Lang.Python3 -> Parse_python.Python3
  | s -> failwith (spf "not a python language:%s" (Lang.to_string s))

(* An ASP.NET generic handler or web service is parsed with its leading
   directives blanked, so that positions stay those of the file. *)
let aspnet_handler_text (file : Fpath.t) : string option =
  if Aspnet_directive.is_handler_file file then
    Some (Aspnet_directive.blank_header (UFile.read_file file))
  else None

(* The errors of the shell parser in a parsing result: each is an error and
   a skipped region with its text, in the order of the input, and the lines
   of the errors that start no other skipped region count as lines with an
   error. *)
let add_shell_errors (file : Fpath.t) (errors : Parse_bash.error list)
    (res : Parsing_result2.t) : Parsing_result2.t =
  match errors with
  | [] -> res
  | _ :: _ ->
      let locs = List_.map (fun (err : Parse_bash.error) -> err.loc) errors in
      let line (loc : Tok.location) : int = loc.pos.line in
      let counted = List_.map line res.skipped_tokens in
      res.stat.error_line_count <-
        res.stat.error_line_count
        + (List_.map line locs
          |> List.filter (fun (l : int) ->
                 not (List.exists (Int.equal l) counted))
          |> List.sort_uniq Int.compare |> List.length);
      {
        res with
        errors =
          res.errors
          @ List.filter_map
              (fun (err : Parse_bash.error) ->
                Option.map
                  (fun (msg : string) ->
                    Parsing_result2.Other_error (file, msg, err.loc.pos))
                  err.message)
              errors;
        skipped_tokens =
          List.stable_sort
            (fun (a : Tok.location) (b : Tok.location) ->
              Int.compare a.pos.bytepos b.pos.bytepos)
            (res.skipped_tokens @ locs);
      }

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let just_parse_with_lang lang file : Parsing_result2.t =

  match lang with
  (* Neither Menhir nor tree-sitter *)
  | Lang.Scala ->
      run file
        [ Pfff (throw_tokens Parse_scala.parse) ]
        Scala_to_generic.program
  (* Neither pfff nor tree-sitter: the partial program and its errors, whose
     locations are reported as skipped tokens like those of tree-sitter. *)
  | Lang.Bash ->
      let src, program, errors = Parse_bash.parse file in
      add_shell_errors file errors
        {
          ast = Bash_to_generic.program src program;
          errors = [];
          skipped_tokens = [];
          inserted_tokens = [];
          tolerated_errors = [];
          stat = Parsing_stat.correct_stat !!file;
        }
  | Lang.Yaml ->
      {
        ast =
          Yaml_to_generic.program
            ~max_expansion_ratio:
              Limits_semgrep.yaml_MAX_EXPANSION_RATIO
            ~max_expansion_difference:
              Limits_semgrep.yaml_MAX_EXPANSION_DIFFERENCE file;
        errors = [];
        skipped_tokens = [];
        inserted_tokens = [];
        tolerated_errors = [];
        stat = Parsing_stat.default_stat !!file;
      }
  (* Menhir and Tree-sitter *)
  | Lang.C
  | Lang.Cpp ->
      run file
        [
          TreeSitter Parse_cpp_tree_sitter.parse;
          Pfff (throw_tokens Parse_cpp.parse);
        ]
        Cpp_to_generic.program
  | Lang.Go ->
      run file
        [
          TreeSitter Parse_go_tree_sitter.parse;
          Pfff (throw_tokens Parse_go.parse);
        ]
        Go_to_generic.program
  | Lang.Java ->
      run file
        [
          (* we used to start with the pfff one; it was quite good and faster
           * than tree-sitter (because we used to wrap tree-sitter inside
           * an invoke because of a segfault/memory-leak), but when both parsers
           * fail, it's better to give the tree-sitter parsing error now.
           *)
          TreeSitter Parse_java_tree_sitter.parse;
          Pfff (throw_tokens Parse_java.parse);
        ]
        Java_to_generic.program
  | Lang.Js ->
      (* we start directly with tree-sitter here, because
       * the pfff parser is slow on minified files due to its (slow) error
       * recovery strategy.
       *)
      run file
        [
          TreeSitter
            (Parse_typescript_tree_sitter.parse ~annotations:`Flow ~dialect:`TSX);
          Pfff (throw_tokens Parse_js.parse);
        ]
        Js_to_generic.program
  | Lang.Json ->
      run file
        [
          Pfff
            (fun file ->
              (Parse_json.parse_program file, Parsing_stat.correct_stat !!file));
        ]
        Json_to_generic.program
  | Lang.Ocaml ->
      run file
        [
          TreeSitter Parse_ocaml_tree_sitter.parse;
          Pfff (throw_tokens Parse_ml.parse);
        ]
        Ocaml_to_generic.program
  | Lang.Php ->
      run file
        [
          Pfff
            (fun file ->
              (* TODO: at some point parser_php.mly should go directly
               * to ast_php.ml and we should get rid of cst_php.ml
               *)
              let cst, stat = throw_tokens Parse_php.parse file in
              (Ast_php_build.program cst, stat));
          (* TODO: can't put TreeSitter first, because we still use Pfff
           * to parse the pattern, and there must be mismatch between the
           * AST generated by Ast_php_build and Parse_php_tree_sitter.parse.
           *)
          TreeSitter Parse_php_tree_sitter.parse;
        ]
        Php_to_generic.program
  | Lang.Python
  | Lang.Python2
  | Lang.Python3 ->
      let parsing_mode = lang_to_python_parsing_mode lang in
      run file
        [
          Pfff (throw_tokens (Parse_python.parse ~parsing_mode));
          TreeSitter
            (Parse_python_tree_sitter.parse
               ~python2:(Parse_python.python2_strings parsing_mode));
        ]
        Python_to_generic.program
  (* Tree-sitter only *)
  (* The shell programs of the instructions are parsed during the
     conversion of the tree-sitter syntax tree, and their errors are
     added to those of tree-sitter. *)
  | Lang.Dockerfile ->
      let parsed, shell_errors = Parse_dockerfile_tree_sitter.parse file in
      let res =
        run file
          [ TreeSitter (fun (_ : Fpath.t) -> parsed) ]
          Dockerfile_to_generic.program
      in
      add_shell_errors file shell_errors res
  | Lang.Jsonnet ->
      run file
        [ TreeSitter Parse_jsonnet_tree_sitter.parse ]
        Jsonnet_to_generic.program
  | Lang.Ql ->
      run file [ TreeSitter Parse_ql_tree_sitter.parse ] QL_to_generic.program
  | Lang.Terraform ->
      run file
        [ TreeSitter Parse_terraform_tree_sitter.parse ]
        Terraform_to_generic.program
  | Lang.Ts ->
      run file
        [
          TreeSitter
            (Parse_typescript_tree_sitter.parse ~annotations:`Typescript
               ?dialect:None);
        ]
        Js_to_generic.program
  | Lang.Vue -> failwith "Vue support has been removed in 1.93.0"
  (* there is no pfff parsers for C#/Kotlin/... so let's just use
   * tree-sitter, and there's no ast_xxx.ml either so we directly generate
   * a generic AST (no calls to an xxx_to_generic() below)
   *)
  | Lang.Cairo ->
      run file [ TreeSitter Parse_cairo_tree_sitter.parse ] (fun x -> x)
  | Lang.Crystal ->
      run file [ TreeSitter Parse_crystal_tree_sitter.parse ] (fun x -> x)
  | Lang.Ruby ->
      run file
        [ TreeSitter Parse_ruby_tree_sitter.parse ]
        Ruby_to_generic.program
  (* tree-sitter-dart is currently buggy and can generate some segfaults *)
  | Lang.Dart ->
      run file [ TreeSitter Parse_dart_tree_sitter.parse ] (fun x -> x)
  | Lang.Hack ->
      run file [ TreeSitter Parse_hack_tree_sitter.parse ] (fun x -> x)
  | Lang.Html
  (* TODO: there is now https://github.com/ObserverOfTime/tree-sitter-xml
   * which we could use for XML instead of abusing tree-sitter-html
   *)
  | Lang.Xml ->
      (* less: there is an html parser in pfff too we could use as backup *)
      run file [ TreeSitter Parse_html_tree_sitter.parse ] (fun x -> x)
  | Lang.Julia ->
      run file [ TreeSitter Parse_julia_tree_sitter.parse ] (fun x -> x)
  | Lang.Kotlin ->
      run file [ TreeSitter Parse_kotlin_tree_sitter.parse ] (fun x -> x)
  | Lang.Lisp
  | Lang.Scheme
  | Lang.Clojure ->
      run file [ TreeSitter Parse_clojure_tree_sitter.parse ] (fun x -> x)
  | Lang.Lua -> run file [ TreeSitter Parse_lua_tree_sitter.parse ] (fun x -> x)
  | Lang.Promql ->
      run file [ TreeSitter Parse_promql_tree_sitter.parse ] (fun x -> x)
  | Lang.Protobuf ->
      run file [ TreeSitter Parse_protobuf_tree_sitter.parse ] (fun x -> x)
  | Lang.Rust ->
      run file [ TreeSitter Parse_rust_tree_sitter.parse ] (fun x -> x)
  | Lang.Solidity ->
      run file [ TreeSitter Parse_solidity_tree_sitter.parse ] (fun x -> x)
  | Lang.Swift ->
      run file [ TreeSitter Parse_swift_tree_sitter.parse ] (fun x -> x)
  | Lang.R -> run file [ TreeSitter Parse_r_tree_sitter.parse ] (fun x -> x)
  | Lang.Move_on_sui ->
      run file [ TreeSitter Parse_move_on_sui_tree_sitter.parse ] (fun x -> x)
  | Lang.Move_on_aptos ->
      run file [ TreeSitter Parse_move_on_aptos_tree_sitter.parse ] (fun x -> x)
  | Lang.Circom ->
      run file [ TreeSitter Parse_circom_tree_sitter.parse ] (fun x -> x)
  (* this is how semgrep used to call Elixir right before they moved it into Pro. *)
  | Lang.Elixir ->
      run file
        [ TreeSitter Parse_elixir_tree_sitter.parse ]
        Elixir_to_generic.program
  | Lang.Apex ->
      run file [ TreeSitter Parse_apex_tree_sitter.parse ] (fun x -> x)
  | Lang.Csharp ->
      let parse =
        match aspnet_handler_text file with
        | Some text ->
            fun (file : Fpath.t) -> Parse_csharp_tree_sitter.parse_string file text
        | None -> Parse_csharp_tree_sitter.parse
      in
      run file [ TreeSitter parse ] (fun x -> x)
  (* Neither pfff nor tree-sitter. Can't use run, because it supports
   * "partial" for tree-sitter only. *)
  (* TODO: Move this block of code somewhere else. *)
  | Lang.Vb ->
      let make_res ast stat errs : Parsing_result2.t =
        Parsing_result2.{
            ast = ast;
            errors = errs;
            skipped_tokens = [];
            inserted_tokens = [];
            tolerated_errors = [];
            stat = stat
          }
      in
      let open Vbnet_parser in
      match
        match aspnet_handler_text file with
        | Some text -> Vbnet_parser.parse_string file text
        | None -> Vbnet_parser.parse_file file
      with
      | Ok (ast, stat) ->
          make_res ast stat []
      | Partial (ast, stat, err) ->
          make_res ast stat
            (err
             |> Option.map (fun (f, s, p) -> Parsing_result2.Other_error (f, s, p))
             |> Option.to_list)
      | Fail (stat, err) ->
          make_res [] stat
            (err
             |> Option.map (fun (f, s, p) -> Parsing_result2.Other_error (f, s, p))
             |> Option.to_list)
