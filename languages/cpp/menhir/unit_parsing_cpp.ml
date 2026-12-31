open Common
open Fpath_.Operators
module Flag = Flag_parsing

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let t = Testo.create

let parse ~(lang : Flag_parsing_cpp.language) file =
  Common.save_excursion Flag.error_recovery false (fun () ->
      Common.save_excursion Flag.show_parsing_error false (fun () ->
          Parse_cpp.parse ~lang file))

(*****************************************************************************)
(* Unit tests *)
(*****************************************************************************)

(* ran from the root of the semgrep repository *)
let tests_path = "tests"

let tests =
  Testo.categorize "parsing_cpp"
    [
      (*-----------------------------------------------------------------------*)
      (* Lexing *)
      (*-----------------------------------------------------------------------*)
      (* todo:
       * - make sure parse int correctly, and float, and that actually does
       *   not return multiple tokens for 42.42
       * - ...
       *)

      (*-----------------------------------------------------------------------*)
      (* Parsing *)
      (*-----------------------------------------------------------------------*)
      t "regression files" (fun () ->
          let dir = Filename.concat tests_path "cpp/parsing" in
          let files =
            Common2.glob (spf "%s/*.cpp" dir) @ Common2.glob (spf "%s/*.h" dir)
          in
          files |> Fpath_.of_strings
          |> List.iter (fun file ->
                 try
                   let _ast = parse ~lang:Flag_parsing_cpp.Cplusplus file in
                   ()
                 with
                 | Parsing_error.Syntax_error _ ->
                     Alcotest.failf "it should correctly parse %s" !!file));
      t "rejecting bad code" (fun () ->
          let dir = Filename.concat tests_path "cpp/parsing_errors" in
          let files = Common2.glob (spf "%s/*.cpp" dir) in
          files |> Fpath_.of_strings
          |> List.iter (fun file ->
                 try
                   let _ast = parse ~lang:Flag_parsing_cpp.Cplusplus file in
                   Alcotest.failf "it should have thrown a Parse_error %s"
                     !!file
                 with
                 | Parsing_error.Syntax_error _ -> ()
                 | exn ->
                     Alcotest.failf "throwing wrong exn %s on %s"
                       (Common.exn_to_s exn) !!file));
      (* parsing C files (and not C++ files) possibly containing C++ keywords *)
      t "C regression files" (fun () ->
          let dir = Filename.concat tests_path "c/parsing" in
          let files =
            Common2.glob (spf "%s/*.c" dir)
            (* @ Common2.glob (spf "%s/*.h" dir) *)
          in
          files |> Fpath_.of_strings
          |> List.iter (fun file ->
                 try
                   let _ast = parse ~lang:Flag_parsing_cpp.C file in
                   ()
                 with
                 | Parsing_error.Syntax_error _ ->
                     Alcotest.failf "it should correctly parse %s" !!file));
      (* C++-only syntax (a 'new' expression) parses as C++, and routed as C it
         is rescued by the fallback to the C++ grammar. *)
      t "C++-only syntax parses as C++ and via the C fallback" (fun () ->
          let src = "void f(void) { int *p = new int; }\n" in
          UTmp.with_temp_file ~contents:src ~suffix:".cpp" (fun file ->
              List.iter
                (fun (lang : Flag_parsing_cpp.language) ->
                  try ignore (parse ~lang file) with
                  | Parsing_error.Syntax_error _ ->
                      Alcotest.failf "it should parse C++ syntax (routed as %s)"
                        (match lang with
                         | Flag_parsing_cpp.C -> "C"
                         | Flag_parsing_cpp.Cplusplus -> "C++"))
                [ Flag_parsing_cpp.Cplusplus; Flag_parsing_cpp.C ]));
      (* A C header the C++ grammar rejects (here the C++ keyword 'new' used as
         an identifier) is rescued by the fallback to the C grammar when the
         target is routed as C++. *)
      t "a C header the C++ grammar rejects parses via the C fallback"
        (fun () ->
          let src = "int f(void) { int new = 1; return new; }\n" in
          UTmp.with_temp_file ~contents:src ~suffix:".h" (fun file ->
              try ignore (parse ~lang:Flag_parsing_cpp.Cplusplus file) with
              | Parsing_error.Syntax_error _ ->
                  Alcotest.failf
                    "a C header routed as C++ should parse via C fallback"));
      (* The target's own grammar is tried first, so 'delete e' routed as C++
         is a delete expression, not the declaration the C grammar would read
         (which has no 'delete'). This fails if the C grammar runs first. *)
      t "a C++ target is parsed as C++ before C" (fun () ->
          let src = "void f(int *q) { delete q; }\n" in
          UTmp.with_temp_file ~contents:src ~suffix:".cpp" (fun file ->
              let res = parse ~lang:Flag_parsing_cpp.Cplusplus file in
              if
                not
                  (String_.contains ~term:"Delete"
                     (Ast_cpp.show_program res.Parsing_result.ast))
              then Alcotest.failf "expected a C++ delete expression"))
      (*-----------------------------------------------------------------------*)
      (* Misc *)
      (*-----------------------------------------------------------------------*);
    ]
