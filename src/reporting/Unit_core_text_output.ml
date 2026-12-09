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

open Fpath_.Operators
module Out = Semgrep_output_v1_j

let match_at_line (line : int) : Out.core_match =
  {
    (Unit_core_json_output.make_core_match ()) with
    path = Fpath.v "tests/rules/null-coallesce.php";
    start = { line; col = 1; offset = 0 };
  }

(* A match that starts before line 0 has no lines to print: its file is the
   file of the error. A match on line 1 prints. *)
let test_lines_before_line_0 (caps : < Cap.stdout >) =
  Testo.create "lines before line 0" (fun () ->
      let before = match_at_line (-1) in
      (match Core_text_output.print_matches caps [ before ] with
      | () -> Alcotest.fail "printed lines that the file does not have"
      | exception Common.ErrorOnFile (_, (file : Fpath.t)) ->
          Alcotest.(check string)
            "the file of the error" !!(before.path) !!file);
      Core_text_output.print_matches caps [ match_at_line 1 ])

let tests (caps : < Cap.stdout >) =
  Testo.categorize "Core_text_output" [ test_lines_before_line_0 caps ]
