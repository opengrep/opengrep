(* Tests of Bash_parser_state. The expected texts of [quoted] are those
   that Go prints with [%#q]. *)

open Bash_parser_state

let%test "quoted \"if\" is \"`if`\"" = String.equal (quoted "if") "`if`"
let%test "quoted \"`\" is \"\\\"`\\\"\"" = String.equal (quoted "`") "\"`\""
let%test "b\\`c" = String.equal (quoted "b\\`c") "\"b\\\\`c\""

let%test "quoted \"a\\tb\" is \"`a\\tb`\"" =
  String.equal (quoted "a\tb") "`a\tb`"

let%test "a\001b" = String.equal (quoted "a\001b") "\"a\\x01b\""

let%test "quoted \"\\xff\" is \"\\\"\\\\xff\\\"\"" =
  String.equal (quoted "\xff") "\"\\xff\""

let%test "\xc3\xa9" = String.equal (quoted "\xc3\xa9") "`\xc3\xa9`"
let%test "quoted \"\\\"\" is \"`\\\"`\"" = String.equal (quoted "\"") "`\"`"
let%test "quoted_token EOF is \"EOF\"" = String.equal (quoted_token EOF) "EOF"
let%test "\"`\"" = String.equal (quoted_token BckQuote) "\"`\""
let%test "not pos_after 0 invalid_pos" = not (pos_after 0 invalid_pos)
let%test "pos_after 1 invalid_pos" = pos_after 1 invalid_pos
let%test "not pos_after 5 recovered_pos" = not (pos_after 5 recovered_pos)
let%test "not pos_after invalid_pos 0" = not (pos_after invalid_pos 0)
let%test "valid_name \"_a1\"" = valid_name "_a1"
let%test "not valid_name \"1a\"" = not (valid_name "1a")
let%test "not valid_name \"\"" = not (valid_name "")
let%test "number_literal \"12\"" = number_literal "12"
let%test "not number_literal \"\"" = not (number_literal "")

(* [quoted] prints as Go's [%#q]: the code points which are not printable
   are escaped, and each invalid byte is one rune. The expected texts are
   those of Go. *)
let%test
    "[quoted] prints as Go's [%#q]: the code points which are not printable..."
    =
  List.for_all
    (fun ((s, expected) : string * string) ->
      String.equal (Bash_parser_state.quoted s) expected
      ||
      (Printf.eprintf "%S: %s\n" s (Bash_parser_state.quoted s);
       false))
    [
      ("]\xef\xbb\xbf]", "\"]\\ufeff]\"");
      ( "\xef\xbb\xbf\xc2\xa0\xc2\x85\xe2\x80\xa8\xf3\xa0\x80\x81\xc3\xa9\xf0\x9f\x98\x80\xef\xbf\xbd",
        "\"\\ufeff\\u00a0\\u0085\\u2028\\U000e0001\xc3\xa9\xf0\x9f\x98\x80\xef\xbf\xbd\""
      );
      ("\t\xc2\xa0", "`\t\xc2\xa0`");
      ("\xe2@\xe2\x80\xa8", "\"\\xe2@\\u2028\"");
      ("\xf0\x9f\x98\xc2\xad", "\"\\xf0\\x9f\\x98\\u00ad\"");
      ("\xef\xbb\xbf\xf4\x8f\xbf\xbf", "\"\\ufeff\\U0010ffff\"");
      (* [can_backquote]: a delete byte, a truncated sequence, and a
         backquote after a character of two bytes *)
      ("x\x7fy", "\"x\\x7fy\"");
      ("\xef\xbb", "\"\\xef\\xbb\"");
      ("\xc3\xa9`", "\"\xc3\xa9`\"");
    ]

(* Bash_source: the offset of the next rune past an escaped newline whose
   carriage return and newline a gap separates, and the end of the rune
   before a newline after [\]NUL[\], which is no escaped newline: [rune]
   drops the null byte, so that the backslash before the newline follows a
   backslash. The controls: without the gap, and without the null byte. *)
let%test "Bash_source.rune_from and rune_end_before" =
  let gapped = Unit_bash_helpers.gap_source [ "a\\\r"; "\nb" ] in
  let plain = Unit_bash_helpers.source "a\\\r\nb" in
  let nul = Unit_bash_helpers.source "\\\000\\\nb" in
  let escaped = Unit_bash_helpers.source "x\\\nb" in
  Option.equal Int.equal (Bash_source.rune_from gapped ~limit:9 1) (Some 7)
  && Option.equal Int.equal (Bash_source.rune_from plain ~limit:6 1) (Some 4)
  && Int.equal (Bash_source.rune_end_before nul 4) 4
  && Int.equal (Bash_source.rune_end_before escaped 3) 1
