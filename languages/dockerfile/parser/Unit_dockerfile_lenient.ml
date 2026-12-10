(* Tests of the reading of Dockerfiles with [Lenient] strictness: it reads
   what [Upstream] reads in the same way, and recovers from each error of
   [Upstream], which it reports at the range of the source it concerns. *)

open Dockerfile_tree
open Unit_dockerfile_helpers

let l = Lenient

(* The errors of [text] with the source text of their ranges. *)
let errors (text : string) : (error_kind * string) list =
  List.map
    (fun (e : error) ->
      (e.kind, String.sub text e.range.start (e.range.end_ - e.range.start)))
    (parse l text).errors

let errors_equal (a : (error_kind * string) list)
    (b : (error_kind * string) list) : bool =
  List.equal
    (fun ((k1, t1) : error_kind * string) ((k2, t2) : error_kind * string) ->
      equal_error_kind k1 k2 && String.equal t1 t2)
    a b

let%test "a line longer than docker build reads is read" =
  let text = "FROM a\nRUN " ^ String.make 70000 'x' ^ "\nRUN c\n" in
  List.is_empty (parse l text).errors
  && Int.equal (List.length (parse l text).instructions) 3

let%test "a second directive of a name is ignored" =
  let text = "# escape=`\n# escape=\\\nFROM a\n" in
  let r = parse l text in
  Char.equal r.escape '`'
  && errors_equal (errors text)
       [ (Repeated_directive "escape", "# escape=\\") ]

let%test "directives are still recognised after one that is ignored" =
  let r = parse l "# escape=x\n# escape=`\nFROM a\n" in
  Char.equal r.escape '`' && Int.equal (List.length r.errors) 1

let%test "an invalid escape token leaves the default" =
  let text = "# escape=x\nFROM a\nRUN a \\\n b\n" in
  let r = parse l text in
  Char.equal r.escape '\\'
  && strings_equal
       (argument_values (List.nth r.instructions 1).arguments)
       [ "a  b" ]
  && errors_equal (errors text)
       [ (Invalid_escape "x", "# escape=x") ]

let%test "an unterminated here-document runs to the end of the input" =
  let text = "FROM a\nRUN <<EOF cat\nx\ny" in
  match parse l text with
  | { instructions = [ _; { here_documents = [ doc ]; last_line = 4; _ } ]; _ }
    ->
      String.equal
        (String.sub text doc.body.start (doc.body.end_ - doc.body.start))
        "x\ny"
      && Option.is_none doc.terminator
      && errors_equal (errors text) [ (Unterminated_here_document, "<<EOF") ]
  | _ -> false

let%test "the here-documents after an unterminated one are empty" =
  match parse l "FROM a\nRUN <<A <<B\nx\n" with
  | {
   instructions = [ _; { here_documents = [ _; b ]; _ } ];
   errors = [ _; _ ];
   _;
  } ->
      Int.equal b.body.start b.body.end_
  | _ -> false

let%test "a file without instructions is an empty program" =
  let r = parse l "# only a comment\n\n" in
  List.is_empty r.instructions && List.is_empty r.errors

let%test "an empty file is an empty program" =
  let r = parse l "" in
  List.is_empty r.instructions && List.is_empty r.errors

let%test "a JSON array with an element that is not a string is the other form" =
  let text = "FROM a\nRUN [\"a\", 1]\nVOLUME [[\"b\"]]\n" in
  match parse l text with
  | { instructions = [ _; run; volume ]; _ } ->
      strings_equal (argument_values run.arguments) [ "[\"a\", 1]" ]
      && strings_equal (argument_values volume.arguments) [ "[[\"b\"]]" ]
      && errors_equal (errors text)
           [
             (Json_element_not_string, "[\"a\", 1]");
             (Json_element_not_string, "[[\"b\"]]");
           ]
  | _ -> false

let%test "the pairs that parse are kept" =
  let text = "FROM a\nLABEL a=b c d=e\n" in
  strings_equal
    (argument_values (List.nth (parse l text).instructions 1).arguments)
    [ "a"; "b"; "="; "d"; "e"; "=" ]
  && errors_equal (errors text)
       [ (Pair_without_equal "c", "c") ]

let%test "a key without a value is kept without pairs" =
  let text = "FROM a\nENV a\nRUN b\n" in
  let r = parse l text in
  Int.equal (List.length r.instructions) 3
  && strings_equal (argument_values (List.nth r.instructions 1).arguments) []
  && errors_equal (errors text) [ (Key_without_value "ENV", "a") ]

let%test "flags keep the bytes of the source" =
  strings_equal
    (flag_values (second l "COPY --chown=\xc3\xa9 a b\n"))
    [ "--chown=\xc3\xa9" ]

let%test "a marker whose name does not parse is left out" =
  let text = "FROM a\nRUN <<A ${x:-\"a <<B\"} <<C\nA\nC\n" in
  match parse l text with
  | { instructions = [ _; { here_documents = [ a; c ]; _ } ]; _ } ->
      String.equal a.name "A" && String.equal c.name "C"
      && errors_equal (errors text)
           [ (Marker_rest ("B\"}", Unclosed_double_quote), "<<B\"}") ]
  | _ -> false

let%test "the reading is that of Upstream where Upstream succeeds" =
  List.for_all
    (fun (text : string) ->
      let a = parse Upstream text and b = parse l text in
      List.is_empty a.errors && List.is_empty b.errors
      && pairs_equal (readings Upstream text) (readings l text)
      && List.equal
           (fun (x : instruction) (y : instruction) ->
             Int.equal x.first_line y.first_line
             && Int.equal x.last_line y.last_line
             && Int.equal
                  (List.length x.here_documents)
                  (List.length y.here_documents))
           a.instructions b.instructions)
    [
      "# escape=`\nFROM a\nRUN a `\n  # c\n\n b\n";
      "FROM a\nRUN <<A <<-B cat\nx\nA\n\ty\n\tB\nENV a=b c=\"d e\"\n";
      "FROM a\nONBUILD COPY <<A /d\nx\nA\nHEALTHCHECK --retries=1 CMD [\"a\"]\n";
      "\\\nFROM a\nEXPOSE 1 2\nLABEL a b c\nARG a=1 b\n";
    ]

(* Linear time *)

let linear_inputs : (string * (int -> string) * int) list =
  let repeated = Unit_bash_helpers.repeated in
  [
    ( "a long line",
      (fun (n : int) -> "FROM a\nRUN " ^ repeated n "echo x; " ^ "\n"),
      1000 );
    ( "many continuations",
      (fun (n : int) ->
        "FROM a\nRUN a \\\n" ^ repeated n "  # c\n\n  b \\\n" ^ "c\n"),
      1000 );
    ( "many here-documents",
      (fun (n : int) -> "FROM a\n" ^ repeated n "RUN <<EOF\nx\nEOF\n"),
      1000 );
    ( "many markers on one line",
      (fun (n : int) ->
        "FROM a\nRUN cat "
        ^ String.concat " " (List.init n (Printf.sprintf "<<E%d"))
        ^ "\n"
        ^ String.concat "" (List.init n (Printf.sprintf "x\nE%d\n"))),
      1000 );
    ( "deep ONBUILD nesting",
      (fun (n : int) -> "FROM a\n" ^ repeated n "ONBUILD " ^ "RUN x\n"),
      1000 );
    ( "a long JSON array",
      (fun (n : int) -> "FROM a\nRUN [" ^ repeated n "\"a\", " ^ "\"b\"]\n"),
      1000 );
    ( "deep JSON nesting",
      (fun (n : int) -> "FROM a\nRUN " ^ repeated n "[" ^ repeated n "]" ^ "\n"),
      1000 );
    ( "nested unclosed expansions in a marker line",
      (fun (n : int) -> "FROM a\nRUN <<A " ^ repeated n "${x:-" ^ "\nA\n"),
      1000 );
    ( "many words without an equal sign",
      (fun (n : int) -> "FROM a\nLABEL a=b " ^ repeated n "c " ^ "\n"),
      1000 );
    ( "many flags",
      (fun (n : int) -> "FROM a\nCOPY " ^ repeated n "--chown=a:b " ^ "a b\n"),
      1000 );
  ]

let%test "the parse takes a time linear in the size of the input" =
  List.for_all
    (fun ((name, input, n) : string * (int -> string) * int) ->
      Unit_bash_helpers.linear input
        (fun (text : string) -> ignore (parse l text : result))
        n
      ||
      (Printf.eprintf "not linear: %s\n" name;
       false))
    linear_inputs
