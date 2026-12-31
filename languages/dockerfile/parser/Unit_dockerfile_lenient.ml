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

(* Lines that docker build would read as instructions of unknown keywords
   continue the instruction before them. *)

let%test "a line that ends with an escaped escape character continues" =
  pairs_equal
    (readings l "FROM a\nRUN echo a \\\\ \n  && echo b\nRUN c\n")
    [ ("FROM", [ "a" ]); ("RUN", [ "echo a   && echo b" ]); ("RUN", [ "c" ]) ]
  && List.is_empty (parse l "FROM a\nRUN echo a \\\\ \n  && echo b\n").errors

let%test "a quoted string that spans lines continues with its newlines" =
  pairs_equal
    (readings l "FROM a\nRUN echo '<a>\n<b>' > f\nCOPY x y\n")
    [
      ("FROM", [ "a" ]);
      ("RUN", [ "echo '<a>\n<b>' > f" ]);
      ("COPY", [ "x"; "y" ]);
    ]

let%test "an escaped escape character before an instruction ends the line" =
  pairs_equal
    (readings l "FROM a\nRUN echo \\\\\n# c\n\nrun b\n")
    [ ("FROM", [ "a" ]); ("RUN", [ "echo \\\\" ]); ("run", [ "b" ]) ]

let%test "the lines of a here-document body do not continue the instruction" =
  pairs_equal
    (readings l "FROM a\nRUN cat <<EOF \\\\\nbody\nEOF\n")
    [ ("FROM", [ "a" ]); ("RUN", [ "cat <<EOF \\\\" ]) ]
  && List.equal
       (fun ((n1, b1) : string * string) ((n2, b2) : string * string) ->
         String.equal n1 n2 && String.equal b1 b2)
       (List.map
          (fun
            ((name, _, _, _, body) : string * string * bool * bool * string)
          -> (name, body))
          (here_documents l "RUN cat <<EOF \\\\\nbody\nEOF\n"))
       [ ("EOF", "body\n") ]

let%test
    "only an escaped escape character continues an instruction that is not \
     shell text" =
  pairs_equal
    (readings l "FROM a\nLABEL a=1 \\\\\n  b=2\nRUN c\n")
    [
      ("FROM", [ "a" ]);
      ("LABEL", [ "a"; "1"; "="; "b"; "2"; "=" ]);
      ("RUN", [ "c" ]);
    ]
  && pairs_equal
       (readings l "FROM a\nLABEL a=1\n  b=2\n")
       [ ("FROM", [ "a" ]); ("LABEL", [ "a"; "1"; "=" ]); ("b=2", [ "" ]) ]

(* The next instruction is recognised on its logical line, as docker build
   reads it, so that a file that docker build accepts reads as before. *)
let%test "an instruction whose keyword continues ends the shell text" =
  List.for_all
    (fun (text : string) ->
      pairs_equal (readings l text)
        [ ("FROM", [ "a" ]); ("RUN", [ "echo a" ]); ("RUN", [ "echo b" ]) ])
    [
      "FROM a\nRUN echo a\nRUN\\\n  echo b\n";
      "FROM a\nRUN echo a\nRU\\\nN echo b\n";
      "FROM a\nRUN echo a\n\\\nRUN echo b\n";
    ]

let%test "a cross_build instruction ends the shell text" =
  pairs_equal
    (readings l "FROM a\nRUN echo a\ncross_build_start\nRUN echo b\n")
    [
      ("FROM", [ "a" ]);
      ("RUN", [ "echo a" ]);
      ("cross_build_start", [ "" ]);
      ("RUN", [ "echo b" ]);
    ]

(* The body of a here-document starts after the line of its marker, which
   the lines taken by the continuation would have passed. *)
let%test "lines with a here-document marker do not continue the shell text" =
  List.length
    (parse l
       "FROM a\nRUN echo 'a\nb' && cat <<EOF\nx\nEOF\nCOPY x y\nRUN echo b\n")
      .instructions
  > 3
