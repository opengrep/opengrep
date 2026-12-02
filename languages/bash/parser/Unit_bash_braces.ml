(* Tests of Bash_braces, derived from upstream's syntax/braces_test.go and
   from the words of expand/braces_test.go. A part is printed as its
   value or "part", and the byte offsets of its start and end; a brace
   expansion as "{" (or "{.." for a sequence) with the offsets of its
   braces and its elements in brackets. *)

open AST_bash

let file : Fpath.t = Fpath.v "test.sh"

let tok_range (tok : tok) : int * int =
  let start = Tok.bytepos_of_tok tok in
  (start, start + String.length (Tok.content_of_tok tok))

let rec dump (parts : word_part list) : string =
  parts
  |> List.map (fun (part : word_part) ->
      match part with
      | Lit (value, tok) ->
          let start, end_ = tok_range tok in
          Printf.sprintf "\"%s\"@%d-%d" value start end_
      | BraceExp { lbrace; rbrace; sequence; elems } ->
          let start, _ = tok_range lbrace and _, end_ = tok_range rbrace in
          Printf.sprintf "{%s@%d-%d%s}"
            (if sequence then ".." else "")
            start end_
            (String.concat ""
               (List.map
                  (fun (elem : word) ->
                    Printf.sprintf " [%s]" (dump elem.parts))
                  elems))
      | SglQuoted { left; right; _ } ->
          let start, _ = tok_range left and _, end_ = tok_range right in
          Printf.sprintf "part@%d-%d" start end_
      | _ -> "unexpected part")
  |> String.concat " "

let check (src : Bash_source.t) (parts : word_part list)
    (expected : string option) : unit =
  let got =
    Option.map
      (fun (w : word) -> dump w.parts)
      (Bash_braces.split_braces src { parts })
  in
  if not (Option.equal String.equal got expected) then
    failwith
      (Printf.sprintf "%s: got %s, expected %s" (dump parts)
         (Option.value got ~default:"None")
         (Option.value expected ~default:"None"))

let lit (src : Bash_source.t) (value : string) (start : int) (end_ : int) :
    word_part =
  Lit (value, Bash_source.tok src ~start ~end_)

(* A part which is not a literal, covering the source bytes from start to
   end_. *)
let other (src : Bash_source.t) (start : int) (end_ : int) : word_part =
  SglQuoted
    {
      left = Bash_source.tok src ~start ~end_:(start + 1);
      right = Bash_source.tok src ~start:(end_ - 1) ~end_;
      dollar = false;
      value = ("", Bash_source.tok src ~start:(start + 1) ~end_:(end_ - 1));
    }

(* A word of one literal whose value is its source text. *)
let check_lit (text : string) (expected : string option) : unit =
  let src = Bash_source.of_string ~file text in
  check src [ lit src text 0 (String.length text) ] expected

let%test_unit "a{b" = check_lit {|a{b|} None
let%test_unit "a}b" = check_lit {|a}b|} None

let%test_unit "{a,b{c,d}" =
  check_lit {|{a,b{c,d}|} (Some {|"{a,b"@0-4 {@4-9 ["c"@5-6] ["d"@7-8]}|})

let%test_unit "{a{b" = check_lit {|{a{b|} None
let%test_unit "a{}" = check_lit {|a{}|} None
let%test_unit "a{b}" = check_lit {|a{b}|} None

let%test_unit "a{b,c}" =
  check_lit {|a{b,c}|} (Some {|"a"@0-1 {@1-6 ["b"@2-3] ["c"@4-5]}|})

let%test_unit "{foo},1}" =
  check_lit {|{foo},1}|} (Some {|{@0-8 ["foo}"@1-5] ["1"@6-7]}|})

let%test_unit "{a},b}" =
  check_lit {|{a},b}|} (Some {|{@0-6 ["a}"@1-3] ["b"@4-5]}|})

let%test_unit "{{a}},b}" =
  check_lit {|{{a}},b}|} (Some {|{@0-8 ["{a}}"@1-5] ["b"@6-7]}|})

let%test_unit "{a..},b}" =
  check_lit {|{a..},b}|} (Some {|{@0-8 ["a..}"@1-5] ["b"@6-7]}|})

let%test_unit "x{a},b}" =
  check_lit {|x{a},b}|} (Some {|"x"@0-1 {@1-7 ["a}"@2-4] ["b"@5-6]}|})

let%test_unit "{x{a},b}" =
  check_lit {|{x{a},b}|} (Some {|{@0-8 ["x{a}"@1-5] ["b"@6-7]}|})

let%test_unit "{a..c},d}" =
  check_lit {|{a..c},d}|} (Some {|{..@0-6 ["a"@1-2] ["c"@4-5]} ",d}"@6-9|})

let%test_unit "{},a}" = check_lit {|{},a}|} None

let%test_unit "x{},a}" =
  check_lit {|x{},a}|} (Some {|"x"@0-1 {@1-6 ["}"@2-3] ["a"@4-5]}|})

let%test_unit "{a,b}{},c}" =
  check_lit {|{a,b}{},c}|} (Some {|{@0-5 ["a"@1-2] ["b"@3-4]} "{},c}"@5-10|})

let%test_unit "a{à,世界}" =
  check_lit {|a{à,世界}|} (Some {|"a"@0-1 {@1-12 ["à"@2-4] ["世界"@5-11]}|})

let%test_unit "a{b,c}d{e,f}g" =
  check_lit {|a{b,c}d{e,f}g|}
    (Some
       {|"a"@0-1 {@1-6 ["b"@2-3] ["c"@4-5]} "d"@6-7 {@7-12 ["e"@8-9] ["f"@10-11]} "g"@12-13|})

let%test_unit "a{b{x,y},c}d" =
  check_lit {|a{b{x,y},c}d|}
    (Some
       {|"a"@0-1 {@1-11 ["b"@2-3 {@3-8 ["x"@4-5] ["y"@6-7]}] ["c"@9-10]} "d"@11-12|})

let%test_unit "a{1,2,3,4,5}" =
  check_lit {|a{1,2,3,4,5}|}
    (Some
       {|"a"@0-1 {@1-12 ["1"@2-3] ["2"@4-5] ["3"@6-7] ["4"@8-9] ["5"@10-11]}|})

let%test_unit "a{1.." = check_lit {|a{1..|} None
let%test_unit "a{1..4" = check_lit {|a{1..4|} None
let%test_unit "a{1.4}" = check_lit {|a{1.4}|} None

let%test_unit "{a,b}{1..4" =
  check_lit {|{a,b}{1..4|} (Some {|{@0-5 ["a"@1-2] ["b"@3-4]} "{1..4"@5-10|})

let%test_unit "a{1..4}" =
  check_lit {|a{1..4}|} (Some {|"a"@0-1 {..@1-7 ["1"@2-3] ["4"@5-6]}|})

let%test_unit "a{1..2}b{4..5}c" =
  check_lit {|a{1..2}b{4..5}c|}
    (Some
       {|"a"@0-1 {..@1-7 ["1"@2-3] ["2"@5-6]} "b"@7-8 {..@8-14 ["4"@9-10] ["5"@12-13]} "c"@14-15|})

let%test_unit "a{1..f}" = check_lit {|a{1..f}|} None

let%test_unit "a{c..f}" =
  check_lit {|a{c..f}|} (Some {|"a"@0-1 {..@1-7 ["c"@2-3] ["f"@5-6]}|})

let%test_unit "a{H..K}" =
  check_lit {|a{H..K}|} (Some {|"a"@0-1 {..@1-7 ["H"@2-3] ["K"@5-6]}|})

let%test_unit "a{-..f}" = check_lit {|a{-..f}|} None
let%test_unit "a{3..-}" = check_lit {|a{3..-}|} None

let%test_unit "a{1..10..3}" =
  check_lit {|a{1..10..3}|}
    (Some {|"a"@0-1 {..@1-11 ["1"@2-3] ["10"@5-7] ["3"@9-10]}|})

let%test_unit "a{4..1..-2}" =
  check_lit {|a{4..1..-2}|}
    (Some {|"a"@0-1 {..@1-11 ["4"@2-3] ["1"@5-6] ["-2"@8-10]}|})

let%test_unit "{-03..3..3}" =
  check_lit {|{-03..3..3}|}
    (Some {|{..@0-11 ["-03"@1-4] ["3"@6-7] ["3"@9-10]}|})

let%test_unit "a{d..k..n}" = check_lit {|a{d..k..n}|} None

let%test_unit "{1,2..3}" =
  check_lit {|{1,2..3}|} (Some {|{@0-8 ["1"@1-2] ["2..3"@3-7]}|})

let%test_unit "{1..2,3}" =
  check_lit {|{1..2,3}|} (Some {|{@0-8 ["1..2"@1-5] ["3"@6-7]}|})

let%test_unit "{1..2..3,4}" =
  check_lit {|{1..2..3,4}|} (Some {|{@0-11 ["1..2..3"@1-8] ["4"@9-10]}|})

let%test_unit "a{1..2..3..4}" = check_lit {|a{1..2..3..4}|} None
let%test_unit "{1..2{a,b}}" = check_lit {|{1..2{a,b}}|} None

let%test_unit "{x..2{a,b}}" =
  check_lit {|{x..2{a,b}}|}
    (Some {|"{x..2"@0-5 {@5-10 ["a"@6-7] ["b"@8-9]} "}"@10-11|})

let%test_unit "{a.{x,y}..b}" = check_lit {|{a.{x,y}..b}|} None

let%test_unit "{9223372036854775806..9223372036854775807}" =
  check_lit {|{9223372036854775806..9223372036854775807}|}
    (Some
       {|{..@0-42 ["9223372036854775806"@1-20] ["9223372036854775807"@22-41]}|})

let%test_unit "{-9223372036854775807..-9223372036854775808}" =
  check_lit {|{-9223372036854775807..-9223372036854775808}|}
    (Some
       {|{..@0-44 ["-9223372036854775807"@1-21] ["-9223372036854775808"@23-43]}|})

let%test_unit "{1..9223372036854775808}" =
  check_lit {|{1..9223372036854775808}|} None

let%test_unit "{+1..3}" =
  check_lit {|{+1..3}|} (Some {|{..@0-7 ["+1"@1-3] ["3"@5-6]}|})

let%test_unit "{1\\..3}" = check_lit {|{1\..3}|} None
let%test_unit "{a\\,b}" = check_lit {|{a\,b}|} None
let%test_unit "{a,b\\}" = check_lit {|{a,b\}|} None
let%test_unit "x\\{a,b}" = check_lit {|x\{a,b}|} None

let%test_unit "{a,\\{b,c}" =
  check_lit {|{a,\{b,c}|} (Some {|{@0-9 ["a"@1-2] ["\{b"@3-6] ["c"@7-8]}|})

let%test_unit "{1..3\\..2}" = check_lit {|{1..3\..2}|} None

let%test_unit "foo{bar,baz}qux" =
  check_lit {|foo{bar,baz}qux|}
    (Some {|"foo"@0-3 {@3-12 ["bar"@4-7] ["baz"@8-11]} "qux"@12-15|})

let%test_unit "{,a}" = check_lit {|{,a}|} (Some {|{@0-4 [] ["a"@2-3]}|})
let%test_unit "{a,}" = check_lit {|{a,}|} (Some {|{@0-4 ["a"@1-2] []}|})

let%test_unit "{1..3}" =
  check_lit {|{1..3}|} (Some {|{..@0-6 ["1"@1-2] ["3"@4-5]}|})

let%test_unit "{a,{b,c}}" =
  check_lit {|{a,{b,c}}|}
    (Some {|{@0-9 ["a"@1-2] [{@3-8 ["b"@4-5] ["c"@6-7]}]}|})

let%test_unit "x{a,b}{c,d}" =
  check_lit {|x{a,b}{c,d}|}
    (Some {|"x"@0-1 {@1-6 ["a"@2-3] ["b"@4-5]} {@6-11 ["c"@7-8] ["d"@9-10]}|})

let%test_unit "{a b,c}" =
  check_lit {|{a b,c}|} (Some {|{@0-7 ["a b"@1-4] ["c"@5-6]}|})

let%test_unit "{ a,b}" = check_lit {|{ a,b}|} None

let%test_unit "{a,b }" =
  check_lit {|{a,b }|} (Some {|{@0-6 ["a"@1-2] ["b "@3-5]}|})

let%test_unit "a{ ,b}" =
  check_lit {|a{ ,b}|} (Some {|"a"@0-1 {@1-6 [" "@2-3] ["b"@4-5]}|})

let%test_unit "x {a,b}" =
  check_lit {|x {a,b}|} (Some {|"x "@0-2 {@2-7 ["a"@3-4] ["b"@5-6]}|})

let%test_unit "{a,b} {c,d}" =
  check_lit {|{a,b} {c,d}|}
    (Some {|{@0-5 ["a"@1-2] ["b"@3-4]} " "@5-6 {@6-11 ["c"@7-8] ["d"@9-10]}|})

let%test_unit "{a,{ }" = check_lit {|{a,{ }|} None

let%test_unit "{a,{}}" =
  check_lit {|{a,{}}|} (Some {|{@0-6 ["a"@1-2] ["{}"@3-5]}|})

let%test_unit "{a,{},b}" =
  check_lit {|{a,{},b}|} (Some {|{@0-8 ["a"@1-2] ["{}"@3-5] ["b"@6-7]}|})

let%test_unit "check_lit \"{a,\\n{b}\" None" = check_lit "{a,\n{b}" None

let%test_unit "\"a\"@0-1 {@1-7 [\"b\"@2-3] [part@4-6]} \"c\"@7-8" =
  let src = Bash_source.of_string ~file "a{b,$x}c" in
  check src
    [ lit src "a{b," 0 4; other src 4 6; lit src "}c" 6 8 ]
    (Some {|"a"@0-1 {@1-7 ["b"@2-3] [part@4-6]} "c"@7-8|})

let%test_unit "part@0-3 {@3-8 [\"a\"@4-5] [\"b\"@6-7]}" =
  let src = Bash_source.of_string ~file "'{'{a,b}" in
  check src
    [ other src 0 3; lit src "{a,b}" 3 8 ]
    (Some {|part@0-3 {@3-8 ["a"@4-5] ["b"@6-7]}|})

(* Positions after an escaped newline are approximate, as a literal's
   value drops it, but the word still ends where the literal does. *)
let%test_unit "\"a\"@0-1 {@1-8 [\"b\"@2-3] [\"c\"@4-5]}" =
  let src = Bash_source.of_string ~file "a\\\n{b,c}" in
  check src
    [ lit src "a{b,c}" 0 8 ]
    (Some {|"a"@0-1 {@1-8 ["b"@2-3] ["c"@4-5]}|})

(* The braces are tokens of their own source bytes. *)
let%test "x{a,b}" =
  let src = Bash_source.of_string ~file "x{a,b}" in
  match Bash_braces.split_braces src { parts = [ lit src "x{a,b}" 0 6 ] } with
  | Some { parts = [ _; BraceExp { lbrace; rbrace; _ } ] } ->
      String.equal (Tok.content_of_tok lbrace) "{"
      && String.equal (Tok.content_of_tok rbrace) "}"
  | _ -> false

(* Nesting deeper than the parser's maxNesting is left literal so that a
   long word cannot overflow the stack, plus one level for expand's
   limit. *)
let%test
    "Nesting deeper than the parser's maxNesting is left literal so that a ..."
    =
  let want_depth = Bash_parser_state.max_nesting + 1 in
  let depth = want_depth * 2 in
  let text =
    Unit_bash_helpers.repeated depth "{a," ^ "a" ^ String.make depth '}'
  in
  let src = Bash_source.of_string ~file text in
  let rec levels (parts : word_part list) (got : int) : int option =
    match parts with
    | [ BraceExp { elems = [ _; second ]; _ } ] -> levels second.parts (got + 1)
    | [ Lit (value, _) ] when String.starts_with ~prefix:"{a," value -> Some got
    | _ -> None
  in
  match
    Bash_braces.split_braces src
      { parts = [ lit src text 0 (String.length text) ] }
  with
  | Some word -> Option.equal Int.equal (levels word.parts 0) (Some want_depth)
  | None -> false

(* Many opening braces share the last closing brace as a sequence
   candidate, and each fails the loose check without rescanning the rest
   of the word. Both words are literal text, as in Bash. *)
let%test "many opening braces before one closing brace" =
  List.for_all
    (fun (suffix : string) ->
      let text = Unit_bash_helpers.repeated 300_000 "{a}" ^ suffix in
      let src = Bash_source.of_string ~file text in
      Option.is_none
        (Bash_braces.split_braces src
           { parts = [ lit src text 0 (String.length text) ] }))
    [ "..b}"; "\\...b}" ]
