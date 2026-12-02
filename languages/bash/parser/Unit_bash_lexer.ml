(* Tests of Bash_lexer. Each test reads a program with [next] and compares
   each token, its value if it is a literal, [pos] and [tok_end] with those
   of upstream's lexer on the same input, where [tok_end] is
   [litEnd(pos)] right after the token is read. Like upstream's parser,
   the driver reads the rune after a backquote and counts the open
   backquotes. Offsets are 0-based; [pos] is -1 before the first token. *)

open Bash_parser_state

let hooks : hooks =
  {
    do_heredocs = (fun (_ : t) -> failwith "do_heredocs");
    get_word = (fun (_ : t) -> failwith "get_word");
    either_index = (fun (_ : t) -> failwith "either_index");
  }

let state (text : string) (segments : Bash_source.segment array) : t =
  let src =
    Bash_source.make ~file:(Fpath.v "test.sh") ~text
      ~converters:(Pos.full_converters_str text)
      ~segments
  in
  make ~strictness:Upstream ~input_kind:Program ~recover_errors_max:0 hooks src

let whole (text : string) : Bash_source.segment array =
  [| { start = 0; end_ = String.length text } |]

type lexed = string * string * int * int

let show_lexed (lexed : lexed list) : string =
  lexed
  |> List.map (fun ((tok, value, pos, end_) : lexed) ->
      Printf.sprintf "(%S, %S, %d, %d)" tok value pos end_)
  |> String.concat "; "

let equal_lexed ((t1, v1, p1, e1) : lexed) ((t2, v2, p2, e2) : lexed) : bool =
  String.equal t1 t2 && String.equal v1 v2 && Int.equal p1 p2 && Int.equal e1 e2

let tokens (st : t) : lexed list =
  let rec loop (count : int) (acc : lexed list) : lexed list =
    Bash_lexer.next st;
    let value = if Bash_token.is_lit st.tok then st.val_ else "" in
    let acc = (Bash_token.to_string st.tok, value, st.pos, st.tok_end) :: acc in
    let hdoc_closed =
      match st.hdoc_stops with
      | None :: _ -> true
      | _ -> false
    in
    if Bash_token.equal_token st.tok EOF || count >= 99 || hdoc_closed then
      List.rev acc
    else (
      if Bash_token.equal_token st.tok BckQuote then (
        if backquote_end st then st.open_bquotes <- st.open_bquotes - 1
        else st.open_bquotes <- st.open_bquotes + 1;
        ignore (Bash_lexer.rune st));
      loop (count + 1) acc)
  in
  loop 0 []

let check_lexed (st : t) (expected : lexed list) : bool =
  let actual = tokens st in
  List.equal equal_lexed actual expected
  ||
  (prerr_endline ("unexpected tokens: " ^ show_lexed actual);
   false)

let start (st : t) (quote : quote_state) (stop : string option) : unit =
  ignore (Bash_lexer.rune st);
  st.quote <- quote;
  st.hdoc_stops <- Option.to_list (Option.map Option.some stop)

let check (quote : quote_state) (stop : string option) (text : string)
    (expected : lexed list) : bool =
  let st = state text (whole text) in
  start st quote stop;
  check_lexed st expected

let check_segments (text : string) (segments : Bash_source.segment array)
    (expected : lexed list) : bool =
  let st = state text segments in
  start st NoState None;
  check_lexed st expected

let check_error (text : string) (expected_pos : int) : bool =
  let st = state text (whole text) in
  match
    start st NoState None;
    tokens st
  with
  | _ -> false
  | exception Parse_failure err -> (
      match err with
      | Parse_error { pos; text; _ } ->
          Int.equal pos expected_pos
          && String.equal text "invalid UTF-8 encoding"
      | _ -> false)

(* [expected]: the value of the word and the offsets of its literal;
   [close]: the offset and text of [hdoc_close_pos]. *)
let check_quoted (quote : quote_state) (stop : string) (text : string)
    (expected : (string * int * int) option) (close : (int * string) option)
    (closed : bool) : bool =
  let st = state text (whole text) in
  start st quote (Some stop);
  let word = Bash_lexer.quoted_hdoc_word st in
  let word_ok =
    match (word, expected) with
    | None, None -> true
    | Some { parts = [ Lit (value, tok) ] }, Some (value', pos', end') ->
        let pos = Tok.bytepos_of_tok tok in
        String.equal value value' && Int.equal pos pos'
        && Int.equal (pos + String.length (Tok.content_of_tok tok)) end'
    | _ -> false
  in
  let close_ok =
    match (st.hdoc_close_pos, close) with
    | None, None -> true
    | Some tok, Some (pos, content) ->
        Int.equal (Tok.bytepos_of_tok tok) pos
        && String.equal (Tok.content_of_tok tok) content
    | _ -> false
  in
  let closed_ok =
    match st.hdoc_stops with
    | None :: _ -> closed
    | _ -> not closed
  in
  word_ok && close_ok && closed_ok

(* Expected values from upstream's lexer. *)

let%test "foo bar" =
  check NoState None "foo bar"
    [ ("LitWord", "foo", 0, 3); ("LitWord", "bar", 4, 7); ("EOF", "", 4, 7) ]

let%test "a;b&&c||d|e&f" =
  check NoState None "a;b&&c||d|e&f"
    [
      ("LitWord", "a", 0, 1);
      (";", "", 1, 2);
      ("LitWord", "b", 2, 3);
      ("&&", "", 3, 5);
      ("LitWord", "c", 5, 6);
      ("||", "", 6, 8);
      ("LitWord", "d", 8, 9);
      ("|", "", 9, 10);
      ("LitWord", "e", 10, 11);
      ("&", "", 11, 12);
      ("LitWord", "f", 12, 13);
      ("EOF", "", 12, 13);
    ]

let%test "a |& b ;; c ;& d ;;& e" =
  check NoState None "a |& b ;; c ;& d ;;& e"
    [
      ("LitWord", "a", 0, 1);
      ("|&", "", 2, 4);
      ("LitWord", "b", 5, 6);
      (";;", "", 7, 9);
      ("LitWord", "c", 10, 11);
      (";&", "", 12, 14);
      ("LitWord", "d", 15, 16);
      (";;&", "", 17, 20);
      ("LitWord", "e", 21, 22);
      ("EOF", "", 21, 22);
    ]

let%test "( ) (( $( $(( ${ $[ $' $\" $x" =
  check NoState None "( ) (( $( $(( ${ $[ $' $\" $x"
    [
      ("(", "", 0, 1);
      (")", "", 2, 3);
      ("((", "", 4, 6);
      ("$(", "", 7, 9);
      ("$((", "", 10, 13);
      ("${", "", 14, 16);
      ("$[", "", 17, 19);
      ("$'", "", 20, 22);
      ("$\"", "", 23, 25);
      ("$", "", 26, 27);
      ("LitWord", "x", 27, 28);
      ("EOF", "", 27, 28);
    ]

let%test "a>b >>c <d <>e <&f >&g >|h >>|i <<j <<-k <<<l &>m &>|n &>>o ..." =
  check NoState None
    "a>b >>c <d <>e <&f >&g >|h >>|i <<j <<-k <<<l &>m &>|n &>>o &>>|p <(q >(r"
    [
      ("LitWord", "a", 0, 1);
      (">", "", 1, 2);
      ("LitWord", "b", 2, 3);
      (">>", "", 4, 6);
      ("LitWord", "c", 6, 7);
      ("<", "", 8, 9);
      ("LitWord", "d", 9, 10);
      ("<>", "", 11, 13);
      ("LitWord", "e", 13, 14);
      ("<&", "", 15, 17);
      ("LitWord", "f", 17, 18);
      (">&", "", 19, 21);
      ("LitWord", "g", 21, 22);
      (">|", "", 23, 25);
      ("LitWord", "h", 25, 26);
      (">>|", "", 27, 30);
      ("LitWord", "i", 30, 31);
      ("<<", "", 32, 34);
      ("LitWord", "j", 34, 35);
      ("<<-", "", 36, 39);
      ("LitWord", "k", 39, 40);
      ("<<<", "", 41, 44);
      ("LitWord", "l", 44, 45);
      ("&>", "", 46, 48);
      ("LitWord", "m", 48, 49);
      ("&>|", "", 50, 53);
      ("LitWord", "n", 53, 54);
      ("&>>", "", 55, 58);
      ("LitWord", "o", 58, 59);
      ("&>>|", "", 60, 64);
      ("LitWord", "p", 64, 65);
      ("<(", "", 66, 68);
      ("LitWord", "q", 68, 69);
      (">(", "", 70, 72);
      ("LitWord", "r", 72, 73);
      ("EOF", "", 72, 73);
    ]

let%test "2>a {fd}>b {a[1]}>c x>d" =
  check NoState None "2>a {fd}>b {a[1]}>c x>d"
    [
      ("LitRedir", "2", 0, 1);
      (">", "", 1, 2);
      ("LitWord", "a", 2, 3);
      ("LitRedir", "{fd}", 4, 8);
      (">", "", 8, 9);
      ("LitWord", "b", 9, 10);
      ("LitRedir", "{a[1]}", 11, 17);
      (">", "", 17, 18);
      ("LitWord", "c", 18, 19);
      ("LitWord", "x", 20, 21);
      (">", "", 21, 22);
      ("LitWord", "d", 22, 23);
      ("EOF", "", 22, 23);
    ]

let%test "a=b c=(d) =( @(x) *(y) +(z) ?(w) !(v) @() e[1] [x]" =
  check NoState None "a=b c=(d) =( @(x) *(y) +(z) ?(w) !(v) @() e[1] [x]"
    [
      ("LitWord", "a=b", 0, 3);
      ("LitWord", "c=", 4, 6);
      ("(", "", 6, 7);
      ("LitWord", "d", 7, 8);
      (")", "", 8, 9);
      ("=(", "", 10, 12);
      ("@(", "", 13, 15);
      ("LitWord", "x", 15, 16);
      (")", "", 16, 17);
      ("*(", "", 18, 20);
      ("LitWord", "y", 20, 21);
      (")", "", 21, 22);
      ("+(", "", 23, 25);
      ("LitWord", "z", 25, 26);
      (")", "", 26, 27);
      ("?(", "", 28, 30);
      ("LitWord", "w", 30, 31);
      (")", "", 31, 32);
      ("!(", "", 33, 35);
      ("LitWord", "v", 35, 36);
      (")", "", 36, 37);
      ("LitWord", "@", 38, 39);
      ("(", "", 39, 40);
      (")", "", 40, 41);
      ("Lit", "e", 42, 43);
      ("LitWord", "[1]", 43, 46);
      ("LitWord", "[x]", 47, 50);
      ("EOF", "", 47, 50);
    ]

let%test "'a b' \"c\"" =
  check NoState None "'a b' \"c\""
    [
      ("'", "", 0, 1);
      ("LitWord", "a", 1, 2);
      ("Lit", "b", 3, 4);
      ("'", "", 4, 5);
      ("\"", "", 6, 7);
      ("Lit", "c", 7, 8);
      ("\"", "", 8, 9);
      ("EOF", "", 8, 9);
    ]

let%test "foo\\\nbar" =
  check NoState None "foo\\\nbar"
    [ ("LitWord", "foobar", 0, 8); ("EOF", "", 0, 8) ]

let%test "foo\\\n" =
  check NoState None "foo\\\n" [ ("LitWord", "foo", 0, 3); ("EOF", "", 0, 3) ]

let%test "foo \\\n" =
  check NoState None "foo \\\n" [ ("LitWord", "foo", 0, 3); ("EOF", "", 0, 4) ]

let%test "foo \\\n bar" =
  check NoState None "foo \\\n bar"
    [ ("LitWord", "foo", 0, 3); ("LitWord", "bar", 7, 10); ("EOF", "", 7, 10) ]

let%test "a\\\n\\\nb c" =
  check NoState None "a\\\n\\\nb c"
    [ ("LitWord", "ab", 0, 6); ("LitWord", "c", 7, 8); ("EOF", "", 7, 8) ]

let%test "a\\\r\nb c" =
  check NoState None "a\\\r\nb c"
    [ ("LitWord", "ab", 0, 5); ("LitWord", "c", 6, 7); ("EOF", "", 6, 7) ]

let%test "a\r\nb\r\n" =
  check NoState None "a\r\nb\r\n"
    [
      ("LitWord", "a", 0, 1);
      ("Newl", "", 0, 1);
      ("LitWord", "b", 3, 4);
      ("Newl", "", 3, 4);
      ("EOF", "", 3, 6);
    ]

let%test "a\x00b \x00c" =
  check NoState None "a\x00b \x00c"
    [ ("LitWord", "ab", 0, 3); ("LitWord", "c", 5, 6); ("EOF", "", 5, 6) ]

let%test "a\n\n\nb" =
  check NoState None "a\n\n\nb"
    [
      ("LitWord", "a", 0, 1);
      ("Newl", "", 0, 1);
      ("LitWord", "b", 4, 5);
      ("EOF", "", 4, 5);
    ]

let%test "a # comment\nb" =
  check NoState None "a # comment\nb"
    [
      ("LitWord", "a", 0, 1);
      ("Newl", "", 2, 11);
      ("LitWord", "b", 12, 13);
      ("EOF", "", 12, 13);
    ]

let%test "#c\\\nb" =
  check NoState None "#c\\\nb"
    [ ("Newl", "", 0, 3); ("LitWord", "b", 4, 5); ("EOF", "", 4, 5) ]

let%test "a#b $x#y" =
  check NoState None "a#b $x#y"
    [
      ("LitWord", "a#b", 0, 3);
      ("$", "", 4, 5);
      ("LitWord", "x#y", 5, 8);
      ("EOF", "", 5, 8);
    ]

let%test "\\ a\\$b" =
  check NoState None "\\ a\\$b"
    [ ("LitWord", "\\ a\\$b", 0, 6); ("EOF", "", 0, 6) ]

let%test "\"é ü\" read in NoState" =
  check NoState None "é ü"
    [ ("LitWord", "é", 0, 2); ("LitWord", "ü", 3, 5); ("EOF", "", 3, 5) ]

let%test "\"`a`\" read in NoState" =
  check NoState None "`a`"
    [ ("`", "", 0, 1); ("Lit", "a", 1, 2); ("`", "", 2, 3); ("EOF", "", 2, 3) ]

let%test "`a \\`b\\` c`" =
  check NoState None "`a \\`b\\` c`"
    [
      ("`", "", 0, 1);
      ("LitWord", "a", 1, 2);
      ("`", "", 4, 5);
      ("Lit", "b", 5, 7);
      ("`", "", 7, 8);
      ("Lit", "c", 9, 10);
      ("`", "", 10, 11);
      ("EOF", "", 10, 11);
    ]

let%test "`echo \\$x \\\\ y`" =
  check NoState None "`echo \\$x \\\\ y`"
    [
      ("`", "", 0, 1);
      ("LitWord", "echo", 1, 5);
      ("$", "", 7, 8);
      ("LitWord", "x", 8, 9);
      ("Lit", "\\ y", 11, 14);
      ("`", "", 14, 15);
      ("EOF", "", 14, 15);
    ]

let%test "`a\\\nb`" =
  check NoState None "`a\\\nb`"
    [ ("`", "", 0, 1); ("Lit", "ab", 1, 5); ("`", "", 5, 6); ("EOF", "", 5, 6) ]

let%test "a b$c`d\"" =
  check DblQuotes None "a b$c`d\""
    [
      ("Lit", "a b", 0, 3);
      ("$", "", 3, 4);
      ("Lit", "c", 4, 5);
      ("`", "", 5, 6);
      ("LitWord", "d", 6, 7);
      ("\"", "", 7, 8);
      ("EOF", "", 7, 8);
    ]

let%test "a\\\"b\\\nc\"" =
  check DblQuotes None "a\\\"b\\\nc\""
    [
      ("Lit", "a\\\"b", 0, 4);
      ("LitWord", "c", 6, 7);
      ("\"", "", 7, 8);
      ("EOF", "", 7, 8);
    ]

let%test "$( ${ $(( $[ $x" =
  check DblQuotes None "$( ${ $(( $[ $x"
    [
      ("$(", "", 0, 2);
      ("Lit", " ", 2, 3);
      ("${", "", 3, 5);
      ("Lit", " ", 5, 6);
      ("$((", "", 6, 9);
      ("Lit", " ", 9, 10);
      ("$[", "", 10, 12);
      ("Lit", " ", 12, 13);
      ("$", "", 13, 14);
      ("LitWord", "x", 14, 15);
      ("EOF", "", 14, 15);
    ]

let%test "1+2*3**4 != 5 && x<<=2 >>= ++ -- ~ ? : , # . []" =
  check ArithmExpr None "1+2*3**4 != 5 && x<<=2 >>= ++ -- ~ ? : , # . []"
    [
      ("LitWord", "1", 0, 1);
      ("+", "", 1, 2);
      ("LitWord", "2", 2, 3);
      ("*", "", 3, 4);
      ("LitWord", "3", 4, 5);
      ("**", "", 5, 7);
      ("LitWord", "4", 7, 8);
      ("!=", "", 9, 11);
      ("LitWord", "5", 12, 13);
      ("&&", "", 14, 16);
      ("LitWord", "x", 17, 18);
      ("<<=", "", 18, 21);
      ("LitWord", "2", 21, 22);
      (">>=", "", 23, 26);
      ("++", "", 27, 29);
      ("--", "", 30, 32);
      ("~", "", 33, 34);
      ("?", "", 35, 36);
      (":", "", 37, 38);
      (",", "", 39, 40);
      ("#", "", 41, 42);
      (".", "", 43, 44);
      ("[", "", 45, 46);
      ("]", "", 46, 47);
      ("EOF", "", 46, 47);
    ]

let%test "\"a&=b|=c^=d^^e%=f/=g*=h-=i+=j\" read in ArithmExpr" =
  check ArithmExpr None "a&=b|=c^=d^^e%=f/=g*=h-=i+=j"
    [
      ("LitWord", "a", 0, 1);
      ("&=", "", 1, 3);
      ("LitWord", "b", 3, 4);
      ("|=", "", 4, 6);
      ("LitWord", "c", 6, 7);
      ("^=", "", 7, 9);
      ("LitWord", "d", 9, 10);
      ("^^", "", 10, 12);
      ("LitWord", "e", 12, 13);
      ("%=", "", 13, 15);
      ("LitWord", "f", 15, 16);
      ("/=", "", 16, 18);
      ("LitWord", "g", 18, 19);
      ("*=", "", 19, 21);
      ("LitWord", "h", 21, 22);
      ("-=", "", 22, 24);
      ("LitWord", "i", 24, 25);
      ("+=", "", 25, 27);
      ("LitWord", "j", 27, 28);
      ("EOF", "", 27, 28);
    ]

let%test "\"a b}\" read in ParamExpExp" =
  check ParamExpExp None "a b}"
    [ ("LitWord", "a b", 0, 3); ("}", "", 3, 4); ("EOF", "", 3, 4) ]

let%test "\"a/b}\" read in ParamExpRepl" =
  check ParamExpRepl None "a/b}"
    [
      ("LitWord", "a", 0, 1);
      ("/", "", 1, 2);
      ("LitWord", "b", 2, 3);
      ("}", "", 3, 4);
      ("EOF", "", 3, 4);
    ]

let%test "\"#x]\" read in ParamExpArithm" =
  check ParamExpArithm None "#x]"
    [ ("LitWord", "#x", 0, 2); ("]", "", 2, 3); ("EOF", "", 2, 3) ]

let%test "a(b c)d ) x" =
  check TestExprRegexp None "a(b c)d ) x"
    [
      ("LitWord", "a(b c)d", 0, 7);
      (")", "", 8, 9);
      ("LitWord", "x", 10, 11);
      ("EOF", "", 10, 11);
    ]

let%test "\"a$b\" read in TestExprRegexp" =
  check TestExprRegexp None "a$b"
    [
      ("Lit", "a", 0, 1);
      ("$", "", 1, 2);
      ("LitWord", "b", 2, 3);
      ("EOF", "", 2, 3);
    ]

let%test "( [a]=b [c]+=d e[1] )" =
  check ArrayElems None "( [a]=b [c]+=d e[1] )"
    [
      ("(", "", 0, 1);
      ("[", "", 2, 3);
      ("LitWord", "a]=b", 3, 7);
      ("[", "", 8, 9);
      ("LitWord", "c]+=d", 9, 14);
      ("Lit", "e", 15, 16);
      ("LitWord", "[1]", 16, 19);
      (")", "", 20, 21);
      ("EOF", "", 20, 21);
    ]

let%test "\"}x\" read in SubCmdBraces" =
  check SubCmdBraces None "}x"
    [ ("LitWord", "}", 0, 1); ("LitWord", "x", 1, 2); ("EOF", "", 1, 2) ]

let%test "( (( x" =
  check TestExpr None "( (( x"
    [
      ("(", "", 0, 1);
      ("(", "", 2, 3);
      ("(", "", 3, 4);
      ("LitWord", "x", 5, 6);
      ("EOF", "", 5, 6);
    ]

let%test "\"a $b\\nEOF\\nc\" read in HdocBody" =
  check HdocBody (Some "EOF") "a $b\nEOF\nc"
    [ ("Lit", "a ", 0, 2); ("$", "", 2, 3); ("LitWord", "b\n", 3, 8) ]

let%test "\"x\\\\\\nEOF\\nEOF\\n\" read in HdocBody" =
  check HdocBody (Some "EOF") "x\\\nEOF\nEOF\n"
    [ ("Lit", "x", 0, 1); ("LitWord", "EOF\n", 3, 10) ]

let%test "\"\\t\\ta\\n\\tEOF\\n\" read in HdocBodyTabs" =
  check HdocBodyTabs (Some "EOF") "\t\ta\n\tEOF\n"
    [ ("LitWord", "\t\ta\n\t", 0, 8) ]

let%test "\"a\\nb\" read in HdocBody" =
  check HdocBody (Some "EOF") "a\nb"
    [ ("Lit", "a\nb", 0, 3); ("EOF", "", 0, 3) ]

let%test "a\xffb" = check_error "a\xffb" 1
let%test "check_error \"\\xc3\" 1" = check_error "\xc3" 1
let%test "\"\" read in NoState" = check NoState None "" [ ("EOF", "", -1, 0) ]
let%test "\" \" read in NoState" = check NoState None " " [ ("EOF", "", -1, 1) ]

let%test "\"\\\\\\n\" read in NoState" =
  check NoState None "\\\n" [ ("EOF", "", -1, 0) ]

let%test
    "check HdocBody (Some \"EOF\") \"\\\\\\nEOF\\nEOF\\n\" [ (\"LitWord\", \
     \"EOF\\n\", 2,..." =
  check HdocBody (Some "EOF") "\\\nEOF\nEOF\n" [ ("LitWord", "EOF\n", 2, 9) ]

let%test "a\\\\\nb" =
  check NoState None "a\\\\\nb"
    [
      ("LitWord", "a\\\\", 0, 3);
      ("Newl", "", 0, 3);
      ("LitWord", "b", 4, 5);
      ("EOF", "", 4, 5);
    ]

let%test
    "check NoState None \"x\\\\\" [ (\"LitWord\", \"x\\\\\", 0, 2); (\"EOF\", \
     \"\", 0, 2)..." =
  check NoState None "x\\" [ ("LitWord", "x\\", 0, 2); ("EOF", "", 0, 2) ]

let%test "a\\\n#b c" =
  check NoState None "a\\\n#b c"
    [ ("LitWord", "a#b", 0, 5); ("LitWord", "c", 6, 7); ("EOF", "", 6, 7) ]

let%test "\\\r\na" =
  check NoState None "\\\r\na" [ ("LitWord", "a", 3, 4); ("EOF", "", 3, 4) ]

(* Upstream reports the offset after the invalid byte minus the width of
   the previous rune. *)
let%test "\xc3\xa9\xff" = check_error "\xc3\xa9\xff" 1

let%test "a\r b\rc" =
  check NoState None "a\r b\rc"
    [
      ("LitWord", "a", 0, 1);
      ("LitWord", "b", 3, 4);
      ("LitWord", "c", 5, 6);
      ("EOF", "", 5, 6);
    ]

(* quotedHdocWord. Upstream's [hdocClosePos] is the start of the closing
   word; here it is the token of the closing line. *)

let%test "check_quoted HdocBody \"EOF\" \"a $b\\nEOF\\nc\"" =
  check_quoted HdocBody "EOF" "a $b\nEOF\nc"
    (Some ("a $b\n", 0, 8))
    (Some (5, "EOF"))
    true

let%test "check_quoted HdocBody \"EOF\" \"a\\\\\\nEOF\\nEOF\"" =
  check_quoted HdocBody "EOF" "a\\\nEOF\nEOF"
    (Some ("a\\\n", 0, 6))
    (Some (3, "EOF"))
    true

let%test "check_quoted HdocBody \"EOF\" \"a\\r\\nEOF\\r\\n\"" =
  check_quoted HdocBody "EOF" "a\r\nEOF\r\n"
    (Some ("a\n", 0, 7))
    (Some (3, "EOF"))
    true

let%test "check_quoted HdocBodyTabs \"EOF\" \"\\ta\\n\\tEOF\\n\"" =
  check_quoted HdocBodyTabs "EOF" "\ta\n\tEOF\n"
    (Some ("\ta\n\t", 0, 7))
    (Some (4, "EOF"))
    true

let%test
    "check_quoted HdocBody \"EOF\" \"a\\nb\" (Some (\"a\\nb\", 0, 3)) None \
     false" =
  check_quoted HdocBody "EOF" "a\nb" (Some ("a\nb", 0, 3)) None false

let%test
    "check_quoted HdocBody \"EOF\" \"EOF\\n\" None (Some (0, \"EOF\")) true" =
  check_quoted HdocBody "EOF" "EOF\n" None (Some (0, "EOF")) true

(* Segments. The expected values are those of upstream on the program
   that the segments form, with each offset moved to its place in the
   text. *)

(* The program "a " ^ "  b", as in a Dockerfile instruction
   "RUN a \\\n  b". *)
let%test "RUN a \\\n  b" =
  check_segments "RUN a \\\n  b"
    [| { start = 4; end_ = 6 }; { start = 8; end_ = 11 } |]
    [ ("LitWord", "a", 4, 5); ("LitWord", "b", 10, 11); ("EOF", "", 10, 11) ]

(* A word split by a gap is one literal covering both segments. *)
let%test "ec\\\nho" =
  check_segments "ec\\\nho"
    [| { start = 0; end_ = 2 }; { start = 4; end_ = 6 } |]
    [ ("LitWord", "echo", 0, 6); ("EOF", "", 0, 6) ]

(* A gap at the end of a word, like an escaped newline, belongs to neither
   the word nor the end of the program. *)
let%test "check_segments \"foo\\\\\\n\"" =
  check_segments "foo\\\n"
    [| { start = 0; end_ = 3 }; { start = 5; end_ = 5 } |]
    [ ("LitWord", "foo", 0, 3); ("EOF", "", 0, 3) ]

(* A gap followed by an escaped newline is one run. *)
let%test "a|\\\n b" =
  check_segments "a|\\\n b"
    [| { start = 0; end_ = 1 }; { start = 2; end_ = 6 } |]
    [ ("LitWord", "a", 0, 1); ("LitWord", "b", 5, 6); ("EOF", "", 5, 6) ]

(* An escaped newline whose backslash ends a segment. *)
let%test "a\\X\nb" =
  check_segments "a\\X\nb"
    [| { start = 0; end_ = 2 }; { start = 3; end_ = 5 } |]
    [ ("LitWord", "ab", 0, 5); ("EOF", "", 0, 5) ]

(* The end of the program is the end of the last segment, even when the
   text continues. *)
let%test
    "The end of the program is the end of the last segment, even when the t..."
    =
  let text = "a\nb" in
  let st = state text [| { start = 0; end_ = 1 } |] in
  start st NoState None;
  check_lexed st [ ("LitWord", "a", 0, 1); ("EOF", "", 0, 1) ]
  && Int.equal (next_pos st) 1
  && Int.equal (Bash_lexer.peek st) rune_self

(* [peek] and [peek_two] read across gaps. *)
let%test "check_segments \"=X(\"" =
  check_segments "=X("
    [| { start = 0; end_ = 1 }; { start = 2; end_ = 3 } |]
    [ ("=(", "", 0, 3); ("EOF", "", 0, 3) ]

let%test "@ (x)" =
  check_segments "@ (x)"
    [| { start = 0; end_ = 1 }; { start = 2; end_ = 5 } |]
    [
      ("@(", "", 0, 3);
      ("LitWord", "x", 3, 4);
      (")", "", 4, 5);
      ("EOF", "", 4, 5);
    ]

let%test "check_segments \"@ ()\"" =
  check_segments "@ ()"
    [| { start = 0; end_ = 1 }; { start = 2; end_ = 4 } |]
    [
      ("LitWord", "@", 0, 1); ("(", "", 2, 3); (")", "", 3, 4); ("EOF", "", 3, 4);
    ]

(* [lit_bs]: [new_lit] on a sentinel starts an empty literal, which
   [incomplete] does not count; [end_lit] clears it. *)
let%test
    "[lit_bs]: [new_lit] on a sentinel starts an empty literal, which [inco..."
    =
  let st = state "" (whole "") in
  ignore (Bash_lexer.rune st);
  Bash_lexer.new_lit st st.r;
  let started =
    match st.lit_bs with
    | Some bytes -> Int.equal (Buffer.length bytes) 0
    | None -> false
  in
  started
  && (not (incomplete st))
  && String.equal (Bash_lexer.end_lit st) ""
  && Option.is_none st.lit_bs

let%test "Option.is_some (Bash_lexer.test_unary_op \"-h\")" =
  Option.is_some (Bash_lexer.test_unary_op "-h")
  && Option.is_none (Bash_lexer.test_unary_op "-q")
  && Option.is_some (Bash_lexer.test_binary_op "-ef")
  && Option.is_none (Bash_lexer.test_binary_op "-q")
