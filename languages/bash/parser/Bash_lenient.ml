(* Lenient: the attempts, which read a construct again in another way when
   it does not parse, and the scans of the source that their fallbacks and
   the recovery use. See README.md in this directory. *)

open Bash_parser_state
open Bash_groups
open AST_bash

(* Lenient: [Left (first ())], or, when [first] fails, [Right (second err)]
   with the state restored as it was before [first] ran and the error
   [err] of [first], so that the input is read in another way. [first]
   must not change the nodes that its caller holds.

   The failures are recorded by offset, kind, quote state and read limit
   (see [attempt_key]): at a point where [first] failed, a second reading
   runs [second] only, and where [second] failed too, it fails at once. So
   each reading runs at most once at a point, and the readings of nested
   constructs are not repeated. *)
let attempt_either (st : t) (kind : attempt_kind) (first : unit -> 'a)
    (second : error -> 'b) : ('a, 'b) Either.t =
  let key =
    {
      offset = next_pos st;
      kind;
      quote = st.quote;
      recovering = recovering st;
      limit = st.hdoc.limit;
    }
  in
  let run_second (err : error) : ('a, 'b) Either.t =
    match second err with
    | y -> Right y
    | exception Parse_failure err ->
        Attempt_table.replace st.memo.failed_attempts key (Both_failed err);
        raise (Parse_failure err)
  in
  match Attempt_table.find_opt st.memo.failed_attempts key with
  | Some (Both_failed err) -> raise (Parse_failure err)
  | Some (First_failed err) -> run_second err
  | None ->
      try_or_restore st
        (fun () -> Either.Left (without_recovery st first))
        (fun (err : error) ->
          match err with
          | Parse_error { incomplete = true; _ } when not (recovering st) ->
              (* a reading which reached the end of the input inside an
                 open construct: the enclosing attempt, whose construct
                 cannot close either, fails too, and reads the input in
                 its other way, so that the other readings of the
                 constructs nested in it do not run *)
              Attempt_table.replace st.memo.failed_attempts key
                (Both_failed err);
              raise (Parse_failure err)
          | _ ->
              Attempt_table.replace st.memo.failed_attempts key
                (First_failed err);
              run_second err)

(* Lenient: [attempt_either] whose readings have one type, and the value
   of the reading which succeeds. *)
let attempt (st : t) (kind : attempt_kind) (first : unit -> 'a)
    (second : error -> 'a) : 'a =
  match attempt_either st kind first second with
  | Left v
  | Right v ->
      v

(* Lenient: [attempt] of readings which build the statement [s]: the
   first one may set its redirects and its command, which are restored
   before the second one. *)
let attempt_stmt (st : t) (s : stmt) (kind : attempt_kind) (first : unit -> 'a)
    (second : error -> 'a) : 'a =
  let redirs = s.redirs and cmd = s.cmd in
  attempt st kind first (fun (err : error) ->
      s.redirs <- redirs;
      s.cmd <- cmd;
      second err)

(* Lenient *)

(* Lenient: whether [part] is a literal or a quote of literals, which
   holds no expansion. *)
let rec quoted_literal (part : word_part) : bool =
  match part with
  | Lit _
  | SglQuoted _ ->
      true
  | DblQuoted q -> List.for_all quoted_literal q.parts
  | _ -> false

(* Lenient: whether the current token starts a word, which [callExpr]
   reads with [wordAnyNumber]. *)
let starts_word (st : t) : bool =
  match st.tok with
  | BckQuote -> not (backquote_end st)
  | tok -> Bash_token.starts_word tok

(* Lenient: [f ()] in the quote state [quote], where the nesting of a word
   starts at depth 0 ([zsh_sub_depth]), and with the state restored
   after. *)
let with_word_state : 'a. t -> quote_state -> (unit -> 'a) -> 'a =
 fun (st : t) (quote : quote_state) (f : unit -> 'a) ->
  let old = st.quote and old_depth = st.zsh_sub_depth in
  st.quote <- quote;
  st.zsh_sub_depth <- 0;
  let x = f () in
  st.quote <- old;
  st.zsh_sub_depth <- old_depth;
  x

(* Lenient: the value of the program bytes from [start] to [end_] as
   [rune] reads them: without escaped newlines, gaps between segments,
   null bytes, and the carriage return of a carriage return and a
   newline. *)
let program_value (st : t) (start : int) (end_ : int) : string =
  let src = st.src in
  let buf = Buffer.create (Int.max 0 (end_ - start)) in
  let rec from (c : Bash_source.cursor) : unit =
    match Bash_source.next_rune ~reading:Runes src ~limit:end_ c with
    | None -> ()
    | Some i when Char.equal src.text.[i] '\\' ->
        Buffer.add_char buf '\\';
        from (Bash_source.after_rune src i)
    | Some i ->
        Buffer.add_char buf src.text.[i];
        (* the bytes up to the next one which [next_rune] may skip, in the
           segment of [i] *)
        let segment_end =
          Int.min end_ src.segments.(Bash_source.segment_at src i).end_
        in
        let rec plain (j : int) : int =
          if j < segment_end then (
            match src.text.[j] with
            | '\000'
            | '\r'
            | '\\' ->
                j
            | c ->
                Buffer.add_char buf c;
                plain (j + 1))
          else j
        in
        from { at = plain (i + 1); after_backslash = false }
  in
  from { at = start; after_backslash = false };
  Buffer.contents buf

(* Lenient: the value of the text of [$'...'] as bash expands it: the
   escapes of a letter ([\n], [\t], ...), of a quote, of a backslash and of
   [?], an octal number of one to three digits, [\x] and one or two
   hexadecimal digits, [\u] and [\U] and up to four or eight hexadecimal
   digits, and [\c] and a byte, the control character of the byte: DEL for
   [?], otherwise the low five bits of the byte, and [\c\\] is that of a
   backslash. *)
let ansi_c_value (raw : string) : string =
  let len = String.length raw in
  let buf = Buffer.create len in
  let digit_value (base : int) (c : char) : int option =
    if Char.Ascii.is_hex_digit c && Char.Ascii.hex_digit_to_int c < base then
      Some (Char.Ascii.hex_digit_to_int c)
    else None
  in
  (* the number of at most [max] digits of [base] from [i], and the index
     after them *)
  let rec number (i : int) (base : int) (max : int) (n : int) (value : int) :
      int * int * int =
    if Int.equal max 0 || i >= len then (value, i, n)
    else
      match digit_value base raw.[i] with
      | Some d -> number (i + 1) base (max - 1) (n + 1) ((value * base) + d)
      | None -> (value, i, n)
  in
  let rec from (i : int) : unit =
    if i < len then
      if Char.equal raw.[i] '\\' && i + 1 < len then (
        let simple (c : char) : unit =
          Buffer.add_char buf c;
          from (i + 2)
        in
        match raw.[i + 1] with
        | 'a' -> simple '\007'
        | 'b' -> simple '\b'
        | 'e'
        | 'E' ->
            simple '\027'
        | 'f' -> simple '\012'
        | 'n' -> simple '\n'
        | 'r' -> simple '\r'
        | 't' -> simple '\t'
        | 'v' -> simple '\011'
        | ('\\' | '\'' | '"' | '?') as c -> simple c
        | '0' .. '7' ->
            let value, next, _ = number (i + 1) 8 3 0 0 in
            Buffer.add_char buf (Char.chr (value land 255));
            from next
        | ('x' | 'u' | 'U') as kind -> (
            let max =
              match kind with
              | 'x' -> 2
              | 'u' -> 4
              | _ -> 8
            in
            match number (i + 2) 16 max 0 0 with
            | _, _, 0 ->
                Buffer.add_char buf '\\';
                from (i + 1)
            | value, next, _ ->
                if Char.equal kind 'x' then Buffer.add_char buf (Char.chr value)
                else if Uchar.is_valid value then
                  Buffer.add_utf_8_uchar buf (Uchar.of_int value);
                from next)
        | 'c' when i + 2 < len ->
            let control =
              match raw.[i + 2] with
              | '?' -> '\127'
              | byte -> Char.chr (Char.code byte land 0x1f)
            in
            Buffer.add_char buf control;
            let doubled_backslash =
              Char.equal raw.[i + 2] '\\'
              && i + 3 < len
              && Char.equal raw.[i + 3] '\\'
            in
            from (if doubled_backslash then i + 4 else i + 3)
        | _ ->
            Buffer.add_char buf '\\';
            from (i + 1))
      else (
        Buffer.add_char buf raw.[i];
        from (i + 1))
  in
  from 0;
  Buffer.contents buf

(* Lenient: the literal of the program bytes from [start] to [end_], whose
   value is read as [rune] reads it and whose token covers the bytes. *)
let program_lit (st : t) ~(start : int) ~(end_ : int) : word_part =
  Lit (program_value st start end_, tok st ~start ~end_)

(* Lenient: the token of the brackets which close a group, made of their
   program bytes, which a gap or an escaped newline may separate. *)
let closing_tok (st : t) (group : group_end) : tok =
  if Int.equal group.close group.last then
    tok st ~start:group.close ~end_:(group.close + 1)
  else
    Tok.tok_of_loc
      {
        Tok.str =
          String.make 1 st.src.text.[group.close]
          ^ String.make 1 st.src.text.[group.last];
        pos = Bash_source.pos_of_offset st.src group.close;
      }

(* Lenient: a group that [Bash_parser.resync] skips. *)
type skipped_group =
  | Subshell
  | Compound of compound_end (* a compound command, up to its closing word *)
  | Case_head (* the word of a case, up to [in] *)
  | Case_body (* the items of a case, up to [esac] *)
  | Case_patterns (* the patterns of a case item, up to their [)] *)
  | Test (* a test, up to [\]\]] *)
  | Test_paren (* a parenthesis in a test, up to its [)] *)
  | Loop_header (* the header of [for] or [select], up to [do] or [{] *)
[@@deriving eq]

(* A group on the stack of [Bash_parser.resync]: the offset of the token
   which opened it, unset for a group whose end is not recorded, and the
   number of heredocs pending when it opened. *)
and open_group = {
  group : skipped_group;
  opened_at : int option;
  heredocs : int;
}

(* The closing reserved word of a compound command. *)
and compound_end = Fi | Done | Close_brace [@@deriving eq]

(* Lenient: the groups which reserved words open in command position, and
   the reserved word which closes a group: [case] opens the word of a case,
   whose items [esac] closes. *)
let group_words : (skipped_group * string list * string option) list =
  [
    (Compound Fi, [ "if" ], Some "fi");
    (Compound Done, [ "while"; "until" ], Some "done");
    (Compound Close_brace, [ "{" ], Some "}");
    (Case_head, [ "case" ], Some "esac");
    (Case_body, [], Some "esac");
    (Loop_header, [ "for"; "select" ], None);
    (Test, [ "[[" ], None);
  ]

(* Lenient: the group which the reserved word [word] opens in command
   position. *)
let group_opened_by (word : string) : skipped_group option =
  List.find_map
    (fun ((group, opening, _) : skipped_group * string list * string option) ->
      if List.exists (String.equal word) opening then Some group else None)
    group_words

(* Lenient: the reserved word which closes [group], if a word closes it. *)
let closing_word (group : skipped_group) : string option =
  List.find_map
    (fun ((g, _, closing) : skipped_group * string list * string option) ->
      if equal_skipped_group g group then closing else None)
    group_words

(* Lenient: the offset of the line, from [from], which ends an unquoted
   heredoc body with the delimiter [stop], and the line (see [stop_line]),
   or the end of the input. The lines are read through program offsets,
   across the gaps between segments. A line which follows an escaped
   newline is a part of the line before it. *)
let heredoc_body_end (st : t) (from : int) (stop : string) (tabs : bool) :
    int * stop_line option =
  let src = st.src in
  let len = Bash_source.program_end src in
  let in_cmd_subst = st.hdoc.in_cmd_subst in
  let key (line : int) : body_line = { line; stop; tabs; in_cmd_subst } in
  (* [visited] are the lines read from the first one, which do not follow an
     escaped newline: the body which starts at any of them ends where it
     ends, which is recorded, so that a body is read once *)
  let rec line (start : int option) ~(continued : bool) (visited : int list) :
      int * stop_line option =
    let found (end_ : int * stop_line option) : int * stop_line option =
      List.iter
        (fun (line : int) ->
          Body_line_table.replace st.memo.body_ends (key line) end_)
        visited;
      end_
    in
    match start with
    | None -> found (len, None)
    | Some start -> (
        match
          if continued then None
          else Body_line_table.find_opt st.memo.body_ends (key start)
        with
        | Some end_ -> found end_
        | None -> (
            let visited = if continued then visited else start :: visited in
            match
              if continued then None
              else stop_line src ~stop ~tabs ~in_cmd_subst start
            with
            | Some l -> found (start, Some l)
            | None -> (
                match Bash_source.find_program_byte src start '\n' with
                | None -> found (len, None)
                | Some nl ->
                    line
                      (Bash_source.next_offset src ~limit:len nl)
                      ~continued:
                        (Option.is_some
                           (Bash_source.escaping_backslash
                              ~reading:Heredoc_lines src nl))
                      visited)))
  in
  line (Bash_source.program_offset_at src from) ~continued:false []

(* Lenient: the [\]] which closes the subscript whose content starts at
   [content_start], as bash's [parse_matched_pair] reads the subscript of
   an assignment, where the expansions nest ([Subscript_group]). *)
let subscript_close (st : t) ~(content_start : int) : int option =
  Option.map
    (fun (group : group_end) -> group.close)
    (matching_close st Subscript_group content_start ~twice:false)

(* Lenient: the operator of the assignment after the subscript whose
   content starts at [content_start], when the subscript closes and [=] or
   [+=] follows its [\]], as bash finds the end of an assignment word. *)
let subscript_assigns (st : t) ~(content_start : int) :
    assignment_operator option =
  Option.bind (subscript_close st ~content_start) (fun (close : int) ->
      assignment_operator_at st (close + 1))

(* Lenient: whether [()] follows the current token, as after the name of a
   function. *)
let function_parens_follow (st : t) : bool = bytes_follow st [ '('; ')' ]

(* Lenient: the name of a function which the command word [w] holds when it
   ends with an extended glob of an empty pattern list, as [f@()]: the word
   without [()]. *)
let empty_glob_function_name (st : t) (w : word) : lit option =
  match List.rev w.parts with
  | ExtGlob { op_pos; pattern = "", _; _ } :: _ ->
      let start = Bash_parser_state.tok_offset (AST_bash_loc.word_pos w) in
      let end_ = Bash_parser_state.tok_offset op_pos + 1 in
      Some (program_value st start end_, tok st ~start ~end_)
  | _ -> None

(* Lenient: whether bash reads compound assignments ([NAME=(...)]) in the
   arguments of the command word [word]: its assignment builtins
   ([ASSIGNMENT_BUILTIN]), [eval] and [let] ([PST_ASSIGNOK] in parse.y),
   which are not declarations here ([is_decl_keyword], [let_clause]). *)
let reads_compound_assignments (word : string) : bool =
  match word with
  | "alias"
  | "eval" ->
      true
  | _ -> false
