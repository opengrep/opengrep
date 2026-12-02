(* Port of mvdan/sh syntax/lexer.go. See README.md in this directory.

   A rune is a code point as an [int], or one of the sentinels [rune_eof]
   and [esc_newl]. The input is [st.src.text] restricted to
   [st.src.segments], read in order. *)

open Bash_token
open Bash_parser_state

(* The character of an ASCII rune, and '\x80' (upstream's [utf8.RuneSelf],
   which no pattern below matches) for any other rune, byte or sentinel. *)
let ascii (r : int) : char =
  if r >= 0 && r < rune_self then Char.chr r else Char.chr rune_self

let is_char (c : char) (r : int) : bool = Int.equal r (Char.code c)

(* regOps: bytes that form or start a token. *)
let reg_ops (r : int) : bool =
  match ascii r with
  | ';'
  | '"'
  | '\''
  | '('
  | ')'
  | '$'
  | '|'
  | '&'
  | '>'
  | '<'
  | '`' ->
      true
  | _ -> false

(* paramOps: tokenized inside parameter expansions. *)
let param_ops (r : int) : bool =
  match ascii r with
  | '}'
  | '#'
  | '!'
  | ':'
  | '-'
  | '+'
  | '='
  | '?'
  | '%'
  | '['
  | ']'
  | '/'
  | '^'
  | ','
  | '@'
  | '*' ->
      true
  | _ -> false

(* arithmOps: tokenized inside arithmetic expansions. *)
let arithm_ops (r : int) : bool =
  match ascii r with
  | '+'
  | '-'
  | '!'
  | '~'
  | '*'
  | '/'
  | '%'
  | '('
  | ')'
  | '^'
  | '<'
  | '>'
  | ':'
  | '='
  | ','
  | '?'
  | '|'
  | '&'
  | '['
  | ']'
  | '#'
  | '.' ->
      true
  | _ -> false

(* bquoteEscaped *)
let bquote_escaped (b : int) : bool =
  match ascii b with
  | '$'
  | '`'
  | '\\' ->
      true
  | _ -> false

(* dquoteEscaped *)
let dquote_escaped (b : int) : bool =
  match ascii b with
  | '$'
  | '`'
  | '"'
  | '\\' ->
      true
  | _ -> false

let byte_at (st : t) (off : int) : int = Char.code st.src.text.[off]

(* Moves [bsp] past the next [n] bytes of the program, which [peek] or
   [peek_two] has read. *)
let rec skip_program_bytes (st : t) (n : int) : unit =
  if n > 0 then
    match Bash_source.next_program_offset st.src ~seg:st.seg st.bsp with
    | Some (seg, off) ->
        st.seg <- seg;
        st.bsp <- off + 1;
        skip_program_bytes st (n - 1)
    | None -> invalid_arg "the bytes to skip are past the end of the program"

(* [lit_bs], which an append makes non-nil, as Go's [append] does. *)
let lit_buffer (st : t) : Buffer.t =
  match st.lit_bs with
  | Some buf -> buf
  | None ->
      let buf = Buffer.create 16 in
      st.lit_bs <- Some buf;
      buf

let append_lit (st : t) (bytes : string) : unit =
  Buffer.add_string (lit_buffer st) bytes

let append_lit_char (st : t) (b : char) : unit =
  Buffer.add_char (lit_buffer st) b

let lit_len (st : t) : int =
  match st.lit_bs with
  | Some buf -> Buffer.length buf
  | None -> 0

(* The byte [lit_bs[i]]. *)
let lit_byte (st : t) (i : int) : char =
  match st.lit_bs with
  | Some buf -> Buffer.nth buf i
  | None -> invalid_arg "no literal is being read"

(* The bytes [lit_bs[start:start+len]]. *)
let lit_sub (st : t) (start : int) (len : int) : string =
  match st.lit_bs with
  | Some buf -> Buffer.sub buf start len
  | None when Int.equal len 0 -> ""
  | None -> invalid_arg "no literal is being read"

(* The line of a heredoc body read from [l_start], without its last rune,
   its newline, unless the input ended. *)
let hdoc_line (st : t) (l_start : int) ~(eof : bool) : string =
  let len = lit_len st - l_start in
  lit_sub st l_start (if (not eof) && len > 0 then len - 1 else len)

(* [hdocStops[0] = ""] in Go: the body read last is closed. *)
let close_heredoc_stop (st : t) : unit =
  match st.hdoc_stops with
  | _ :: rest -> st.hdoc_stops <- None :: rest
  | [] -> invalid_arg "no heredoc is being read"

(* The token of a closing heredoc word starting at [l_pos], which ends
   before the bytes that [rune] drops (see [token_end]). *)
let hdoc_close_tok (st : t) (l_pos : pos) : AST_bash.tok =
  tok st ~start:l_pos ~end_:(lit_token_end st l_pos)

(* rune. A segment gap is crossed without producing a rune; it extends
   the run of escaped newlines recorded in [esc_newl_pos] and
   [esc_newl_end], or starts one at the end of the segment. [in_run] is
   whether such a run precedes the byte being read: [r] is an escaped
   newline, or a gap was crossed in this call. At the end of the last
   segment, [bsp] is one past it with [w] = 1, so that [next_pos] is the
   end of the program, as upstream arranges for the end of its input. *)
let rec rune (st : t) : int =
  (* Lenient: the input of a heredoc body ends where the body ends, and the
     input of the constructs in it at the line which ends it *)
  let input_end =
    match st.quote with
    | HdocBody
    | HdocBodyTabs ->
        st.hdoc.read_end
    | _ -> st.hdoc.limit
  in
  let rec retry (bquotes : int) (bquote_start : int) (in_run : bool) : int =
    let segment = st.src.segments.(st.seg) in
    if st.bsp >= input_end && st.bsp < segment.end_ then (
      st.bsp <- input_end + 1;
      st.bquote_start <- (if bquotes > 0 then bquote_start else input_end);
      st.r <- rune_eof;
      st.w <- 1;
      st.r)
    else if st.bsp >= segment.end_ then
      if st.seg + 1 < Array.length st.src.segments then (
        let next_segment = st.src.segments.(st.seg + 1) in
        if not in_run then st.esc_newl_pos <- segment.end_;
        st.esc_newl_end <- next_segment.start;
        st.seg <- st.seg + 1;
        st.bsp <- next_segment.start;
        retry bquotes bquote_start true)
      else (
        st.bsp <- segment.end_ + 1;
        st.bquote_start <- (if bquotes > 0 then bquote_start else segment.end_);
        st.r <- rune_eof;
        st.w <- 1;
        st.r)
    else
      let b = st.src.text.[st.bsp] in
      if Char.code b < rune_self then (
        st.bsp <- st.bsp + 1;
        match b with
        | '\x00' ->
            (* Ignore null bytes while parsing, like bash. *)
            retry bquotes bquote_start in_run
        | '\r' when is_char '\n' (peek st) -> retry bquotes bquote_start in_run
        | '\\' when (not (is_char '\\' st.r)) && is_char '\n' (peek st) ->
            escaped_newline st 1 bquote_start in_run
        | '\\'
          when (not (is_char '\\' st.r))
               &&
               let p1, p2 = peek_two st in
               is_char '\r' p1 && is_char '\n' p2 ->
            escaped_newline st 2 bquote_start in_run
        | '\\'
          when st.open_bquotes > 0
               &&
               let next_byte = peek st in
               (bquotes < st.open_bquotes && bquote_escaped next_byte)
               (* Backquotes within double quotes also escape double
                  quotes. *)
               || (bquotes < st.open_bquote_dbls && is_char '"' next_byte) ->
            (* Backquote command substitutions become $(), so the
               backslashes that the backquotes need are removed. *)
            retry (bquotes + 1)
              (if Int.equal bquotes 0 then st.bsp - 1 else bquote_start)
              in_run
        | _ ->
            if Char.equal b '`' then st.last_bquote_esc <- bquotes;
            st.reduced_backslash <- bquotes > 0 && Char.equal b '\\';
            st.bquote_start <-
              (if bquotes > 0 then bquote_start else st.bsp - 1);
            if Option.is_some st.lit_bs then append_lit_char st b;
            st.w <- 1;
            st.r <- Char.code b;
            st.r)
      else
        let decoded = String.get_utf_8_uchar st.src.text st.bsp in
        let w = Uchar.utf_decode_length decoded in
        if Uchar.utf_decode_is_valid decoded && st.bsp + w <= segment.end_ then (
          if Option.is_some st.lit_bs then
            Buffer.add_substring (lit_buffer st) st.src.text st.bsp w;
          st.bquote_start <- (if bquotes > 0 then bquote_start else st.bsp);
          st.bsp <- st.bsp + w;
          st.r <- Uchar.to_int (Uchar.utf_decode_uchar decoded);
          st.w <- w;
          st.r)
        else (
          if Option.is_some st.lit_bs then append_lit_char st b;
          st.bquote_start <- (if bquotes > 0 then bquote_start else st.bsp);
          st.bsp <- st.bsp + 1;
          if lenient st then (
            (* Lenient: bash reads any byte; an invalid byte is a rune of
               its own, which no syntax matches, and stays in the literal. *)
            st.w <- 1;
            st.r <- Char.code b;
            st.r)
          else pos_err st (next_pos st) "invalid UTF-8 encoding")
  in
  retry 0 invalid_pos (Int.equal st.r esc_newl)

(* Reads the rune which the backslash just read escapes. With Lenient, a
   backslash which is the value of [\\] in backquotes escapes no closing
   backquote, as in bash, where [`\\`] runs the command [\]: the
   backquote is read again. *)
and skip_escaped (st : t) : unit =
  let reduced = st.reduced_backslash in
  let r = rune st in
  if lenient st && reduced && is_char '`' r && backquote_end st then (
    st.bsp <- st.bsp - 1;
    st.r <- Char.code '\\';
    st.w <- 1;
    Option.iter
      (fun (buf : Buffer.t) -> Buffer.truncate buf (Buffer.length buf - 1))
      st.lit_bs)

(* Lenient: moves the lexer to the byte at [off], which it reads next. *)
and seek (st : t) (off : int) : unit =
  st.seg <- Bash_source.segment_at st.src off;
  st.bsp <- off;
  st.r <- 0;
  st.w <- 0;
  st.esc_newl_end <- invalid_pos;
  ignore (rune st)

(* escapedNewline: consumes the newline of width [w] after the backslash
   just read, and records where its run of escaped newlines starts and
   ends. [bquote_start] is the offset of the first of the backslashes
   before it removed for backquotes, or [invalid_pos]. *)
and escaped_newline (st : t) (w : int) (bquote_start : int) (in_run : bool) :
    int =
  if not in_run then
    st.esc_newl_pos <-
      (if Int.equal bquote_start invalid_pos then st.bsp - 1 else bquote_start);
  skip_program_bytes st w;
  st.esc_newl_end <- st.bsp;
  st.bquote_start <- st.bsp - w;
  st.w <- w;
  st.r <- esc_newl;
  esc_newl

(* The first rune at or after [r] which is not an escaped newline. *)
and skip_escaped_newlines (st : t) (r : int) : int =
  if Int.equal r esc_newl then skip_escaped_newlines st (rune st) else r

(* nextKeepSpaces *)
and next_keep_spaces (st : t) : unit =
  let r =
    match st.quote with
    (* Heredocs handle escaped newlines in a special way, but others do
       not. *)
    | HdocBody
    | HdocBodyTabs ->
        st.r
    | _ -> skip_escaped_newlines st st.r
  in
  st.pos <- next_pos st;
  match st.quote with
  | RuneByRune -> st.tok <- IllegalTok
  | ArithmWord
  | ArithmWordFor -> (
      (* Lenient: see [quote_state]; quotes are read as in a word, as bash
         reads them in the content of arithmetic. *)
      match ascii r with
      | '`'
      | '$'
      | '\''
      | '"' ->
          st.tok <- reg_token st r
      | ')' when Int.equal st.zsh_sub_depth 0 ->
          ignore (rune st);
          st.tok <- RightParen
      | ';'
        when Int.equal st.zsh_sub_depth 0
             && equal_quote_state st.quote ArithmWordFor ->
          ignore (rune st);
          st.tok <- Semicolon
      | _ ->
          advance_lit_nested st r ~open_:'(' ~close:')'
            ~semicolons:(equal_quote_state st.quote ArithmWordFor))
  | ZshSubscript -> (
      match ascii r with
      | '\''
      | '"'
      | '$' ->
          (* Lenient, which alone reads this state: quotes are read as in a
             word, as bash reads them in a subscript. *)
          st.tok <- reg_token st r
      | '`' -> st.tok <- dq_token st r
      | '<'
      | '>'
        when is_char '(' (peek_operator st) ->
          (* Lenient: a process substitution, as bash reads it in a
             subscript *)
          st.tok <- reg_token st r
      | ']' when Int.equal st.zsh_sub_depth 0 ->
          ignore (rune st);
          st.tok <- RightBrack
      | _ -> advance_lit_zsh_subscript st r)
  | DblQuotes -> (
      match ascii r with
      | '`'
      | '"'
      | '$' ->
          st.tok <- dq_token st r
      | _ -> advance_lit_dquote st r)
  | HdocBody
  | HdocBodyTabs
    when st.hdoc.in_cmd_subst
         && (is_char ')' r
            || Option.equal Int.equal st.hdoc.stop_line_rest
                 (Some (next_pos st)))
         &&
         match st.hdoc_stops with
         | None :: _ -> true
         | _ -> false ->
      (* Lenient: the body ended at a line which starts with the stop word
         (see [line_ends_body]); the body word ends here, and the rest of
         the line is read after it. *)
      st.tok <- Newl
  | HdocBody
  | HdocBodyTabs
    when at_raw_stop st && Option.is_none (at_stop_word_line st) ->
      (* Lenient: the line which ends the body (see [at_raw_stop]). *)
      read_raw_stop st;
      st.tok <- Newl
  | HdocBody
  | HdocBodyTabs -> (
      match at_stop_word_line st with
      | Some line ->
          (* Lenient: see [at_stop_word_line]. *)
          end_body_at_stop_word st ~lit_end:(rune_start st) line;
          st.tok <- Newl
      | None -> (
          match ascii r with
          | '`'
          | '$' ->
              st.tok <- dq_token st r
          | _ -> advance_lit_hdoc st r))
  | ParamExpRepl
  | ParamExpExp
    when st.param_exp_processes
         && (is_char '<' r || is_char '>' r)
         && is_char '(' (peek_operator st) ->
      (* Lenient: see [param_exp_processes]. *)
      st.tok <- reg_token st r
  | ParamExpRepl when is_char '/' r ->
      ignore (rune st);
      st.tok <- Slash
  | ParamExpRepl
  | ParamExpExp -> (
      match ascii r with
      | '}' -> st.tok <- param_token st r
      | '`'
      | '"'
      | '$'
      | '\'' ->
          st.tok <- reg_token st r
      | _ -> advance_lit_other st r)
  | _ -> ()

(* Moves the lexer to [off] and reads the token there. *)
and read_from (st : t) (off : int) : unit =
  seek st off;
  next st

and next (st : t) : unit =
  st.body_lit_end <- None;
  if Int.equal st.r rune_eof then st.tok <- EOF
  else (
    st.spaced <- false;
    if all_keep_spaces st.quote then next_keep_spaces st
    else if
      lenient st
      && equal_quote_state st.quote TestExprRegexp
      && st.rx_open_parens > 0
      && (is_char ' ' st.r || is_char '\t' st.r || is_char '\n' st.r)
      && rx_paren_closes st
    then (
      (* Lenient: inside the parentheses of a regular expression, a blank
         after an expansion is a part of the expression, as bash reads it;
         when no parenthesis closes them, which bash reports, the blank
         ends the expression, as upstream reads it *)
      st.pos <- next_pos st;
      advance_lit_re st st.r)
    else skip_space st (skip_escaped_newlines st st.r));
  st.tok_end <-
    (match st.tok with
    | BckQuote when is_char '`' st.r ->
        (* [reg_token] and [dq_token] leave the backquote in [r]: the
           token ends after it. *)
        st.bsp
    | tok when Bash_token.is_lit tok -> lit_token_end st st.pos
    | _ -> token_end st st.pos)

(* Lenient: whether a [)] closes the innermost parenthesis open in the
   regular expression after the current rune, as [parse_matched_pair] reads
   it ([Bash_groups.matching_close]). The [)] found is kept for the later
   blanks before it, so that the group is read once: a parenthesis opened
   after the blank closes before it, and the lexer, which counts the
   parentheses outside quotes, expansions and escapes as the scan does, is
   past it once the parenthesis is closed. *)
and rx_paren_closes (st : t) : bool =
  let pos = next_pos st in
  match st.rx_paren_close with
  | Some close when pos < close -> true
  | Some _
  | None -> (
      match Bash_groups.matching_close st Paren_group pos ~twice:false with
      | Some { close; _ } ->
          st.rx_paren_close <- Some close;
          true
      | None -> false)

(* The loop [skipSpace] of [next] and the rest of [next], which jumps back
   to it. *)
and skip_space (st : t) (r : int) : unit =
  if Int.equal r rune_eof then st.tok <- EOF
  else if Int.equal r esc_newl then skip_space st (rune st)
  else
    match ascii r with
    | ' '
    | '\t'
    | '\r' ->
        st.spaced <- true;
        skip_space st (rune st)
    | '\n' when tok_is st Newl ->
        (* merge consecutive newline tokens *)
        skip_space st (rune st)
    | '\n' ->
        st.spaced <- true;
        st.tok <- Newl;
        let hdoc_word = equal_quote_state st.quote HdocWord in
        if (not hdoc_word) && st.heredocs_count > st.buried_hdocs then
          st.hooks.do_heredocs st
    | _ -> (
        st.pos <- next_pos st;
        match st.quote with
        | _ when all_reg_tokens st.quote -> (
            match ascii r with
            | ';'
            | '"'
            | '\''
            | '('
            | ')'
            | '$'
            | '|'
            | '&'
            | '>'
            | '<'
            | '`' ->
                st.tok <- reg_token st r
            | '#' when (not st.spaced) && st.word_cont ->
                (* If we're parsing $foo#bar, ${foo}#bar, 'foo'#bar, or
                   "foo"#bar, #bar is a continuation of the same word, not
                   a comment. *)
                advance_lit_none st r
            | '#' ->
                let r = rune st in
                new_lit st r;
                let rec rune_loop (r : int) : unit =
                  if Int.equal r rune_eof then ()
                  else if Int.equal r esc_newl then (
                    (* A backslash has no meaning in a comment, so treat
                       the escaped newline as a backslash and a plain
                       newline. *)
                    append_lit st "\\\n";
                    st.r <- Char.code '\n';
                    st.w <- 1)
                  else
                    match ascii r with
                    | '\n' -> ()
                    | '`' when backquote_end st -> ()
                    | _ -> rune_loop (rune st)
                in
                rune_loop r;
                st.lit_bs <- None;
                next st
            | '[' -> (
                (* `[` only starts an `[idx]=val` element when it begins
                   a new word; otherwise it continues a glob like
                   `foo[0-9]`. *)
                match st.quote with
                | ArrayElems
                  when st.spaced || tok_is st LeftParen || tok_is st Newl ->
                    ignore (rune st);
                    st.tok <- LeftBrack
                | _ -> advance_lit_none st r)
            | '=' -> (
                if is_char '(' (peek_operator st) then (
                  ignore (operator_rune st);
                  ignore (rune st);
                  st.tok <- AssgnParen)
                else
                  match st.quote with
                  | ArrayElems ->
                      ignore (rune st);
                      st.tok <- Assgn
                  | _ -> advance_lit_none st r)
            | ('?' | '*' | '+' | '@' | '!') as c ->
                if extended_glob st then (
                  st.tok <-
                    (match c with
                    | '?' -> GlobQuest
                    | '*' -> GlobStar
                    | '+' -> GlobPlus
                    | '@' -> GlobAt
                    | _ -> GlobExcl);
                  ignore (operator_rune st);
                  ignore (rune st))
                else advance_lit_none st r
            | _ -> advance_lit_none st r)
        | ParamExpArithm when is_char '#' r ->
            (* '#' is mksh's unsigned prefix, which only [ArithmExp] and
               [ArithmCmd] can represent, so in a subscript it starts a
               literal instead; it can be part of an associative array
               key, like in ${args[cmd,#]}. *)
            advance_lit_other st r
        | _
          when is_pattern st && all_arithm_expr st.quote && is_char '.' r
               &&
               let p1, p2 = peek_two st in
               is_char '.' p1 && is_char '.' p2 ->
            (* Pattern: an ellipsis is a word in arithmetic. *)
            ignore (rune st);
            ignore (rune st);
            ignore (rune st);
            st.eql_offs <- -1;
            st.val_ <- "...";
            st.tok <- LitWord
        | _ when lenient st && all_arithm_expr st.quote && is_char '.' r ->
            (* Lenient: a floating point number starting with '.'. *)
            advance_lit_other st r
        | _ when all_arithm_expr st.quote && arithm_ops r ->
            st.tok <- arithm_token st r
        | _ when all_param_exp st.quote && param_ops r ->
            st.tok <- param_token st r
        | TestExprRegexp when st.word_cont && st.spaced ->
            st.quote <- TestExpr;
            skip_space st r
        | TestExprRegexp -> (
            match ascii r with
            | ';'
            | '"'
            | '\''
            | '$'
            | '&'
            | '>'
            | '<'
            | '`' ->
                st.tok <- reg_token st r
            | ')' when st.rx_open_parens > 0 ->
                (* continuation of open paren *)
                advance_lit_re st r
            | ')' ->
                st.tok <- RightParen;
                st.quote <- TestExpr;
                ignore (rune st)
            | _ -> advance_lit_re st r)
        | _ when reg_ops r -> st.tok <- reg_token st r
        | _ -> advance_lit_other st r)

(* extendedGlob: whether [r] starts a Bash extended globbing expression,
   such as `@(foo)`. *)
and extended_glob (st : t) : bool =
  if String.equal st.val_ "function" then
    (* `function @() { ... }` is not supported. *)
    false
  else if
    (* An empty pattern list like `@()` is valid globbing syntax, but it
       is taken as a function; only a non-empty pattern list is
       tokenized. Lenient: an empty pattern list is an extended glob too,
       as bash reads it with extglob; the parser reads a command name
       which ends with it as the name of a function, as bash without
       extglob does. *)
    lenient st
  then is_char '(' (peek_rune st)
  else
    let p1, p2 = peek_two st in
    is_char '(' p1 && not (is_char ')' p2)

and peek (st : t) : int =
  if st.bsp < st.src.segments.(st.seg).end_ then byte_at st st.bsp
  else
    match Bash_source.next_program_offset st.src ~seg:st.seg st.bsp with
    | Some (_, off) -> byte_at st off
    | None -> rune_self

(* Lenient: the next byte that [rune] reads as a rune or a part of one,
   past the bytes that it drops and removes, as bash removes escaped
   newlines before it reads an operator such as [@(]. *)
and peek_rune (st : t) : int =
  match
    Bash_source.next_rune ~reading:Runes st.src
      ~limit:(Bash_source.program_end st.src)
      { at = st.bsp; after_backslash = is_char '\\' st.r }
  with
  | Some i -> byte_at st i
  | None -> rune_self

(* The next byte of an operator: with Lenient, past escaped newlines (see
   [operator_rune], which consumes it). *)
and peek_operator (st : t) : int = if lenient st then peek_rune st else peek st

(* peekTwo *)
and peek_two (st : t) : int * int =
  match Bash_source.next_program_offset st.src ~seg:st.seg st.bsp with
  | None -> (rune_self, rune_self)
  | Some (seg, off) -> (
      match Bash_source.next_program_offset st.src ~seg (off + 1) with
      | None -> (byte_at st off, rune_self)
      | Some (_, off2) -> (byte_at st off, byte_at st off2))

(* regToken *)
(* The next rune of an operator. With Lenient, escaped newlines are
   skipped, as bash removes them before it reads operators: [$\<newline>((]
   is [$((]. *)
and operator_rune (st : t) : int =
  let r = rune st in
  if lenient st && Int.equal r esc_newl then operator_rune st else r

and reg_token (st : t) (r : int) : token =
  match ascii r with
  | '\'' ->
      ignore (rune st);
      SglQuote
  | '"' ->
      ignore (rune st);
      DblQuote
  | '`' ->
      (* Don't call [rune], as [open_bquotes] must be updated first to
         handle backslashes in the lexer. *)
      BckQuote
  | '&' -> (
      match ascii (operator_rune st) with
      | '&' ->
          ignore (rune st);
          AndAnd
      | '>' -> (
          match ascii (operator_rune st) with
          | '|' ->
              ignore (rune st);
              RdrAllClob
          | '>' -> (
              match ascii (operator_rune st) with
              | '|' ->
                  ignore (rune st);
                  AppAllClob
              | _ -> AppAll)
          | _ -> RdrAll)
      | _ -> And)
  | '|' -> (
      match ascii (operator_rune st) with
      | '|' ->
          ignore (rune st);
          OrOr
      | '&' ->
          ignore (rune st);
          OrAnd
      | _ -> Or)
  | '$' -> (
      match ascii (operator_rune st) with
      | '\'' ->
          ignore (rune st);
          DollSglQuote
      | '"' ->
          ignore (rune st);
          DollDblQuote
      | '{' ->
          ignore (rune st);
          DollBrace
      | '[' ->
          ignore (rune st);
          DollBrack
      | '(' ->
          if is_char '(' (operator_rune st) then (
            ignore (rune st);
            DollDblParen)
          else DollParen
      | _ -> Dollar)
  | '(' -> (
      let r = operator_rune st in
      match st.quote with
      | TestExpr -> LeftParen
      | _ when is_char '(' r ->
          ignore (rune st);
          DblLeftParen
      | _ -> LeftParen)
  | ')' ->
      ignore (rune st);
      RightParen
  | ';' -> (
      match ascii (operator_rune st) with
      | ';' ->
          if is_char '&' (operator_rune st) then (
            ignore (rune st);
            DblSemiAnd)
          else DblSemicolon
      | '&' ->
          ignore (rune st);
          SemiAnd
      | _ -> Semicolon)
  | '<' -> (
      match ascii (operator_rune st) with
      | '<' -> (
          match ascii (operator_rune st) with
          | '-' ->
              ignore (rune st);
              DashHdoc
          | '<' ->
              ignore (rune st);
              WordHdoc
          | _ -> Hdoc)
      | '>' ->
          ignore (rune st);
          RdrInOut
      | '&' ->
          ignore (rune st);
          DplIn
      | '(' ->
          ignore (rune st);
          CmdIn
      | _ -> RdrIn)
  | '>' -> (
      match ascii (operator_rune st) with
      | '>' -> (
          match ascii (operator_rune st) with
          | '|' ->
              ignore (rune st);
              AppClob
          | _ -> AppOut)
      | '&' ->
          ignore (rune st);
          DplOut
      | '|' ->
          ignore (rune st);
          RdrClob
      | '(' ->
          ignore (rune st);
          CmdOut
      | _ -> RdrOut)
  | _ -> invalid_arg "the character does not start an operator"

(* dqToken *)
and dq_token (st : t) (r : int) : token =
  match ascii r with
  | '"' ->
      ignore (rune st);
      DblQuote
  | '`' ->
      (* Don't call [rune], as [open_bquotes] must be updated first to
         handle backslashes in the lexer. *)
      BckQuote
  | '$' -> (
      match ascii (operator_rune st) with
      | '{' ->
          ignore (rune st);
          DollBrace
      | '[' ->
          ignore (rune st);
          DollBrack
      | '(' ->
          if is_char '(' (operator_rune st) then (
            ignore (rune st);
            DollDblParen)
          else DollParen
      | _ -> Dollar)
  | _ -> invalid_arg "the character does not start an operator"

(* paramToken. The parser calls it in [RuneByRune] mode, so it handles
   [rune_eof] and unexpected runes. *)
and param_token (st : t) (r : int) : token =
  let after (t : token) : token =
    ignore (rune st);
    t
  in
  let doubled (c : char) (single : token) (double : token) : token =
    if is_char c (operator_rune st) then after double else single
  in
  if Int.equal r rune_eof then EOF
  else
    match ascii r with
    | '}' -> after RightBrace
    | ':' -> (
        match ascii (operator_rune st) with
        | '+' -> after ColPlus
        | '-' -> after ColMinus
        | '?' -> after ColQuest
        | '=' -> after ColAssgn
        | '#' -> after ColHash
        | '|' -> after ColPipe
        | '*' -> after ColStar
        | _ -> Colon)
    | '+' -> after Plus
    | '-' -> after Minus
    | '?' -> after Quest
    | '=' -> after Assgn
    | '%' -> doubled '%' Perc DblPerc
    | '#' -> doubled '#' Hash DblHash
    | '!' -> after ExclMark
    | ']' -> after RightBrack
    | '/' -> doubled '/' Slash DblSlash
    | '^' -> doubled '^' Caret DblCaret
    | ',' -> doubled ',' Comma DblComma
    | '@' -> after At
    | '*' -> after Star
    | _ -> IllegalTok

(* arithmToken *)
and arithm_token (st : t) (r : int) : token =
  let after (t : token) : token =
    ignore (rune st);
    t
  in
  match ascii r with
  | '!' -> if is_char '=' (operator_rune st) then after Nequal else ExclMark
  | '=' -> if is_char '=' (operator_rune st) then after Equal else Assgn
  | '~' -> after Tilde
  | '(' -> after LeftParen
  | ')' -> after RightParen
  | '&' -> (
      match ascii (operator_rune st) with
      | '&' ->
          (* &&= is zsh's *)
          ignore (rune st);
          AndAnd
      | '=' -> after AndAssgn
      | _ -> And)
  | '|' -> (
      match ascii (operator_rune st) with
      | '|' ->
          (* ||= is zsh's *)
          ignore (rune st);
          OrOr
      | '=' -> after OrAssgn
      | _ -> Or)
  | '<' -> (
      match ascii (operator_rune st) with
      | '<' -> if is_char '=' (operator_rune st) then after ShlAssgn else Hdoc
      | '=' -> after Lequal
      | _ -> RdrIn)
  | '>' -> (
      match ascii (operator_rune st) with
      | '>' -> if is_char '=' (operator_rune st) then after ShrAssgn else AppOut
      | '=' -> after Gequal
      | _ -> RdrOut)
  | '+' -> (
      match ascii (operator_rune st) with
      | '+' -> after AddAdd
      | '=' -> after AddAssgn
      | _ -> Plus)
  | '-' -> (
      match ascii (operator_rune st) with
      | '-' -> after SubSub
      | '=' -> after SubAssgn
      | _ -> Minus)
  | '%' -> if is_char '=' (operator_rune st) then after RemAssgn else Perc
  | '*' -> (
      match ascii (operator_rune st) with
      | '*' ->
          (* **= is zsh's *)
          ignore (rune st);
          Power
      | '=' -> after MulAssgn
      | _ -> Star)
  | '/' -> if is_char '=' (operator_rune st) then after QuoAssgn else Slash
  | '^' -> (
      match ascii (operator_rune st) with
      | '^' ->
          (* ^^= is zsh's *)
          ignore (rune st);
          DblCaret
      | '=' -> after XorAssgn
      | _ -> Caret)
  | '[' -> after LeftBrack
  | ']' -> after RightBrack
  | ',' -> after Comma
  | '?' -> after Quest
  | ':' -> after Colon
  | '#' -> after Hash
  | '.' -> after Period
  | _ -> invalid_arg "the character does not start an operator"

(* newLit *)
and new_lit (st : t) (r : int) : unit =
  st.body_lit_end <- None;
  if r < rune_self then (
    let buf = Buffer.create 16 in
    Buffer.add_char buf (Char.chr r);
    st.lit_bs <- Some buf)
  else if Int.equal r rune_eof || Int.equal r esc_newl then
    (* sentinel runes not present in the input as-is *)
    st.lit_bs <- Some (Buffer.create 16)
  else
    let w =
      (* Lenient: an invalid byte is a rune of width 1 (see [rune]). *)
      if lenient st then st.w else Uchar.utf_8_byte_length (Uchar.of_int r)
    in
    let buf = Buffer.create 16 in
    Buffer.add_substring buf st.src.text (st.bsp - w) w;
    st.lit_bs <- Some buf

(* endLit *)
and end_lit (st : t) : string =
  let sentinel = Int.equal st.r rune_eof || Int.equal st.r esc_newl in
  let s =
    match st.lit_bs with
    | Some buf when sentinel -> Buffer.contents buf
    | Some buf -> Buffer.sub buf 0 (Buffer.length buf - st.w)
    | None when sentinel -> ""
    | None -> invalid_arg "no literal is being read"
  in
  st.lit_bs <- None;
  s

(* isLitRedir *)
and is_lit_redir (st : t) : bool =
  let lit = lit_sub st 0 (lit_len st - 1) in
  let len = String.length lit in
  if Char.equal lit.[0] '{' && Char.equal lit.[len - 1] '}' then
    let name = String.sub lit 1 (len - 2) in
    (* Bash also allows an array element such as {name[idx]}. *)
    let name =
      let name_len = String.length name in
      if name_len > 0 && Char.equal name.[name_len - 1] ']' then
        match String.index_opt name '[' with
        | Some i when i > 0 && i < name_len - 2 -> String.sub name 0 i
        | _ -> name
      else name
    in
    valid_name name
  else number_literal lit

(* positionalRuneParam *)
and positional_rune_param (r : int) : bool =
  match ascii r with
  | '0' .. '9' -> true
  | _ -> false

(* singleRuneParam *)
and single_rune_param (r : int) : bool =
  match ascii r with
  | '@'
  | '*'
  | '#'
  | '$'
  | '?'
  | '!'
  | '-' ->
      true
  | _ -> positional_rune_param r

(* paramNameRune *)
and param_name_rune (r : int) : bool =
  ascii_letter r || ascii_digit r || is_char '_' r

(* paramNameStartRune: whether a parameter name can begin with [r], be it
   a single-rune name like $@ or a regular name like $foo. *)
and param_name_start_rune (r : int) : bool =
  single_rune_param r || param_name_rune r

(* advanceLitOther *)
and advance_lit_other (st : t) (r : int) : unit =
  let rec loop (r : int) : token =
    let continue_ () : token = loop (rune st) in
    if Int.equal r rune_eof then LitWord
    else
      match ascii r with
      | '\\' ->
          (* escaped byte follows *)
          skip_escaped st;
          continue_ ()
      | '\''
      | '"'
      | '`'
      | '$' ->
          Lit
      | '}' when all_param_exp st.quote -> LitWord
      | '/' -> (
          match st.quote with
          | ParamExpExp -> continue_ ()
          | _ -> LitWord)
      | ':'
      | '='
      | '%'
      | '^'
      | ','
      | '?'
      | '!'
      | '~'
      | '*'
        when all_arithm_expr st.quote ->
          LitWord
      (* Lenient: zsh's floating point numbers. *)
      | '.' when all_arithm_expr st.quote && not (lenient st) -> LitWord
      | '['
      | ']'
        when all_arithm_expr st.quote ->
          LitWord
      | '['
      | ']'
      | '+'
      | '-'
      | ' '
      | '\t'
      | ';'
      | '&'
      | '>'
      | '<'
      | '|'
      | '('
      | ')'
      | '\n'
      | '\r'
        when not (all_keep_spaces st.quote) ->
          LitWord
      | _ -> continue_ ()
  in
  new_lit st r;
  let tok = loop r in
  let value = end_lit st in
  st.tok <- tok;
  st.val_ <- value

(* advanceLitNone *)
and advance_lit_none (st : t) (r : int) : unit =
  st.eql_offs <- -1;
  let rec loop (r : int) : token =
    let continue_ () : token = loop (rune st) in
    if Int.equal r rune_eof then LitWord
    else
      match ascii r with
      | ' '
      | '\t'
      | '\n'
      | '\r'
      | '&'
      | '|'
      | ';'
      | ')'
      | '(' ->
          LitWord
      | '\\' ->
          (* escaped byte follows *)
          skip_escaped st;
          continue_ ()
      | '>'
      | '<' ->
          if is_char '(' (peek_operator st) then Lit
          else if is_lit_redir st then LitRedir
          else LitWord
      | '`' -> (
          match st.quote with
          | SubCmdBckquo -> LitWord
          | _ -> Lit)
      | '"'
      | '\''
      | '$' ->
          Lit
      | '?'
      | '*'
      | '+'
      | '@'
      | '!' ->
          if extended_glob st then Lit else continue_ ()
      | '=' ->
          if st.eql_offs < 0 then st.eql_offs <- lit_len st - 1;
          continue_ ()
      | '}' -> (
          match st.quote with
          | SubCmdBraces when Int.equal (lit_len st) 1 ->
              (* A word-initial `}` closes the substitution even if more
                 characters follow, as in `${ foo;}bar`. *)
              ignore (rune st);
              LitWord
          | _ -> continue_ ())
      | '[' ->
          (* In bash, words beginning with '{' are always kept whole, so
             that {name[idx]} literals can prefix a redirect operator. *)
          let first = lit_byte st 0 in
          if Char.equal first '{' then continue_ ()
          else if lit_len st > 1 && not (Char.equal first '[') then Lit
          else continue_ ()
      | _ -> continue_ ()
  in
  new_lit st r;
  let tok = loop r in
  let value = end_lit st in
  st.tok <- tok;
  st.val_ <- value

(* advanceLitDquote *)
and advance_lit_dquote (st : t) (r : int) : unit =
  let rec loop (r : int) : token =
    if Int.equal r rune_eof then LitWord
    else if Int.equal r esc_newl then Lit
    else
      match ascii r with
      | '"' -> LitWord
      | '\\' ->
          (* escaped byte follows *)
          skip_escaped st;
          loop (rune st)
      | '`'
      | '$' ->
          Lit
      | _ -> loop (rune st)
  in
  new_lit st r;
  let tok = loop r in
  st.tok <- tok;
  st.val_ <- end_lit st

(* advanceLitZshSubscript *)
and advance_lit_zsh_subscript (st : t) (r : int) : unit =
  advance_lit_nested st r ~open_:'[' ~close:']' ~semicolons:false
    ~processes:true

(* The literal of a word read in the state [ZshSubscript], [ArithmWord] or
   [ArithmWordFor], where [open_] and [close] nest ([zsh_sub_depth]), a
   [close] at depth 0 ends the word, and with [semicolons], so does a [;]
   at depth 0. Lenient, which alone reads [ArithmWord] and [ArithmWordFor]
   and reaches [ZshSubscript] with bash: quotes end the literal, as bash
   reads them in a subscript and in the content of arithmetic, and with
   [processes], so do [<(] and [>(]. *)
and advance_lit_nested ?(processes : bool = false) (st : t) (r : int)
    ~(open_ : char) ~(close : char) ~(semicolons : bool) : unit =
  let rec loop (r : int) : token =
    if Int.equal r rune_eof then LitWord
    else if Int.equal r esc_newl then Lit
    else
      match ascii r with
      | '\\' ->
          (* escaped byte follows *)
          skip_escaped st;
          loop (rune st)
      | c when Char.equal c open_ ->
          st.zsh_sub_depth <- st.zsh_sub_depth + 1;
          loop (rune st)
      | c when Char.equal c close && Int.equal st.zsh_sub_depth 0 -> LitWord
      | c when Char.equal c close ->
          st.zsh_sub_depth <- st.zsh_sub_depth - 1;
          loop (rune st)
      | ';' when semicolons && Int.equal st.zsh_sub_depth 0 -> LitWord
      | '<'
      | '>'
        when processes && is_char '(' (peek_operator st) ->
          Lit
      | '`'
      | '$'
      | '\''
      | '"' ->
          Lit
      | _ -> loop (rune st)
  in
  new_lit st r;
  let tok = loop r in
  st.tok <- tok;
  st.val_ <- end_lit st

(* How the heredoc line [line] ends the body (see [line_ends_body]); a
   line ends no body without a stop word. *)
and body_end_of_line (st : t) (line : string) (stop : string option) :
    body_end option =
  line_ends_body
    ~stop:(Option.value stop ~default:"")
    ~in_cmd_subst:(st.hdoc.in_cmd_subst && Option.is_some stop)
    line

(* Ends the body being read: its literal ends at [lit_end] (see
   [body_lit_end]), and [close], when the line holds the stop word, is
   [hdoc_close_pos]. *)
and close_body (st : t) ~(lit_end : pos) (close : AST_bash.tok option) : unit =
  st.body_lit_end <- Some lit_end;
  Option.iter
    (fun (close : AST_bash.tok) -> st.hdoc_close_pos <- Some close)
    close;
  close_heredoc_stop st;
  st.lit_bs <- None

(* Ends the body at the line [line], whose literal ends at [lit_end], which
   the lexer compared with the stop word [stop] at [l_pos], the offset of
   its first rune: a line of the stop word, or (Lenient) a line which starts
   with the stop word (see [end_body_at_stop_word]). [false] if the line
   ends nothing. *)
and end_body (st : t) (line : body_end) ~(stop : string option) ~(l_pos : pos) :
    bool =
  match (line, stop) with
  | Stop_line, _ ->
      (* Not the newline lexed right after the closing word, which matches
         as an empty line with no stop word. *)
      close_body st ~lit_end:l_pos
        (if Option.is_some stop then Some (hdoc_close_tok st l_pos) else None);
      true
  | Stop_paren_line, Some stop -> (
      match stop_line st.src ~stop ~tabs:false ~in_cmd_subst:true l_pos with
      | Some line ->
          end_body_at_stop_word st ~lit_end:l_pos line;
          true
      | None -> false)
  | Stop_paren_line, None -> false

(* Lenient: ends the body at the line [line] which starts with the stop
   word (see [line_ends_body]), whose literal ends at [lit_end]: the lexer
   reads the rest of the line again, from the byte after the stop word. *)
and end_body_at_stop_word (st : t) ~(lit_end : pos) (line : stop_line) : unit =
  close_body st ~lit_end
    (Some (tok st ~start:line.stop_start ~end_:line.stop_end));
  seek st line.stop_end;
  st.hdoc <- { st.hdoc with stop_line_rest = Some (next_pos st) }

(* Lenient: whether the lexer is at the line which ends a heredoc body
   whose delimiter holds an expansion ([hdoc.raw_stop]), at the offset
   [hdoc.limit] where the parser found the text of the delimiter. *)
and at_raw_stop (st : t) : bool =
  st.hdoc.raw_stop
  && next_pos st >= st.hdoc.limit
  &&
  match st.hdoc_stops with
  | Some _ :: _ -> true
  | _ -> false

(* Lenient: whether the current rune starts a line of the heredoc body,
   after the leading tabs of [<<-]: the rune before it is a newline which
   is not escaped. *)
and at_body_line_start (st : t) : bool =
  let tabs = equal_quote_state st.quote HdocBodyTabs in
  let rec line_start (p : pos) : bool =
    match Bash_source.kept_before st.src p with
    | Some q when tabs && Char.equal st.src.text.[q] '\t' -> line_start q
    | Some q ->
        Char.equal st.src.text.[q] '\n'
        && Option.is_none
             (Bash_source.escaping_backslash ~reading:Heredoc_lines st.src q)
    | None -> true
  in
  line_start (rune_start st)

(* Lenient: the line of a heredoc body in a command substitution at which
   the lexer is, when it starts with the stop word and holds a [)] after it
   (see [line_ends_body]): the line is not read as a part of the body,
   whose expansions would otherwise be read before the line is compared
   with the stop word. *)
and at_stop_word_line (st : t) : stop_line option =
  match st.hdoc_stops with
  | Some stop :: _ when st.hdoc.in_cmd_subst && at_body_line_start st -> (
      match
        stop_line st.src ~stop
          ~tabs:(equal_quote_state st.quote HdocBodyTabs)
          ~in_cmd_subst:true (rune_start st)
      with
      | Some ({ body_end = Stop_paren_line; _ } as line) -> Some line
      | Some { body_end = Stop_line; _ }
      | None ->
          None)
  | _ -> None

(* The rune after the leading tabs of a line of a [<<-] body, from [r],
   upstream's [for p.quote == hdocBodyTabs && r == '\t'] loop. *)
and skip_body_tabs (st : t) (r : int) : int =
  if equal_quote_state st.quote HdocBodyTabs && is_char '\t' r then
    skip_body_tabs st (rune st)
  else r

(* Lenient: reads the line which ends the body (see [at_raw_stop]), up to
   its newline. *)
and read_raw_stop (st : t) : unit =
  ignore (skip_body_tabs st st.r : int);
  let l_pos = rune_start st in
  let rec skip (r : int) : unit =
    if not (Int.equal r rune_eof || is_char '\n' r) then skip (rune st)
  in
  skip st.r;
  close_body st ~lit_end:l_pos (Some (hdoc_close_tok st l_pos))

(* advanceLitHdoc *)
and advance_lit_hdoc (st : t) (r : int) : unit =
  (* Unlike the other quote states of [next_keep_spaces], escaped
     newlines are handled here. If [last_tok] is [Lit], this literal
     follows an escaped newline, so the first line can't end the
     heredoc. *)
  let rec skip_esc_newls (r : int) (last_tok : token) : int * token =
    if Int.equal r esc_newl then skip_esc_newls (rune st) Lit else (r, last_tok)
  in
  let r, last_tok = skip_esc_newls r st.tok in
  st.pos <- next_pos st;
  st.tok <- Lit;
  new_lit st r;
  let tabs_stripped = equal_quote_state st.quote HdocBodyTabs in
  let r = skip_body_tabs st r in
  let stop = List.hd st.hdoc_stops in
  (* the token of the body which a line ends, whose value is [value] *)
  let body_token (value : string) : unit =
    st.tok <- (if String.equal value "" then Newl else LitWord);
    st.val_ <- value
  in
  let rec loop (r : int) (l_start : int) (at_line_start : bool) (l_pos : pos) :
      unit =
    let l_pos =
      if at_line_start then next_pos st
      (* the first rune in the line *) else l_pos
    in
    let line_end () : unit =
      let closed =
        if Int.equal l_start 0 && Bash_token.equal_token last_tok Lit then
          (* This line starts right after an escaped newline, so it
             should never end the heredoc. *)
          false
        else if l_start >= 0 then
          (* Compare the current line with the stop word. *)
          let line = hdoc_line st l_start ~eof:(Int.equal r rune_eof) in
          match body_end_of_line st line stop with
          | Some line ->
              let value = lit_sub st 0 l_start in
              if end_body st line ~stop ~l_pos then (
                body_token value;
                true)
              else false
          | None -> false
        else false
      in
      if closed then ()
      else if not (is_char '\n' r) then (
        (* Like other shells, end an unclosed heredoc at EOF or at a
           closing backquote. *)
        st.val_ <- end_lit st;
        if String.equal st.val_ "" then next st)
      else
        let rec skip_line_tabs () : unit =
          if tabs_stripped && is_char '\t' (peek st) then (
            ignore (rune st);
            skip_line_tabs ())
        in
        skip_line_tabs ();
        let l_start = lit_len st in
        loop (rune st) l_start true l_pos
    in
    (* [l_start] is negative when the first rune of the literal is a
       sentinel, which adds no byte to it *)
    match if at_line_start then at_stop_word_line st else None with
    | Some line ->
        let value = lit_sub st 0 (Int.max 0 l_start) in
        end_body_at_stop_word st ~lit_end:(rune_start st) line;
        body_token value
    | None when at_line_start && at_raw_stop st ->
        body_token (lit_sub st 0 (Int.max 0 l_start));
        read_raw_stop st
    | None -> (
        if Int.equal r esc_newl || is_char '$' r then st.val_ <- end_lit st
        else if Int.equal r rune_eof || is_char '\n' r then line_end ()
        else
          match ascii r with
          | '\\' ->
              (* escaped byte follows *)
              skip_escaped st;
              loop (rune st) l_start false l_pos
          | '`' ->
              if backquote_end st then line_end () else st.val_ <- end_lit st
          | _ -> loop (rune st) l_start false l_pos)
  in
  loop r (lit_len st - st.w) true invalid_pos

(* quotedHdocWord *)
and quoted_hdoc_word (st : t) : AST_bash.word option =
  let r = st.r in
  new_lit st r;
  let pos = next_pos st in
  let stop = List.hd st.hdoc_stops in
  let rec rune_loop (r : int) : int =
    if Int.equal r rune_eof then r
    else if Int.equal r esc_newl then (
      append_lit st "\\\n";
      (* part of the literal, not removed *)
      st.esc_newl_end <- invalid_pos;
      r)
    else
      match ascii r with
      | '\n' -> r
      | '`' when backquote_end st -> r
      | _ -> rune_loop (rune st)
  in
  (* [Some word] once the stop word is found; [None] at EOF or at a
     closing backquote. *)
  let rec line_loop (r : int) : AST_bash.word option option =
    if Int.equal r rune_eof then None
    else
      let r = skip_body_tabs st r in
      let l_start = lit_len st - st.w in
      let l_pos = next_pos st in
      let r = rune_loop r in
      if l_start < 0 then line_loop (rune st)
      else
        (* Compare the current line with the stop word. *)
        let line = hdoc_line st l_start ~eof:(Int.equal r rune_eof) in
        let next_line () : AST_bash.word option option =
          if is_char '`' r then (* closing backquote *) None
          else line_loop (rune st)
        in
        match body_end_of_line st line stop with
        | Some line ->
            let value = lit_sub st 0 l_start in
            if end_body st line ~stop ~l_pos then
              if String.equal value "" then Some None
              else Some (Some (word_one (AST_bash.Lit (lit st pos value))))
            else next_line ()
        | None -> next_line ()
  in
  match line_loop r with
  | Some word -> word
  | None ->
      (* Like other shells, end an unclosed heredoc at EOF or at a
         closing backquote. *)
      let value = end_lit st in
      if String.equal value "" then None
      else Some (word_one (AST_bash.Lit (lit st pos value)))

(* advanceLitRe *)
and advance_lit_re (st : t) (r : int) : unit =
  let finish (tok : token) : unit =
    st.tok <- tok;
    st.val_ <- end_lit st
  in
  let rec loop (r : int) : unit =
    if Int.equal r rune_eof then (
      finish LitWord;
      st.quote <- NoState)
    else
      match ascii r with
      | '\\' ->
          skip_escaped st;
          loop (rune st)
      | '(' ->
          st.rx_open_parens <- st.rx_open_parens + 1;
          loop (rune st)
      | ')' ->
          st.rx_open_parens <- st.rx_open_parens - 1;
          if st.rx_open_parens < 0 then (
            finish LitWord;
            st.quote <- TestExpr)
          else loop (rune st)
      | ' '
      | '\t'
      | '\r'
      | '\n'
      | ';'
      | '&'
      | '>'
      | '<'
        when st.rx_open_parens <= 0 ->
          finish LitWord;
          st.quote <- TestExpr
      | '"'
      | '\''
      | '$'
      | '`' ->
          finish Lit
      | _ -> loop (rune st)
  in
  new_lit st r;
  loop r

(* testUnaryOp *)
let test_unary_op (value : string) : Bash_token.un_test_operator option =
  match value with
  | "!" -> Some TsNot
  | "-e"
  | "-a" ->
      Some TsExists
  | "-f" -> Some TsRegFile
  | "-d" -> Some TsDirect
  | "-c" -> Some TsCharSp
  | "-b" -> Some TsBlckSp
  | "-p" -> Some TsNmPipe
  | "-S" -> Some TsSocket
  | "-L"
  | "-h" ->
      Some TsSmbLink
  | "-k" -> Some TsSticky
  | "-g" -> Some TsGIDSet
  | "-u" -> Some TsUIDSet
  | "-G" -> Some TsGrpOwn
  | "-O" -> Some TsUsrOwn
  | "-N" -> Some TsModif
  | "-r" -> Some TsRead
  | "-w" -> Some TsWrite
  | "-x" -> Some TsExec
  | "-s" -> Some TsNoEmpty
  | "-t" -> Some TsFdTerm
  | "-z" -> Some TsEmpStr
  | "-n" -> Some TsNempStr
  | "-o" -> Some TsOptSet
  | "-v" -> Some TsVarSet
  | "-R" -> Some TsRefVar
  | _ -> None

(* testBinaryOp *)
let test_binary_op (value : string) : Bash_token.bin_test_operator option =
  match value with
  | "=" -> Some TsMatchShort
  | "==" -> Some TsMatch
  | "!=" -> Some TsNoMatch
  | "=~" -> Some TsReMatch
  | "-nt" -> Some TsNewer
  | "-ot" -> Some TsOlder
  | "-ef" -> Some TsDevIno
  | "-eq" -> Some TsEql
  | "-ne" -> Some TsNeq
  | "-le" -> Some TsLeq
  | "-ge" -> Some TsGeq
  | "-lt" -> Some TsLss
  | "-gt" -> Some TsGtr
  | _ -> None
