(* Port of mvdan/sh syntax/braces.go. See README.md in this directory.

   The tokens of the literals and braces which [split_braces] creates are
   built from the source offsets of the literal they come from: an offset
   in the value of a literal is the same offset from the start of its
   token, except that a brace ending the literal is placed one byte before
   the end of its token, and a literal ending where the original one ends
   keeps the end of its token. This is exact when the value of the literal
   is its source text. When the lexer removed bytes from the value (an
   escaped newline, the gap between two segments, the carriage return of a
   carriage return and newline, a null byte, or a backslash of a backquoted
   command substitution), the tokens after the first removed byte start
   too early, as the positions of upstream do. *)

open AST_bash

(* braceSplitter implements [split_braces] following Bash's algorithm:
   the first opening brace with a valid closing brace forms a brace
   expansion, whose elements and the text following it are then split
   recursively.

   A closing brace is valid when it follows a comma or ".." at the same
   level of nesting. Before that, closing braces at the same level are
   literal, so that "{a},b}" expands to "a}" and "b".

   The literals are joined as text, and each brace, comma, and dot in it
   is a token, with a sentinel at either end. A backwards pass over the
   tokens records what Bash would find in the text after each of them,
   reusing the results of the tokens which follow, so that the split is
   linear. Functions take token indices unless they say otherwise; byte
   offsets in text are off, start, or end, and part indices are k. *)
type brace_splitter = {
  src : Bash_source.t;
  parts : word_part array;
  offs : int array; (* byte offset in text of each part *)
  text : string;
      (* the bytes of each literal, and a zero byte for other parts *)
  toks : brace_token array;
  mutable depth : int;
      (* how many brace expansions enclose the text being split *)
}

(* braceToken is a brace, comma, or dot in a [brace_splitter]'s text, or a
   sentinel at either end, with what is known about the text after it.
   Escaped bytes are not tokens, except for dots, which still count
   towards a ".." in Bash's valid_seqterm. *)
and brace_token = {
  off : int; (* byte offset in text; -1 for the start sentinel *)
  kind : char; (* '{', '}', ',', '.', or zero for the sentinels *)
  escaped : bool; (* whether the dot follows a backslash *)
  (* dotsAt is the first "..", escaped or not, after this token, or the
     end sentinel if there is none. *)
  mutable dots_at : int;
  mutable scan : brace_scan;
}

(* braceScan is what Bash's brace_gobbler finds in the text after a token,
   ignoring the bounds of any enclosing text. A brace index is the end
   sentinel when there is no such brace. For an opening brace, closeAt is
   its own closing brace, and matchAt the one it forms a brace expansion
   with. *)
and brace_scan = {
  close_at : int; (* the first closing brace at the same level *)
  match_at : int;
      (* the valid closing brace for an opening brace just before the text *)
  match_seq : bool; (* whether matchAt would form a sequence expression *)
}

let zero_scan : brace_scan = { close_at = 0; match_at = 0; match_seq = false }

(* SplitBraces parses brace expansions within a word's literal parts.
   If any valid brace expansions are found, it returns the word with them
   replaced with BraceExp nodes. Otherwise, it returns None.

   For example, a literal word "foo{bar,baz}" will result in a word
   containing the literal "foo", and a brace expansion with the elements
   "bar" and "baz".

   It does not return an error; malformed brace expansions are simply
   skipped. For example, the literal word "a{b" is left unchanged.

   [src] is the input of the parser which produced [word]. *)
let rec split_braces (src : Bash_source.t) (word : word) : word option =
  (* In the common case where a word cannot have brace expansions, skip
     any allocs. *)
  if
    (not (lits_contain_any word.parts "{"))
    || not (lits_contain_any word.parts ",.")
  then None
  else
    let s = init src word.parts in
    match split s 0 (Array.length s.toks - 1) with
    | None -> None
    | Some parts -> Some { parts }

(* litsContainAny reports whether any literal part contains any of the
   chars. *)
and lits_contain_any (parts : word_part list) (chars : string) : bool =
  List.exists
    (fun (part : word_part) ->
      match part with
      | Lit (value, _) ->
          String.exists (fun (c : char) -> String.contains chars c) value
      | _ -> false)
    parts

and init (src : Bash_source.t) (parts : word_part list) : brace_splitter =
  let parts = Array.of_list parts in
  let text, offs =
    match parts with
    | [| Lit (value, _) |] -> (value, [| 0 |])
    | _ ->
        let sb = Buffer.create 64 in
        let offs =
          Array.map
            (fun (wp : word_part) ->
              let off = Buffer.length sb in
              (match wp with
              | Lit (value, _) -> Buffer.add_string sb value
              | _ -> Buffer.add_char sb '\000');
              off)
            parts
        in
        (Buffer.contents sb, offs)
  in
  let len = String.length text in
  let token (off : int) (kind : char) (escaped : bool) : brace_token =
    { off; kind; escaped; dots_at = 0; scan = zero_scan }
  in
  let rec scan_text (i : int) (rev_toks : brace_token list) : brace_token list =
    if i >= len then rev_toks
    else
      match text.[i] with
      | '\\' ->
          let i = i + 1 in
          if i < len && Char.equal text.[i] '.' then
            scan_text (i + 1) (token i '.' true :: rev_toks)
          else scan_text (i + 1) rev_toks
      | ('{' | '}' | ',' | '.') as c ->
          scan_text (i + 1) (token i c false :: rev_toks)
      | _ -> scan_text (i + 1) rev_toks
  in
  let rev_toks = scan_text 0 [ token (-1) '\000' false ] in
  let end_ = List.length rev_toks in
  let end_sentinel =
    {
      off = len;
      kind = '\000';
      escaped = false;
      dots_at = end_;
      scan = { close_at = end_; match_at = end_; match_seq = false };
    }
  in
  let s =
    {
      src;
      parts;
      offs;
      text;
      toks = Array.of_list (List.rev (end_sentinel :: rev_toks));
      depth = 0;
    }
  in
  (* Walk backwards, so that each token can reuse the results which
     follow it. *)
  let rec walk (t : int) (st : brace_scan) (dots : int) : unit =
    if t > 0 then (
      let cur = s.toks.(t) in
      cur.scan <- st;
      cur.dots_at <- dots;
      match cur.kind with
      | '{' ->
          (* continue after the closing brace *)
          walk (t - 1) s.toks.(st.close_at).scan dots
      | '}' ->
          (* Not valid as a match until a comma or ".." is seen. *)
          walk (t - 1) { st with close_at = t } dots
      | ',' ->
          walk (t - 1)
            { st with match_at = st.close_at; match_seq = false }
            dots
      | '.' when raw_dots s t ->
          (* Like Bash, "..}" is not a separator. *)
          let sep =
            (not cur.escaped)
            && (Int.equal (cur.off + 2) len
               || not (Char.equal text.[cur.off + 2] '}'))
          in
          (* A separator after this one already claims the closing brace. *)
          if sep && not (Int.equal st.match_at st.close_at) then
            walk (t - 1) { st with match_at = st.close_at; match_seq = true } t
          else walk (t - 1) st t
      | _ -> walk (t - 1) st dots)
  in
  walk (end_ - 1) end_sentinel.scan end_;
  s

(* rawDots reports whether tokens t and t+1 are adjacent dots forming
   "..", whether or not they are escaped. *)
and raw_dots (s : brace_splitter) (t : int) : bool =
  Char.equal s.toks.(t).kind '.'
  && Char.equal s.toks.(t + 1).kind '.'
  && Int.equal s.toks.(t + 1).off (s.toks.(t).off + 1)

(* dots is like [raw_dots], but ignores escaped dots.
   Only the first dot can be escaped, as the second follows a dot. *)
and dots (s : brace_splitter) (t : int) : bool =
  raw_dots s t && not s.toks.(t).escaped

(* span returns the byte offsets of the text between tokens from and to. *)
and span (s : brace_splitter) (from : int) (to_ : int) : int * int =
  (s.toks.(from).off + 1, s.toks.(to_).off)

(* split returns the parts for the text between tokens from and to with
   brace expansions split, or None if there are none in the whole word. *)
and split (s : brace_splitter) (from : int) (to_ : int) : word_part list option
    =
  if s.depth > Bash_parser_state.max_nesting then
    (* Like the parser, leave deeper nesting literal so that a long word
       cannot overflow the stack. One more level than the parser's is
       split, so that upstream's expand package can still report its own
       depth limit. *)
    Some (List.rev (append_lit s [] from to_))
  else
    (* lit_from is the start of the text not yet appended to the parts;
       text_from is the start of the remaining text, as with Bash's
       recursion. *)
    let rec split_from (t : int) (rev_parts : word_part list) (found : bool)
        (lit_from : int) (text_from : int) : word_part list option =
      if t >= to_ then
        if (not found) && Int.equal s.depth 0 then
          (* no brace expansions in the whole word *)
          None
        else Some (List.rev (append_lit s rev_parts lit_from to_))
      else
        let next () = split_from (t + 1) rev_parts found lit_from text_from in
        if
          (not (Char.equal s.toks.(t).kind '{'))
          || ignore_open s t text_from to_
        then next ()
        else
          let match_ = s.toks.(t).scan.match_at in
          if match_ >= to_ then next ()
          else if s.toks.(t).scan.match_seq && not (loose_sequence s t match_)
          then next ()
          else
            let elems =
              if s.toks.(t).scan.match_seq then
                (* Like Bash, a sequence which looks valid but fails to
                   expand is kept as literal text along with any braces
                   within it. *)
                sequence s t match_
              else (
                s.depth <- s.depth + 1;
                let elems = list s t match_ in
                s.depth <- s.depth - 1;
                Some elems)
            in
            match elems with
            | Some elems ->
                let br =
                  BraceExp
                    {
                      lbrace = pos s t;
                      rbrace = pos s match_;
                      sequence = s.toks.(t).scan.match_seq;
                      elems;
                    }
                in
                let rev_parts = br :: append_lit s rev_parts lit_from t in
                split_from (match_ + 1) rev_parts true match_ match_
            | None -> split_from (match_ + 1) rev_parts found lit_from match_
    in
    split_from (from + 1) [] false from from

(* ignoreOpen reports whether Bash ignores the opening brace at token t
   within the text between tokens from and to. *)
and ignore_open (s : brace_splitter) (t : int) (from : int) (to_ : int) : bool =
  let off = s.toks.(t).off in
  let start, end_ = span s from to_ in
  let space (b : char) : bool =
    Char.equal b ' ' || Char.equal b '\t' || Char.equal b '\n'
  in
  (Int.equal off start || space s.text.[off - 1])
  && (Int.equal (off + 1) end_
     || space s.text.[off + 1]
     || Char.equal s.text.[off + 1] '}')

(* list splits the text between the braces at tokens open and close into
   the elements of a brace expansion. *)
and list (s : brace_splitter) (open_ : int) (close : int) : word list =
  let element (from : int) (to_ : int) : word =
    { parts = Option.value (split s from to_) ~default:[] }
  in
  let rec elems_from (t : int) (elem_from : int) (rev_elems : word list) :
      word list =
    if t >= close then List.rev (element elem_from close :: rev_elems)
    else
      match s.toks.(t).kind with
      | '{' ->
          (* skip nested braces *)
          elems_from (s.toks.(t).scan.close_at + 1) elem_from rev_elems
      | ',' -> elems_from (t + 1) t (element elem_from t :: rev_elems)
      | _ -> elems_from (t + 1) elem_from rev_elems
  in
  elems_from (open_ + 1) open_ []

(* sequence splits the text between the braces at tokens open and close
   into the elements of a sequence expression, returning None if it is
   malformed. *)
and sequence (s : brace_splitter) (open_ : int) (close : int) : word list option
    =
  (* Validate the terms as text, so that a malformed sequence allocates no
     nodes. [separators] are the first tokens of each "..", at most two. *)
  let rec separators_from (t : int) (rev_seps : int list) : int list option =
    if t >= close then Some (List.rev rev_seps)
    else if dots s t then
      if List.compare_length_with rev_seps 2 >= 0 then
        (* sequences like {1..2..3..4} are literal in bash *)
        None
      else separators_from (t + 2) (t :: rev_seps)
    else separators_from (t + 1) rev_seps
  in
  match separators_from (open_ + 1) [] with
  | None -> None
  | Some seps ->
      (* the tokens around each term *)
      let froms = open_ :: List.map (fun (t : int) -> t + 1) seps in
      let tos = seps @ [ close ] in
      let terms =
        List.map2
          (fun (from : int) (to_ : int) ->
            let start, end_ = span s from to_ in
            String.sub s.text start (end_ - start))
          froms tos
      in
      let is_int (value : string) : bool =
        (* Go's strconv.ParseInt with base 10 and bit size 64: an optional
           sign and decimal digits, in the range of int64. *)
        let digits =
          match value with
          | "" -> ""
          | _ when Char.equal value.[0] '+' || Char.equal value.[0] '-' ->
              String.sub value 1 (String.length value - 1)
          | _ -> value
        in
        Bash_parser_state.number_literal digits
        && Option.is_some (Int64.of_string_opt value)
      in
      let is_char (value : string) : bool =
        Int.equal (String.length value) 1
        && Bash_parser_state.ascii_letter (Char.code value.[0])
      in
      (* The start and end must both be integers or both be single
         letters. *)
      let ok, step_ok =
        match terms with
        | [ first; last ] ->
            ( (is_char first && is_char last) || (is_int first && is_int last),
              true )
        | [ first; last; step ] ->
            ( (is_char first && is_char last) || (is_int first && is_int last),
              is_int step )
        | _ -> (false, false)
      in
      if not (ok && step_ok) then None
      else
        Some
          (List.map2
             (fun (from : int) (to_ : int) : word ->
               { parts = List.rev (append_lit s [] from to_) })
             froms tos)

(* looseSequence reports whether the sequence expression between the
   braces at tokens open and close looks valid at a glance, following
   Bash's valid_seqterm, which only checks the start of each term around
   the first "..". *)
and loose_sequence (s : brace_splitter) (open_ : int) (close : int) : bool =
  let d = s.toks.(open_).dots_at in
  if d >= close then false
  else
    let start, end_ = span s open_ close in
    let dots_off = s.toks.(d).off in
    (* The terms are the text from [first] to [last] (exclusive): upstream
       slices them without copying, so they are read in place here. *)
    let lhs = (start, dots_off) and rhs = (dots_off + 2, end_) in
    let empty ((first, last) : int * int) : bool = first >= last in
    if empty lhs || empty rhs then false
    else
      let int_start ((first, last) : int * int) : bool =
        Bash_parser_state.ascii_digit (Char.code s.text.[first])
        || (Char.equal s.text.[first] '+' || Char.equal s.text.[first] '-')
           && last - first > 1
           && Bash_parser_state.ascii_digit (Char.code s.text.[first + 1])
      in
      let char_start ((first, last) : int * int) : bool =
        Bash_parser_state.ascii_letter (Char.code s.text.[first])
        && (Int.equal (last - first) 1 || Char.equal s.text.[first + 1] '.')
      in
      (int_start lhs && int_start rhs) || (char_start lhs && char_start rhs)

(* partAt returns the index of the part containing text[off]: the first
   part starting at off, as Go's slices.BinarySearch finds, or else the
   last part starting before it. *)
and part_at (s : brace_splitter) (off : int) : int =
  let rec lower_bound (lo : int) (hi : int) : int =
    if lo >= hi then lo
    else
      let mid = (lo + hi) / 2 in
      if s.offs.(mid) < off then lower_bound (mid + 1) hi
      else lower_bound lo mid
  in
  let k = lower_bound 0 (Array.length s.offs) in
  if k < Array.length s.offs && Int.equal s.offs.(k) off then k else k - 1

(* pos returns the token of token t, which must be within a literal.
   Like [append_lit], it is approximate after a byte which the lexer
   removed from the literal's value. *)
and pos (s : brace_splitter) (t : int) : tok =
  let off = s.toks.(t).off in
  let k = part_at s off in
  match s.parts.(k) with
  | Lit (value, lit_tok) -> (
      let i = off - s.offs.(k) in
      match Bash_parser_state.tok_span lit_tok with
      | Some (lit_start, lit_end) when Tok.is_origintok lit_tok ->
          let start =
            if Int.equal i (String.length value - 1) then
              (* A token ending the literal is placed from its end, which
                 is exact. *)
              lit_end - 1
            else Int.min (lit_start + i) (lit_end - 1)
          in
          Bash_source.tok s.src ~start ~end_:(start + 1)
      | _ -> Tok.fake_tok lit_tok (String.make 1 s.toks.(t).kind))
  | _ -> invalid_arg "a brace token is outside the literals of the word"

(* appendLit returns [rev_parts] with the parts making up the text between
   tokens from and to prepended, in reverse order, slicing any literals
   which are only partially included. *)
and append_lit (s : brace_splitter) (rev_parts : word_part list) (from : int)
    (to_ : int) : word_part list =
  let start, end_ = span s from to_ in
  if start >= end_ then rev_parts
  else
    let rec parts_from (k : int) (rev_parts : word_part list) : word_part list =
      if k >= Array.length s.parts || s.offs.(k) >= end_ then rev_parts
      else
        match s.parts.(k) with
        | Lit (value, lit_tok) ->
            let len = String.length value in
            let i = Int.max (start - s.offs.(k)) 0
            and j = Int.min (end_ - s.offs.(k)) len in
            if i >= j then parts_from (k + 1) rev_parts
            else if i > 0 || j < len then
              let value = String.sub value i (j - i) in
              parts_from (k + 1)
                (Lit (value, sub_lit_tok s lit_tok i j len) :: rev_parts)
            else parts_from (k + 1) (s.parts.(k) :: rev_parts)
        | part -> parts_from (k + 1) (part :: rev_parts)
    in
    parts_from (part_at s start) rev_parts

(* The token of the bytes i to j of the value of a literal of length len
   and token lit_tok: upstream's posAddCol of the literal's ValuePos, and
   its ValueEnd when j is len. *)
and sub_lit_tok (s : brace_splitter) (lit_tok : tok) (i : int) (j : int)
    (len : int) : tok =
  match Bash_parser_state.tok_span lit_tok with
  | Some (lit_start, lit_end) when Tok.is_origintok lit_tok ->
      let start = Int.min (lit_start + i) lit_end in
      let end_ = if j < len then Int.min (lit_start + j) lit_end else lit_end in
      Bash_source.tok s.src ~start ~end_
  | _ -> lit_tok
