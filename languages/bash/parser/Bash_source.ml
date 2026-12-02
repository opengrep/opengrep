(* The input of the shell parser: a text and the byte ranges of it that
   form the shell program.

   A bash file is one segment covering the whole text. A Dockerfile
   instruction is the list of segments that remain once Docker has
   removed its line continuations, the comment lines and the empty lines
   inside them; the lexer reads the segments in order, so that the bytes
   between two segments are absent from the program while every token
   keeps its position in the text. *)

type segment = { start : int; (* inclusive *) end_ : int (* exclusive *) }

type t = {
  file : Fpath.t;
  text : string;
  segments : segment array;
  converters : Pos.bytepos_linecol_converters;
}

(* [converters] are those of [text]; the caller builds them once for all
   the programs of a text. An empty program is one empty segment. *)
let make ~(file : Fpath.t) ~(text : string)
    ~(converters : Pos.bytepos_linecol_converters) ~(segments : segment array) :
    t =
  if Int.equal (Array.length segments) 0 then
    invalid_arg "a program has at least one segment";
  { file; text; segments; converters }

let of_string ~(file : Fpath.t) (text : string) : t =
  make ~file ~text
    ~converters:(Pos.full_converters_str text)
    ~segments:[| { start = 0; end_ = String.length text } |]

(* The index of the last element of [elements] whose start [start] is at
   or before [off], or 0. The starts increase, so that a binary search finds
   it. *)
let last_starting_at_or_before (elements : 'a array) ~(start : 'a -> int)
    (off : int) : int =
  match
    Ord.binary_search_arr
      ~f:(fun (_ : int) (element : 'a) ->
        Ord.to_comparison Int.compare off (start element))
      elements
  with
  | Ok (k, _) -> k
  | Error k -> Int.max 0 (k - 1)

(* The index of the segment which contains or ends at [off]: the last
   segment which starts at or before [off], or the first one. The segments
   are in order, so that a binary search finds it. *)
let segment_at (src : t) (off : int) : int =
  last_starting_at_or_before src.segments
    ~start:(fun (s : segment) -> s.start)
    off

(* The offset after the last byte of the program: the end of its last
   segment. The text may go on after it. *)
let program_end (src : t) : int =
  src.segments.(Array.length src.segments - 1).end_

let pos_of_offset (src : t) (offset : int) : Pos.t =
  let line, column = src.converters.bytepos_to_linecol_fun offset in
  Pos.make ~line ~column src.file offset

(* The token covering the bytes from [start] to [end_] of the text [text] of
   the file [file], whose converters are [converters]. *)
let tok_of_text ~(file : Fpath.t) ~(text : string)
    ~(converters : Pos.bytepos_linecol_converters) ~(start : int)
    ~(end_ : int) : Tok.t =
  let line, column = converters.bytepos_to_linecol_fun start in
  Tok.tok_of_loc
    {
      Tok.str = String.sub text start (end_ - start);
      pos = Pos.make ~line ~column file start;
    }

(* The token covering the source bytes from [start] to [end_]. *)
let tok (src : t) ~(start : int) ~(end_ : int) : Tok.t =
  tok_of_text ~file:src.file ~text:src.text ~converters:src.converters ~start
    ~end_

(* The segment and the offset of the first program byte at or after [off]
   in the segment [seg] or after it, across the gaps between segments, or
   [None] past the end of the program. *)
let rec next_program_offset (src : t) ~(seg : int) (off : int) :
    (int * int) option =
  let segment = src.segments.(seg) in
  if off < segment.end_ then Some (seg, Int.max off segment.start)
  else if seg + 1 < Array.length src.segments then
    next_program_offset src ~seg:(seg + 1) src.segments.(seg + 1).start
  else None

(* The offset of the first program byte at or after [off], or [None] past
   the end of the program. *)
let program_offset_at (src : t) (off : int) : int option =
  Option.map snd (next_program_offset src ~seg:(segment_at src off) off)

(* The offset of the program byte after the one at [i], before [limit]. *)
let next_offset (src : t) ~(limit : int) (i : int) : int option =
  match program_offset_at src (i + 1) with
  | Some j when j < limit -> Some j
  | _ -> None

(* Whether the byte at [i] is [c]. *)
let byte_is (src : t) (i : int option) (c : char) : bool =
  match i with
  | Some i -> Char.equal src.text.[i] c
  | None -> false

(* The offset of the last program byte before [off], across the gaps
   between segments, or [None] before the start of the program. *)
let program_offset_before (src : t) (off : int) : int option =
  let rec from (k : int) (off : int) : int option =
    let segment = src.segments.(k) in
    let limit = Int.min off segment.end_ in
    if limit > segment.start then Some (limit - 1)
    else if k > 0 then from (k - 1) src.segments.(k - 1).end_
    else None
  in
  from (segment_at src off) off

(* Whether the program byte at [i] is one that the lexer drops: a null
   byte, or a carriage return before a newline. *)
let dropped (src : t) (i : int) : bool =
  match src.text.[i] with
  | '\000' -> true
  | '\r' -> byte_is src (program_offset_at src (i + 1)) '\n'
  | _ -> false

(* The offset of the last program byte before [p] which the lexer does not
   drop, as the rune before [p]. *)
let rec kept_before (src : t) (p : int) : int option =
  match program_offset_before src p with
  | Some q when dropped src q -> kept_before src q
  | q -> q

(* How the program bytes are read: as [rune] reads them, or as bash reads
   the lines of a heredoc body, which keep the carriage return before a
   newline, and where a backslash escapes the byte after it. *)
type reading = Runes | Heredoc_lines

(* The offset of the backslash which escapes the newline at [nl]. With
   [Runes]: the program byte before the newline, or before its carriage
   return, when the rune before the backslash is not a backslash. With
   [Heredoc_lines]: the program byte before the newline, when it ends a run
   of backslashes of odd length. *)
let escaping_backslash ~(reading : reading) (src : t) (nl : int) : int option =
  let before = program_offset_before src in
  match
    match (reading, before nl) with
    | Runes, Some q when Char.equal src.text.[q] '\r' -> before q
    | _, q -> q
  with
  | Some b when Char.equal src.text.[b] '\\' -> (
      (* whether the run of backslashes which ends at [b] has an odd
         length, where [odd] is whether its part from [p] has one *)
      let rec odd_run (p : int) (odd : bool) : bool =
        match kept_before src p with
        | Some q when Char.equal src.text.[q] '\\' -> odd_run q (not odd)
        | _ -> odd
      in
      match reading with
      | Runes -> if byte_is src (kept_before src b) '\\' then None else Some b
      | Heredoc_lines -> if odd_run b true then Some b else None)
  | _ -> None

(* A position from which [next_rune] reads: an offset, and whether the rune
   before it is a backslash, after which a backslash escapes no newline, as
   in [rune]. *)
type cursor = { at : int; after_backslash : bool }

(* The cursor after the rune at [i]. *)
let after_rune (src : t) (i : int) : cursor =
  { at = i + 1; after_backslash = Char.equal src.text.[i] '\\' }

(* The offset of the first program byte at or after [c.at] and before
   [limit] which the lexer reads as a rune or a part of one, past the bytes
   that it drops and removes: null bytes, the carriage return of a carriage
   return and a newline, escaped newlines (with [Runes], also a backslash,
   a carriage return and a newline, see [escaping_backslash]) and the gaps
   between segments; or [None]. *)
let rec next_rune ~(reading : reading) (src : t) ~(limit : int) (c : cursor) :
    int option =
  let next (i : int) : int option = next_offset src ~limit i in
  match program_offset_at src c.at with
  | Some i when i < limit -> (
      match src.text.[i] with
      | _ when dropped src i ->
          next_rune ~reading src ~limit { c with at = i + 1 }
      | '\\' when not c.after_backslash -> (
          let past_newline (j : int) : int option =
            next_rune ~reading src ~limit
              { at = j + 1; after_backslash = false }
          in
          match (reading, next i) with
          | _, Some j when Char.equal src.text.[j] '\n' -> past_newline j
          | Runes, Some j when Char.equal src.text.[j] '\r' -> (
              match next j with
              | Some k when Char.equal src.text.[k] '\n' -> past_newline k
              | _ -> Some i)
          | _ -> Some i)
      | _ -> Some i)
  | _ -> None

(* [next_rune] as [rune] reads, from [off], where the rune before [off] is
   not a backslash. *)
let rune_from (src : t) ~(limit : int) (off : int) : int option =
  next_rune ~reading:Runes src ~limit { at = off; after_backslash = false }

(* The offset after the last program byte before [off] which the lexer reads
   as a rune or a part of one, past the bytes that it drops and, with
   [escaped_newlines], the escaped newlines and gaps that it removes (see
   [next_rune]); or the offset where they start. *)
let rec rune_end_before ?(escaped_newlines : bool = true) (src : t) (off : int)
    : int =
  match program_offset_before src off with
  | None -> off
  | Some p when dropped src p -> rune_end_before ~escaped_newlines src p
  | Some p when escaped_newlines && Char.equal src.text.[p] '\n' -> (
      match escaping_backslash ~reading:Runes src p with
      | Some b -> rune_end_before src b
      | None -> p + 1)
  | Some p -> p + 1

(* The offset of the first program byte at or after [off] which [rune]
   reads and which is not a space or a tab. *)
let rec skip_blanks_forward (src : t) (off : int) : int option =
  match rune_from src ~limit:(program_end src) off with
  | Some i when Char.equal src.text.[i] ' ' || Char.equal src.text.[i] '\t' ->
      skip_blanks_forward src (i + 1)
  | i -> i

(* The offset after the last program byte before [off] which [rune] reads
   and which is not a blank (a space, a tab, a carriage return or a newline),
   or [off]. *)
let rec skip_blanks_backward (src : t) (off : int) : int =
  let e = rune_end_before src off in
  match program_offset_before src e with
  | Some p when Int.equal (p + 1) e ->
      if String_.is_space src.text.[p] then skip_blanks_backward src p else e
  | _ -> e

(* The offset of the first byte [c] of the program at or after [off]. *)
let rec find_program_byte (src : t) (off : int) (c : char) : int option =
  match program_offset_at src off with
  | Some i when Char.equal src.text.[i] c -> Some i
  | Some i -> find_program_byte src (i + 1) c
  | None -> None
