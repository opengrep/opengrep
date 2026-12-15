(* Logical lines: the physical lines of an instruction joined at their
   continuations, past the comment lines and empty lines between them, and
   the positions in the source of the bytes of a logical line. *)

open Dockerfile_tree
module Lines = Dockerfile_lines

(* How the line [start, end_] ends, past its trailing spaces and tabs. *)
type line_end =
  (* at the offset of the escape character that continues the line: one
     escape character, not preceded by another *)
  | Continues of int
  (* at the offset of a run of two or more escape characters, which does
     not continue the line *)
  | Escaped_escape of int
  | Ends

let line_end (text : string) ~(escape : char) ~(start : int) (end_ : int) :
    line_end =
  let rec before (c : char -> bool) (i : int) : int =
    if i > start && c text.[i - 1] then before c (i - 1) else i
  in
  let e =
    before (fun (c : char) -> Char.equal c ' ' || Char.equal c '\t') end_
  in
  let run = before (Char.equal escape) e in
  match e - run with
  | 0 -> Ends
  | 1 -> Continues run
  | _ -> Escaped_escape run

(* Whether the line is a comment: its first byte that is not Unicode
   whitespace is '#'. *)
let is_comment (text : string) (line : Lines.line) : bool =
  let i =
    Dockerfile_chars.skip_unicode_spaces text line.start ~end_:line.content_end
  in
  i < line.content_end && Char.equal text.[i] '#'

(* Whether the line is empty or only Unicode whitespace. *)
let is_blank (text : string) (line : Lines.line) : bool =
  Int.equal
    (Dockerfile_chars.skip_unicode_spaces text line.start ~end_:line.content_end)
    line.content_end

let make (source : string) ~(anchor : int) ~(first_line : int)
    ~(last_line : int) (segments : Bash_source.segment list) : logical_line =
  let segments =
    List.filter (fun (s : Bash_source.segment) -> s.end_ > s.start) segments
    |> Array.of_list
  in
  let buf = Buffer.create 80 in
  let starts =
    Array.map
      (fun (s : Bash_source.segment) ->
        let at = Buffer.length buf in
        Buffer.add_substring buf source s.start (s.end_ - s.start);
        at)
      segments
  in
  {
    text = Buffer.contents buf;
    segments;
    starts;
    anchor;
    first_line;
    last_line;
  }

(* Which lines continue that docker build does not continue, when the next
   line is not an instruction, which docker build rejects. *)
type lenient_continuation =
  | Docker_continuations
  (* a line that ends with a run of escape characters, which is dropped, as
     its author meant a continuation *)
  | Escaped_escapes
  (* also any other line, with its newline, as in a quoted string of shell
     text that spans lines *)
  | All_lines

(* Whether the logical line after [cursor], past comment lines and empty
   lines, as docker build reads it, does not start with the keyword of an
   instruction. *)
let rec continued_by_text (reader : Lines.reader) ~(escape : char)
    (cursor : Lines.cursor) : bool =
  let text = reader.text in
  match Lines.read reader Instruction_start cursor with
  | None, _ -> false
  | Some line, cursor when is_comment text line || is_blank text line ->
      continued_by_text reader ~escape cursor
  | Some line, cursor ->
      let logical, _, _ =
        read ~continuation:Docker_continuations reader ~escape line cursor
      in
      let s = logical.text in
      let end_ = String.length s in
      let start = Dockerfile_chars.skip_unicode_spaces s 0 ~end_ in
      let lower =
        Dockerfile_chars.lowercase_keyword
          (String.sub s start
             (Dockerfile_chars.keyword_end s start ~end_ - start))
      in
      not
        (Dockerfile_chars.is_instruction_keyword lower
        || Dockerfile_chars.is_cross_build_keyword lower)

(* The logical line that starts at the physical line [first], which is
   neither a comment nor empty, whether an empty line was skipped in it,
   and the cursor after its last line. *)
and read ~(continuation : lenient_continuation) (reader : Lines.reader)
    ~(escape : char) (first : Lines.line) (cursor : Lines.cursor) :
    logical_line * bool * Lines.cursor =
  let text = reader.text in
  let segments (start : int) (line : Lines.line) (cursor : Lines.cursor) :
      Bash_source.segment list * bool =
    let whole : Bash_source.segment = { start; end_ = line.content_end } in
    match line_end text ~escape ~start line.content_end with
    | Continues e -> ([ { start; end_ = e } ], true)
    | Escaped_escape e
      when (match continuation with
           | Escaped_escapes
           | All_lines ->
               true
           | Docker_continuations -> false)
           && continued_by_text reader ~escape cursor ->
        ([ { start; end_ = e } ], true)
    | Ends
      when (match continuation with
           | All_lines -> true
           | Escaped_escapes
           | Docker_continuations ->
               false)
           && continued_by_text reader ~escape cursor ->
        (* the newline, without the carriage returns before it *)
        ([ { start = line.next - 1; end_ = line.next }; whole ], true)
    | Escaped_escape _
    | Ends ->
        ([ whole ], false)
  in
  let rec more (acc : Bash_source.segment list) (empty : bool)
      (cursor : Lines.cursor) : Bash_source.segment list * bool * Lines.cursor =
    match Lines.read reader Continuation cursor with
    | None, cursor -> (acc, empty, cursor)
    | Some line, cursor when is_comment text line -> more acc empty cursor
    | Some line, cursor when is_blank text line -> more acc true cursor
    | Some line, cursor -> (
        match segments line.start line cursor with
        | segs, true -> more (segs @ acc) empty cursor
        | segs, false -> (segs @ acc, empty, cursor))
  in
  let start =
    Dockerfile_chars.skip_unicode_spaces text first.start
      ~end_:first.content_end
  in
  let segments, empty, cursor =
    match segments start first cursor with
    | segs, true -> more segs false cursor
    | segs, false -> (segs, false, cursor)
  in
  ( make text ~anchor:start ~first_line:first.number ~last_line:cursor.last_read
      (List.rev segments),
    empty,
    cursor )

(* The index of the segment which holds the byte at [i] of the text of the
   logical line, or ends at [i]. *)
let segment_index (line : logical_line) (i : int) : int =
  Bash_source.last_starting_at_or_before line.starts ~start:Fun.id i

(* The offset in the source of the byte at [i] of the logical line, or of
   the end of the line for [i] at its end. *)
let source_offset (line : logical_line) (i : int) : int =
  if Int.equal (Array.length line.segments) 0 then line.anchor
  else
    let k = segment_index line i in
    let seg = line.segments.(k) in
    if i - line.starts.(k) >= seg.end_ - seg.start then seg.end_
    else seg.start + (i - line.starts.(k))

(* The offset in the source after the byte before [i] of the logical line,
   or the offset of the line for [i] at its start. *)
let source_end (line : logical_line) (i : int) : int =
  if i <= 0 then source_offset line 0 else source_offset line (i - 1) + 1

(* The range of the source that the span covers. *)
let source_range (line : logical_line) (span : span) : Bash_source.segment =
  if span.end_ <= span.start then
    let at = source_offset line span.start in
    { start = at; end_ = at }
  else
    { start = source_offset line span.start; end_ = source_end line span.end_ }

(* The segments of the source that the span covers, without the gaps. *)
let source_segments (line : logical_line) (span : span) :
    Bash_source.segment list =
  if span.end_ <= span.start then [ source_range line span ]
  else
    let first = segment_index line span.start in
    let last = segment_index line (span.end_ - 1) in
    List.init
      (last - first + 1)
      (fun (j : int) ->
        let k = first + j in
        let seg = line.segments.(k) in
        let from = line.starts.(k) in
        {
          Bash_source.start = seg.start + Int.max 0 (span.start - from);
          end_ = seg.start + Int.min (seg.end_ - seg.start) (span.end_ - from);
        })
