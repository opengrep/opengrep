(* Logical lines: the physical lines of an instruction joined at their
   continuations, past the comment lines and empty lines between them, and
   the positions in the source of the bytes of a logical line. *)

open Dockerfile_tree
module Lines = Dockerfile_lines

(* The offset of the escape character that ends the line [start, end_],
   followed only by spaces and tabs, when the line continues: the escape
   character is the whole content before those blanks, or the byte before
   it is not the escape character. *)
let continuation (text : string) ~(escape : char) ~(start : int) (end_ : int) :
    int option =
  let rec before_blanks (i : int) : int =
    if i > start && (Char.equal text.[i - 1] ' ' || Char.equal text.[i - 1] '\t')
    then before_blanks (i - 1)
    else i
  in
  let e = before_blanks end_ in
  if e > start && Char.equal text.[e - 1] escape then
    if Int.equal (e - 1) start || not (Char.equal text.[e - 2] escape) then
      Some (e - 1)
    else None
  else None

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

(* The logical line that starts at the physical line [first], which is
   neither a comment nor empty, whether an empty line was skipped in it,
   and the cursor after its last line. *)
let read (reader : Lines.reader) ~(escape : char) (first : Lines.line)
    (cursor : Lines.cursor) : logical_line * bool * Lines.cursor =
  let text = reader.text in
  let segment (start : int) (line : Lines.line) : Bash_source.segment * bool =
    match continuation text ~escape ~start line.content_end with
    | Some e -> ({ start; end_ = e }, true)
    | None -> ({ start; end_ = line.content_end }, false)
  in
  let rec more (acc : Bash_source.segment list) (empty : bool)
      (cursor : Lines.cursor) : Bash_source.segment list * bool * Lines.cursor =
    match Lines.read reader Continuation cursor with
    | None, cursor -> (acc, empty, cursor)
    | Some line, cursor when is_comment text line -> more acc empty cursor
    | Some line, cursor when is_blank text line -> more acc true cursor
    | Some line, cursor -> (
        match segment line.start line with
        | seg, true -> more (seg :: acc) empty cursor
        | seg, false -> (seg :: acc, empty, cursor))
  in
  let start =
    Dockerfile_chars.skip_unicode_spaces text first.start
      ~end_:first.content_end
  in
  let segments, empty, cursor =
    match segment start first with
    | seg, true -> more [ seg ] false cursor
    | seg, false -> ([ seg ], false, cursor)
  in
  ( make text ~anchor:start ~first_line:first.number ~last_line:cursor.last_read
      (List.rev segments),
    empty,
    cursor )

(* The index of the segment which holds the byte at [i] of the text of the
   logical line, or ends at [i]. *)
let segment_index (line : logical_line) (i : int) : int =
  let rec search (lo : int) (hi : int) : int =
    if lo >= hi then lo
    else
      let mid = (lo + hi + 1) / 2 in
      if line.starts.(mid) <= i then search mid hi else search lo (mid - 1)
  in
  search 0 (Array.length line.segments - 1)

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
