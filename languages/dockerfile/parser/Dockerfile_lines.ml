(* The physical lines of a Dockerfile, and the reading of them, which with
   [Upstream] stops at the first line longer than docker build reads. *)

type line = {
  (* from 1 *)
  number : int;
  (* the first byte, after the byte order mark on the first line *)
  start : int;
  (* the end of the line without its trailing carriage returns and newline *)
  content_end : int;
  (* the start of the next line *)
  next : int;
}

(* The longest line docker build reads, in bytes, from the start of the
   input on the first line, up to its newline. *)
let max_line_length = 65535
let byte_order_mark = "\xef\xbb\xbf"

(* The offset after the last byte of [start, end_) which is not a carriage
   return or a newline. *)
let rec content_end (text : string) ~(start : int) (end_ : int) : int =
  if
    end_ > start
    && (Char.equal text.[end_ - 1] '\r' || Char.equal text.[end_ - 1] '\n')
  then content_end text ~start (end_ - 1)
  else end_

(* The physical lines of [text], and the index of the first one which is
   longer than [max_line_length]. *)
let split (text : string) : line array * int option =
  let len = String.length text in
  let bom_end =
    if String.starts_with ~prefix:byte_order_mark text then 3 else 0
  in
  let rec lines (number : int) (raw_start : int) (acc : line list)
      (too_long : int option) : line list * int option =
    if raw_start >= len then (List.rev acc, too_long)
    else
      let newline = String.index_from_opt text raw_start '\n' in
      let before_newline = Option.value newline ~default:len in
      let next =
        match newline with
        | Some nl -> nl + 1
        | None -> len
      in
      let start = if Int.equal number 1 then bom_end else raw_start in
      let line =
        {
          number;
          start;
          content_end = content_end text ~start before_newline;
          next;
        }
      in
      let too_long =
        match too_long with
        | None when before_newline - raw_start > max_line_length ->
            Some (number - 1)
        | _ -> too_long
      in
      lines (number + 1) next (line :: acc) too_long
  in
  let lines, too_long = lines 1 0 [] None in
  (Array.of_list lines, too_long)

(* Where the next line is read from. With [Upstream], the reading stops at
   the first line that is too long. When a continuation reaches it, the
   instruction ends before it and its first bytes are read as one more line,
   the last one ([Prefix]). *)
type cut = Before_cut | Prefix | After_cut

type cursor = {
  (* the index of the next line *)
  next : int;
  cut : cut;
  (* the number of the last line read, or 0 *)
  last_read : int;
}

type reader = {
  text : string;
  lines : line array;
  (* the index of the first line that is too long, with [Upstream] *)
  limit : int option;
}

type context = Instruction_start | Continuation | Body

let make (strictness : Dockerfile_tree.strictness) (text : string) : reader =
  let lines, too_long = split text in
  let limit =
    match strictness with
    | Upstream -> too_long
    | Lenient -> None
  in
  { text; lines; limit }

let start : cursor = { next = 0; cut = Before_cut; last_read = 0 }

(* The first [max_line_length + 1] bytes of a line that is too long. *)
let prefix (reader : reader) (line : line) : line =
  let end_ = line.start + max_line_length + 1 in
  {
    line with
    content_end = content_end reader.text ~start:line.start end_;
    next = end_;
  }

let read (reader : reader) (context : context) (c : cursor) :
    line option * cursor =
  match c.cut with
  | After_cut -> (None, c)
  | Prefix ->
      let line = prefix reader reader.lines.(c.next) in
      ( Some line,
        { next = c.next + 1; cut = After_cut; last_read = line.number } )
  | Before_cut -> (
      match reader.limit with
      | Some limit when Int.equal c.next limit -> (
          match context with
          | Continuation -> (None, { c with cut = Prefix })
          | Instruction_start
          | Body ->
              (None, { c with cut = After_cut }))
      | _ when c.next >= Array.length reader.lines -> (None, c)
      | _ ->
          let line = reader.lines.(c.next) in
          (Some line, { c with next = c.next + 1; last_read = line.number }))

(* Whether the reading stopped at a line that is too long. *)
let reached_limit (c : cursor) : bool =
  match c.cut with
  | Before_cut -> false
  | Prefix
  | After_cut ->
      true

(* The number of lines. *)
let count (reader : reader) : int = Array.length reader.lines
