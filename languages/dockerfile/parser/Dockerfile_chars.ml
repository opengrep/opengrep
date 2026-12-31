(* The classes of bytes and runes that docker build reads a Dockerfile
   with. *)

(* The rune at [i] and its length in bytes; an invalid byte is a rune of
   length 1, and is not a Unicode character. *)
let rune_at (s : string) (i : int) : Uchar.t option * int =
  let d = String.get_utf_8_uchar s i in
  if Uchar.utf_decode_is_valid d then
    (Some (Uchar.utf_decode_uchar d), Uchar.utf_decode_length d)
  else (None, 1)

(* The length in bytes of the rune at [i], as [rune_at] gives it, without
   an allocation. *)
let rune_length (s : string) (i : int) : int =
  let d = String.get_utf_8_uchar s i in
  if Uchar.utf_decode_is_valid d then Uchar.utf_decode_length d else 1

(* Whether the rune at [i] is Unicode whitespace, without an allocation. *)
let is_unicode_space_at (s : string) (i : int) : bool =
  let d = String.get_utf_8_uchar s i in
  Uchar.utf_decode_is_valid d
  && Uucp.White.is_white_space (Uchar.utf_decode_uchar d)

let is_unicode_space (u : Uchar.t option) : bool =
  match u with
  | Some u -> Uucp.White.is_white_space u
  | None -> false

(* The length of the Unicode whitespace at [i], or 0. *)
let unicode_space_length (s : string) (i : int) : int =
  if is_unicode_space_at s i then rune_length s i else 0

(* The start of the rune that ends at [i], after [start]: the last byte
   before [i] which is not a continuation byte, when the sequence from it
   is a valid rune ending at [i], or else [i - 1]. *)
let rune_start_before (s : string) ~(start : int) (i : int) : int =
  let rec first_byte (j : int) : int =
    if j > start && i - j < 4 && Int.equal (Char.code s.[j] land 0xC0) 0x80 then
      first_byte (j - 1)
    else j
  in
  let j = first_byte (i - 1) in
  match rune_at s j with
  | Some _, len when Int.equal (j + len) i -> j
  | _ -> i - 1

(* The offset of the first byte of [s] in [start, end_) which is not
   Unicode whitespace, or [end_]. *)
let rec skip_unicode_spaces (s : string) (i : int) ~(end_ : int) : int =
  if i >= end_ then end_
  else
    match unicode_space_length s i with
    | 0 -> i
    | len when i + len <= end_ -> skip_unicode_spaces s (i + len) ~end_
    | _ -> i

(* The offset after the last byte of [s] in [start, end_) which is not
   Unicode whitespace, or [start]. *)
let rec trim_unicode_spaces_end (s : string) ~(start : int) (i : int) : int =
  if i <= start then start
  else
    let j = rune_start_before s ~start i in
    if is_unicode_space_at s j then trim_unicode_spaces_end s ~start j else i

(* [s] read rune by rune, with each invalid byte replaced by U+FFFD. *)
let valid_utf_8 (s : string) : string =
  if String.is_valid_utf_8 s then s
  else
    let buf = Buffer.create (String.length s + 8) in
    let rec from (i : int) : unit =
      if i < String.length s then
        match rune_at s i with
        | Some u, len ->
            Buffer.add_utf_8_uchar buf u;
            from (i + len)
        | None, _ ->
            Buffer.add_utf_8_uchar buf Uchar.rep;
            from (i + 1)
    in
    from 0;
    Buffer.contents buf

(* The offset of the first byte [c] of [s] in [start, end_). *)
let rec index_between (s : string) (c : char) ~(start : int) ~(end_ : int) :
    int option =
  if start >= end_ then None
  else if Char.equal s.[start] c then Some start
  else index_between s c ~start:(start + 1) ~end_

(* Tab, vertical tab, form feed, carriage return and space. *)
let is_ascii_blank (c : char) : bool =
  match c with
  | '\t'
  | '\x0b'
  | '\x0c'
  | '\r'
  | ' ' ->
      true
  | _ -> false

(* The bytes that end the words of flags: the ASCII whitespace and the
   bytes 0x85 and 0xA0, also inside a multi-byte character. *)
let is_flag_space (c : char) : bool =
  match c with
  | '\t'
  | '\n'
  | '\x0b'
  | '\x0c'
  | '\r'
  | ' '
  | '\x85'
  | '\xa0' ->
      true
  | _ -> false

(* The whitespace of the regular expressions of the directives: tab,
   newline, form feed, carriage return and space. *)
let is_directive_space (c : char) : bool =
  match c with
  | '\t'
  | '\n'
  | '\x0c'
  | '\r'
  | ' ' ->
      true
  | _ -> false

(* The end of the keyword of an instruction that starts at [i]: the first
   ASCII blank from [i], or [end_] *)
let rec keyword_end (s : string) (i : int) ~(end_ : int) : int =
  if i < end_ && not (is_ascii_blank s.[i]) then keyword_end s (i + 1) ~end_
  else i

(* Whether [lower], a keyword in lowercase, is one of the keywords of
   balena's cross-build instructions, which docker build accepts *)
let is_cross_build_keyword (lower : string) : bool =
  String.starts_with ~prefix:"cross_build" lower

(* Whether [lower], a keyword in lowercase, is the keyword of an
   instruction. *)
let is_instruction_keyword (lower : string) : bool =
  match lower with
  | "add"
  | "arg"
  | "cmd"
  | "copy"
  | "entrypoint"
  | "env"
  | "expose"
  | "from"
  | "healthcheck"
  | "label"
  | "maintainer"
  | "onbuild"
  | "run"
  | "shell"
  | "stopsignal"
  | "user"
  | "volume"
  | "workdir" ->
      true
  | _ -> false

(* The keyword [s] in lowercase, for the comparison with the keywords of
   the instructions, which are ASCII. Keywords are lowercased with the
   simple lowercase mapping of Unicode, under which the only characters
   outside ASCII that map into it are U+0130, to 'i', and U+212A, to 'k'. *)
let lowercase_keyword (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let rec from (i : int) : unit =
    if i < String.length s then
      match rune_at s i with
      | Some u, len when Int.equal (Uchar.to_int u) 0x130 ->
          Buffer.add_char buf 'i';
          from (i + len)
      | Some u, len when Int.equal (Uchar.to_int u) 0x212A ->
          Buffer.add_char buf 'k';
          from (i + len)
      | _, len ->
          Buffer.add_string buf (String.lowercase_ascii (String.sub s i len));
          from (i + len)
  in
  from 0;
  Buffer.contents buf

(* Each byte of [s] as the UTF-8 encoding of the code point equal to its
   value, and the offset of the byte that each byte of the result comes
   from, given those of [s]. *)
let latin1_to_utf8 (s : string) (origins : int array) : string * int array =
  let buf = Buffer.create (String.length s) in
  let result_origins =
    String.to_seq s
    |> Seq.mapi (fun (i : int) (c : char) ->
        Buffer.add_utf_8_uchar buf (Uchar.of_int (Char.code c));
        if Char.code c < 0x80 then [ origins.(i) ]
        else [ origins.(i); origins.(i) ])
    |> List.of_seq |> List.concat |> Array.of_list
  in
  (Buffer.contents buf, result_origins)
