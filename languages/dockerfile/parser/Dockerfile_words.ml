(* The words of the argument text: the flags, the list form, and the words
   of the names and pairs. *)

open Dockerfile_tree
module Chars = Dockerfile_chars

(* The word of a flag at [i]: its end, its text without quotes and escape
   characters, and the origin of each byte of the text. The word ends at a
   flag space outside quotes. *)
let flag_word (s : string) ~(escape : char) (i : int) ~(end_ : int) :
    int * string * int array =
  let buf = Buffer.create 16 in
  let rec read (j : int) (quote : char option) (origins : int list) :
      int * int list =
    if j >= end_ then (j, origins)
    else
      let c = s.[j] in
      match quote with
      | None when Chars.is_flag_space c -> (j, origins)
      | _ when Char.equal c escape ->
          if j + 1 < end_ then (
            Buffer.add_char buf s.[j + 1];
            read (j + 2) quote ((j + 1) :: origins))
          else (j + 1, origins)
      | Some q when Char.equal c q -> read (j + 1) None origins
      | None when Char.equal c '\'' || Char.equal c '"' ->
          read (j + 1) (Some c) origins
      | _ ->
          Buffer.add_char buf c;
          read (j + 1) quote (j :: origins)
  in
  let j, origins = read i None [] in
  (j, Buffer.contents buf, Array.of_list (List.rev origins))

let rec skip_flag_spaces (s : string) (i : int) ~(end_ : int) : int =
  if i < end_ && Chars.is_flag_space s.[i] then skip_flag_spaces s (i + 1) ~end_
  else i

(* The flags at the start of the argument text [start, end_), and the
   offset where the argument text continues after them. *)
let flags ~(strictness : strictness) ~(escape : char) (s : string)
    ~(start : int) ~(end_ : int) : flag list * int =
  let rec read (acc : flag list) (i : int) : flag list * int =
    let i = skip_flag_spaces s i ~end_ in
    if i + 1 < end_ && Char.equal s.[i] '-' && Char.equal s.[i + 1] '-' then
      let j, value, origins = flag_word s ~escape i ~end_ in
      if String.equal value "--" then (List.rev acc, j)
      else
        let value, origins =
          match strictness with
          | Upstream -> Chars.latin1_to_utf8 value origins
          | Lenient -> (value, origins)
        in
        read ({ span = { start = i; end_ = j }; value; origins } :: acc) j
    else (List.rev acc, i)
  in
  read [] start

(* The words of [start, end_) between runs of ASCII blanks. *)
let list (s : string) ~(start : int) ~(end_ : int) : word list =
  let rec read (acc : word list) (i : int) : word list =
    let rec skip (i : int) : int =
      if i < end_ && Chars.is_ascii_blank s.[i] then skip (i + 1) else i
    in
    let i = skip i in
    if i >= end_ then List.rev acc
    else
      let rec word_end (j : int) : int =
        if j < end_ && not (Chars.is_ascii_blank s.[j]) then word_end (j + 1)
        else j
      in
      let j = word_end i in
      read
        ({ span = { start = i; end_ = j }; value = String.sub s i (j - i) }
        :: acc)
        j
  in
  read [] start

(* The words of the names and pairs in [start, end_): Unicode whitespace
   outside quotes separates them; quotes and escape characters stay in the
   words, but for an escape character at the end of the text, which is
   dropped. The words are read rune by rune, so that an invalid byte is
   U+FFFD in the value of its word. *)
let names (s : string) ~(escape : char) ~(start : int) ~(end_ : int) : word list
    =
  (* the end of the word at [i] and the end of its value *)
  let rec word (j : int) (quote : char option) : int * int =
    if j >= end_ then (j, j)
    else
      let u, len = Chars.rune_at s j in
      let c = s.[j] in
      match quote with
      | None when Chars.is_unicode_space u -> (j, j)
      | None
      | Some '"'
        when Char.equal c escape ->
          if j + 1 < end_ then
            let _, next_len = Chars.rune_at s (j + 1) in
            word (j + 1 + next_len) quote
          else (j + 1, j)
      | None when Char.equal c '\'' || Char.equal c '"' -> word (j + 1) (Some c)
      | Some q when Char.equal c q -> word (j + 1) None
      | _ -> word (j + len) quote
  in
  let rec read (acc : word list) (i : int) : word list =
    let i = Chars.skip_unicode_spaces s i ~end_ in
    if i >= end_ then List.rev acc
    else
      let j, value_end = word i None in
      let j = Int.min j end_ and value_end = Int.min value_end end_ in
      (* a word that is only the escape character at the end is dropped *)
      if Int.equal value_end i then read acc j
      else
        read
          ({
             span = { start = i; end_ = value_end };
             value = Chars.valid_utf_8 (String.sub s i (value_end - i));
           }
          :: acc)
          j
  in
  read [] start
