(* The JSON form of the arguments: a JSON array of strings, as docker build
   decodes it (RFC 8259, with the nesting depth limited to 10000), and in a
   pattern, with the elements '...' and '$X'. *)

open Dockerfile_tree

type outcome =
  (* an array of strings *)
  | Strings of json_array
  (* a valid array with an element that is not a string, at this span *)
  | Not_strings of span
  (* not a JSON array *)
  | Invalid

exception Syntax_error

let max_depth = 10000

let is_space (c : char) : bool =
  match c with
  | ' '
  | '\t'
  | '\n'
  | '\r' ->
      true
  | _ -> false

let rec skip_spaces (s : string) (i : int) ~(end_ : int) : int =
  if i < end_ && is_space s.[i] then skip_spaces s (i + 1) ~end_ else i

let expect (s : string) (i : int) ~(end_ : int) (c : char) : int =
  if i < end_ && Char.equal s.[i] c then i + 1 else raise Syntax_error

let hex_value (c : char) : int =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> raise Syntax_error

(* The code unit of the escape '\uXXXX' at [i], which starts at the 'u'. *)
let code_unit (s : string) (i : int) ~(end_ : int) : int =
  if i + 5 > end_ then raise Syntax_error
  else
    List.fold_left
      (fun (acc : int) (k : int) -> (acc * 16) + hex_value s.[i + k])
      0 [ 1; 2; 3; 4 ]

let replacement = Uchar.rep

(* The string that starts at the quote [i]: the offset after its closing
   quote and its decoded value. Invalid UTF-8 and unpaired surrogates are
   decoded as U+FFFD. *)
let read_string (s : string) (i : int) ~(end_ : int) : int * string =
  let buf = Buffer.create 16 in
  let rec chars (j : int) : int =
    if j >= end_ then raise Syntax_error
    else
      match s.[j] with
      | '"' -> j + 1
      | '\\' -> escape (j + 1)
      | c when Char.code c < 0x20 -> raise Syntax_error
      | c when Char.code c < 0x80 ->
          Buffer.add_char buf c;
          chars (j + 1)
      | _ -> (
          match Dockerfile_chars.rune_at s j with
          | Some u, len when j + len <= end_ ->
              Buffer.add_utf_8_uchar buf u;
              chars (j + len)
          | _ ->
              Buffer.add_utf_8_uchar buf replacement;
              chars (j + 1))
  and escape (j : int) : int =
    if j >= end_ then raise Syntax_error
    else
      let simple (c : char) : int =
        Buffer.add_char buf c;
        chars (j + 1)
      in
      match s.[j] with
      | '"' -> simple '"'
      | '\\' -> simple '\\'
      | '/' -> simple '/'
      | 'b' -> simple '\b'
      | 'f' -> simple '\x0c'
      | 'n' -> simple '\n'
      | 'r' -> simple '\r'
      | 't' -> simple '\t'
      | 'u' ->
          let unit = code_unit s j ~end_ in
          if unit >= 0xD800 && unit < 0xDC00 then (
            match
              if
                j + 6 < end_
                && Char.equal s.[j + 5] '\\'
                && Char.equal s.[j + 6] 'u'
              then
                let low = code_unit s (j + 6) ~end_ in
                if low >= 0xDC00 && low < 0xE000 then Some low else None
              else None
            with
            | Some low ->
                Buffer.add_utf_8_uchar buf
                  (Uchar.of_int
                     (0x10000 + ((unit - 0xD800) lsl 10) + (low - 0xDC00)));
                chars (j + 11)
            | None ->
                Buffer.add_utf_8_uchar buf replacement;
                chars (j + 5))
          else if unit >= 0xDC00 && unit < 0xE000 then (
            Buffer.add_utf_8_uchar buf replacement;
            chars (j + 5))
          else (
            Buffer.add_utf_8_uchar buf (Uchar.of_int unit);
            chars (j + 5))
      | _ -> raise Syntax_error
  in
  let after = chars (i + 1) in
  (after, Buffer.contents buf)

let rec skip_digits (s : string) (i : int) ~(end_ : int) : int =
  if i < end_ && Dockerfile_chars.is_ascii_digit s.[i] then
    skip_digits s (i + 1) ~end_
  else i

let one_or_more_digits (s : string) (i : int) ~(end_ : int) : int =
  let j = skip_digits s i ~end_ in
  if Int.equal j i then raise Syntax_error else j

let number_end (s : string) (i : int) ~(end_ : int) : int =
  let i = if i < end_ && Char.equal s.[i] '-' then i + 1 else i in
  let i =
    if i < end_ && Char.equal s.[i] '0' then i + 1
    else one_or_more_digits s i ~end_
  in
  let i =
    if i < end_ && Char.equal s.[i] '.' then one_or_more_digits s (i + 1) ~end_
    else i
  in
  if i < end_ && (Char.equal s.[i] 'e' || Char.equal s.[i] 'E') then
    let i =
      if i + 1 < end_ && (Char.equal s.[i + 1] '+' || Char.equal s.[i + 1] '-')
      then i + 2
      else i + 1
    in
    one_or_more_digits s i ~end_
  else i

(* A number is decoded as a 64-bit float: one beyond its range does not
   decode. *)
let read_number (s : string) (start : int) ~(end_ : int) : int =
  let j = number_end s start ~end_ in
  if Float.is_finite (float_of_string (String.sub s start (j - start))) then j
  else raise Syntax_error

let read_literal (s : string) (i : int) ~(end_ : int) (word : string) : int =
  let len = String.length word in
  if i + len <= end_ && String.equal (String.sub s i len) word then i + len
  else raise Syntax_error

(* The offset after the JSON value at [i], at the nesting depth [depth]. *)
let rec read_value (s : string) (i : int) ~(end_ : int) ~(depth : int) : int =
  if i >= end_ then raise Syntax_error
  else
    match s.[i] with
    | '"' -> fst (read_string s i ~end_)
    | '[' ->
        read_sequence s (i + 1) ~end_ ~depth:(depth + 1) ~close:']'
          (fun (j : int) -> read_value s j ~end_ ~depth:(depth + 1))
    | '{' ->
        read_sequence s (i + 1) ~end_ ~depth:(depth + 1) ~close:'}'
          (fun (j : int) ->
            if j < end_ && Char.equal s.[j] '"' then
              let j = fst (read_string s j ~end_) in
              let j = expect s (skip_spaces s j ~end_) ~end_ ':' in
              read_value s (skip_spaces s j ~end_) ~end_ ~depth:(depth + 1)
            else raise Syntax_error)
    | 't' -> read_literal s i ~end_ "true"
    | 'f' -> read_literal s i ~end_ "false"
    | 'n' -> read_literal s i ~end_ "null"
    | '-'
    | '0' .. '9' ->
        read_number s i ~end_
    | _ -> raise Syntax_error

(* The members of an array or an object after its opening bracket, each read
   by [member], up to [close]. *)
and read_sequence (s : string) (i : int) ~(end_ : int) ~(depth : int)
    ~(close : char) (member : int -> int) : int =
  if depth > max_depth then raise Syntax_error
  else
    let i = skip_spaces s i ~end_ in
    if i < end_ && Char.equal s.[i] close then i + 1
    else
      let rec members (i : int) : int =
        let i = skip_spaces s (member i) ~end_ in
        if i < end_ && Char.equal s.[i] ',' then
          members (skip_spaces s (i + 1) ~end_)
        else expect s i ~end_ close
      in
      members i

(* The metavariable '$X' at [i] in a pattern: its end. *)
let metavariable_end (s : string) (i : int) ~(end_ : int) : int option =
  let rec name_end (j : int) : int =
    if
      j < end_
      &&
      match s.[j] with
      | 'A' .. 'Z'
      | '_'
      | '0' .. '9' ->
          true
      | _ -> false
    then name_end (j + 1)
    else j
  in
  if
    i + 1 < end_
    && Char.equal s.[i] '$'
    &&
    match s.[i + 1] with
    | 'A' .. 'Z'
    | '_' ->
        true
    | _ -> false
  then Some (name_end (i + 1))
  else None

type element_reading = Element of json_element | Other_value of span

(* An element of the top-level array at [i]. *)
let read_element ~(input_kind : AST_bash.input_kind) (s : string) (i : int)
    ~(end_ : int) : element_reading * int =
  match input_kind with
  | Pattern when i + 3 <= end_ && String.equal (String.sub s i 3) "..." ->
      (Element (Json_ellipsis { start = i; end_ = i + 3 }), i + 3)
  | _ -> (
      match (input_kind, metavariable_end s i ~end_) with
      | Pattern, Some j ->
          ( Element
              (Json_metavar
                 {
                   span = { start = i; end_ = j };
                   value = String.sub s i (j - i);
                 }),
            j )
      | _ ->
          if i < end_ && Char.equal s.[i] '"' then
            let j, value = read_string s i ~end_ in
            (Element (Json_string { span = { start = i; end_ = j }; value }), j)
          else
            let j = read_value s i ~end_ ~depth:1 in
            (Other_value { start = i; end_ = j }, j))

(* The JSON array that the text [start, end_) of [s] holds, which starts
   with '['. *)
let parse ~(input_kind : AST_bash.input_kind) (s : string) ~(start : int)
    ~(end_ : int) : outcome =
  try
    let i = skip_spaces s (start + 1) ~end_ in
    let elements, close =
      if i < end_ && Char.equal s.[i] ']' then ([], i)
      else
        let rec elements (acc : element_reading list) (i : int) :
            element_reading list * int =
          let element, j = read_element ~input_kind s i ~end_ in
          let j = skip_spaces s j ~end_ in
          if j < end_ && Char.equal s.[j] ',' then
            elements (element :: acc) (skip_spaces s (j + 1) ~end_)
          else if j < end_ && Char.equal s.[j] ']' then
            (List.rev (element :: acc), j)
          else raise Syntax_error
        in
        elements [] i
    in
    if skip_spaces s (close + 1) ~end_ < end_ then Invalid
    else
      match
        List.find_map
          (function
            | Other_value span -> Some span
            | Element _ -> None)
          elements
      with
      | Some span -> Not_strings span
      | None ->
          Strings
            {
              open_ = start;
              elements =
                List.filter_map
                  (function
                    | Element e -> Some e
                    | Other_value _ -> None)
                  elements;
              close;
            }
  with
  | Syntax_error -> Invalid
