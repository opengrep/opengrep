(* The here-document markers of an instruction line and their names. The
   line is split into words as a shell splits it, where the backslash is
   the escape character and expansions are kept as their text; the text of
   an expansion outside double quotes is split at its whitespace. A word
   that is a marker is then read again, with quotes removed and escapes
   applied, for the name of its here-document. *)

open Dockerfile_tree
module Chars = Dockerfile_chars

(* A word of the line: its span and its text, and whether it starts in the
   text of an expansion. *)
type line_word = { word : word; in_expansion : bool }

exception Cannot_split

(* The text of a line that is split: [s] up to [end_]. *)
type line = { s : string; end_ : int }

(* The word being read: its start, whether it starts in the text of an
   expansion, and its parts, the last one first. *)
type current_word = { start : int; in_expansion : bool; parts : string list }

(* The state of the splitting: the word being read, the words read, the
   last one first, and the depth of expansions at the current byte. *)
type split = {
  current : current_word option;
  words : line_word list;
  depth : int;
}

let empty_split : split = { current = None; words = []; depth = 0 }

let flush (sp : split) (at : int) : split =
  match sp.current with
  | Some { start; in_expansion; parts } ->
      {
        sp with
        current = None;
        words =
          {
            word =
              {
                span = { start; end_ = at };
                value = String.concat "" (List.rev parts);
              };
            in_expansion;
          }
          :: sp.words;
      }
  | None -> sp

let add (sp : split) (at : int) (text : string) : split =
  match sp.current with
  | None ->
      {
        sp with
        current =
          Some { start = at; in_expansion = sp.depth > 0; parts = [ text ] };
      }
  | Some w -> { sp with current = Some { w with parts = text :: w.parts } }

let rune (ln : line) (i : int) : Uchar.t option * int =
  let u, len = Chars.rune_at ln.s i in
  (u, Int.min len (ln.end_ - i))

let sub (ln : line) (i : int) (len : int) : string = String.sub ln.s i len

(* The rune at [i] as a part of a word: whitespace, when [split], ends the
   word. *)
let add_rune (ln : line) (sp : split) ~(split : bool) (i : int) : int * split =
  let u, len = rune ln i in
  ( i + len,
    if split && Chars.is_unicode_space u then flush sp i
    else add sp i (sub ln i len) )

let is_name_rune (u : Uchar.t option) : bool =
  match u with
  | Some u -> (
      Uchar.equal u (Uchar.of_char '_')
      ||
      match Uucp.Gc.general_category u with
      | `Lu
      | `Ll
      | `Lt
      | `Lm
      | `Lo
      | `Nd ->
          true
      | _ -> false)
  | None -> false

let is_digit_rune (u : Uchar.t option) : bool =
  match u with
  | Some u -> (
      match Uucp.Gc.general_category u with
      | `Nd -> true
      | _ -> false)
  | None -> false

let is_special_parameter (c : char) : bool =
  match c with
  | '@'
  | '*'
  | '#'
  | '?'
  | '-'
  | '$'
  | '!'
  | '0' ->
      true
  | _ -> false

(* The end of the parameter name at [i], or [i]: a run of letters, digits
   and '_', or of digits, or one special parameter. *)
let name_end (ln : line) (i : int) : int =
  let rec run (pred : Uchar.t option -> bool) (j : int) : int =
    if j < ln.end_ then
      let u, len = rune ln j in
      if pred u then run pred (j + len) else j
    else j
  in
  if i >= ln.end_ then i
  else
    let u, _ = rune ln i in
    if is_digit_rune u then run is_digit_rune i
    else if is_name_rune u then run is_name_rune i
    else if is_special_parameter ln.s.[i] then i + 1
    else i

let rec single_quoted (ln : line) (sp : split) ~(split : bool) (i : int) :
    int * split =
  (* [i] is after the opening quote *)
  if i >= ln.end_ then raise Cannot_split
  else if Char.equal ln.s.[i] '\'' then (i + 1, add sp i "'")
  else
    let i, sp = add_rune ln sp ~split i in
    single_quoted ln sp ~split i

and double_quoted (ln : line) (sp : split) ~(split : bool) (i : int) :
    int * split =
  if i >= ln.end_ then raise Cannot_split
  else
    match ln.s.[i] with
    | '"' -> (i + 1, add sp i "\"")
    | '\\' when i + 1 >= ln.end_ -> raise Cannot_split
    | '\\'
      when Char.equal ln.s.[i + 1] '"'
           || Char.equal ln.s.[i + 1] '$'
           || Char.equal ln.s.[i + 1] '\\' ->
        double_quoted ln (add sp i (sub ln i 2)) ~split (i + 2)
    | '\\' -> double_quoted ln (add sp i "\\") ~split (i + 1)
    | '$' ->
        let i, sp = dollar ln sp ~split i in
        double_quoted ln sp ~split i
    | _ ->
        let i, sp = add_rune ln sp ~split i in
        double_quoted ln sp ~split i

(* The text of an expansion after its operator, up to [stop]: the offset
   after [stop]. With [unescape], a backslash is removed and the rune after
   it kept. *)
and expansion_text (ln : line) (sp : split) ~(split : bool) ~(unescape : bool)
    ~(stop : char) (i : int) : int * split =
  let continue ((i, sp) : int * split) : int * split =
    expansion_text ln sp ~split ~unescape ~stop i
  in
  if i >= ln.end_ then raise Cannot_split
  else
    match ln.s.[i] with
    | c when Char.equal c stop -> (i + 1, add sp i (String.make 1 c))
    | '\\' ->
        let sp = if unescape then sp else add sp i "\\" in
        if i + 1 >= ln.end_ then raise Cannot_split
        else continue (add_rune ln sp ~split (i + 1))
    | '\'' -> continue (single_quoted ln (add sp i "'") ~split (i + 1))
    | '"' -> continue (double_quoted ln (add sp i "\"") ~split (i + 1))
    | '$' -> continue (dollar ln sp ~split i)
    | _ -> continue (add_rune ln sp ~split i)

(* The expansion at the '$' at [i]: the offset after it. Whitespace in its
   text ends the word when [split]. *)
and dollar (ln : line) (sp : split) ~(split : bool) (i : int) : int * split =
  if i + 1 < ln.end_ && Char.equal ln.s.[i + 1] '{' then (
    let sp = { (add sp i "${") with depth = sp.depth + 1 } in
    let j = name_end ln (i + 2) in
    if Int.equal j (i + 2) then raise Cannot_split;
    let sp = add sp (i + 2) (sub ln (i + 2) (j - i - 2)) in
    let text (stop : char) ~(unescape : bool) ((k, sp) : int * split) :
        int * split =
      expansion_text ln sp ~split ~unescape ~stop k
    in
    let after, sp =
      if j >= ln.end_ then raise Cannot_split
      else
        match ln.s.[j] with
        | '}' -> (j + 1, add sp j "}")
        | ('-' | '+' | '?') as c ->
            text '}' ~unescape:true (j + 1, add sp j (String.make 1 c))
        | ('#' | '%') as c ->
            text '}' ~unescape:false (j + 1, add sp j (String.make 1 c))
        | '/' ->
            let k =
              if j + 1 < ln.end_ && Char.equal ln.s.[j + 1] '/' then j + 2
              else j + 1
            in
            text '}' ~unescape:false
              (text '/' ~unescape:false (k, add sp j (sub ln j (k - j))))
        | ':' when j + 1 < ln.end_ -> (
            match ln.s.[j + 1] with
            | '#'
            | '%' ->
                raise Cannot_split
            | ('-' | '+' | '?') as c ->
                text '}' ~unescape:true
                  (j + 2, add sp j (String.make 1 ':' ^ String.make 1 c))
            | _ ->
                let _, len = rune ln (j + 1) in
                text '}' ~unescape:false
                  (j + 1 + len, add sp j (sub ln j (1 + len))))
        | _ -> raise Cannot_split
    in
    (after, { sp with depth = sp.depth - 1 }))
  else
    let j = name_end ln (i + 1) in
    ((if Int.equal j (i + 1) then i + 1 else j), add sp i (sub ln i (j - i)))

(* The words of [start, end_) of [s], or [None] when the line does not
   split: an unclosed quote or an invalid expansion. *)
let split_line (s : string) ~(start : int) ~(end_ : int) : line_word list option
    =
  let ln = { s; end_ } in
  let is_blank (c : char) : bool =
    Char.equal c ' ' || Char.equal c '\t' || Char.equal c '\r'
  in
  let rec top ((i, sp) : int * split) : split =
    if i >= end_ then flush sp i
    else
      match s.[i] with
      | '\\' ->
          if i + 1 < end_ then
            let _, len = rune ln (i + 1) in
            top (i + 1 + len, add sp i (sub ln i (1 + len)))
          else top (i + 1, add sp i "\\")
      | '\'' -> top (single_quoted ln (add sp i "'") ~split:false (i + 1))
      | '"' -> top (double_quoted ln (add sp i "\"") ~split:false (i + 1))
      | '$' -> top (dollar ln sp ~split:true i)
      | '<' when i + 1 < end_ && Char.equal s.[i + 1] '<' ->
          (* the blanks after '<<' stay in the word *)
          let rec blanks_end (j : int) : int =
            if j < end_ && is_blank s.[j] then blanks_end (j + 1) else j
          in
          let j = blanks_end (i + 2) in
          top (j, add sp i (sub ln i (j - i)))
      | _ -> top (add_rune ln sp ~split:true i)
  in
  match top (start, empty_split) with
  | sp -> Some (List.rev sp.words)
  | exception Cannot_split -> None

(* The reading of the rest of a marker for its name. *)
type name_reading =
  | Name of string
  (* the rest is not one word *)
  | Not_a_name
  (* the rest does not parse *)
  | Name_error of error_kind

exception Rest_error of marker_rest_error
exception Not_one_word

(* The name that the rest [rest] of a marker gives: its words with quotes
   removed and escapes applied, which must be exactly one. *)
let read_name (rest : string) : name_reading =
  let len = String.length rest in
  let ln = { s = rest; end_ = len } in
  (* the expansion at [i], kept as its text; an expansion with an operator
     gives no name *)
  let dollar (sp : split) (i : int) : int * split =
    if i + 1 < len && Char.equal rest.[i + 1] '{' then
      match String.index_from_opt rest i '}' with
      | None -> raise (Rest_error Missing_closing_brace)
      | Some close ->
          let j = name_end ln (i + 2) in
          if Int.equal j close && j > i + 2 then
            (close + 1, add sp i (sub ln i (close + 1 - i)))
          else raise Not_one_word
    else
      let j = name_end ln (i + 1) in
      (Int.max (i + 1) j, add sp i (sub ln i (Int.max 1 (j - i))))
  in
  let rec outside ((i, sp) : int * split) : split =
    if i >= len then flush sp i
    else
      match rest.[i] with
      | '\\' ->
          if i + 1 < len then
            let _, l = rune ln (i + 1) in
            outside (i + 1 + l, add sp i (sub ln (i + 1) l))
          else outside (i + 1, sp)
      | '\'' -> outside (single (add sp i "") (i + 1))
      | '"' -> outside (double (add sp i "") (i + 1))
      | '$' -> outside (dollar sp i)
      | _ -> outside (add_rune ln sp ~split:true i)
  and single (sp : split) (i : int) : int * split =
    match String.index_from_opt rest i '\'' with
    | Some j -> (j + 1, add sp i (sub ln i (j - i)))
    | None -> raise (Rest_error Unclosed_single_quote)
  and double (sp : split) (i : int) : int * split =
    if i >= len then raise (Rest_error Unclosed_double_quote)
    else
      match rest.[i] with
      | '"' -> (i + 1, sp)
      | '\\'
        when i + 1 < len
             && (Char.equal rest.[i + 1] '"'
                || Char.equal rest.[i + 1] '$'
                || Char.equal rest.[i + 1] '\\') ->
          double (add sp i (String.make 1 rest.[i + 1])) (i + 2)
      | '$' ->
          let i, sp = dollar sp i in
          double sp i
      | _ ->
          let _, l = rune ln i in
          double (add sp i (sub ln i l)) (i + l)
  in
  (* a byte order mark that starts the rest is skipped *)
  let first =
    if String.starts_with ~prefix:Dockerfile_lines.byte_order_mark rest then 3
    else 0
  in
  match outside (first, empty_split) with
  | sp -> (
      match sp.words with
      | [ { word = { value; _ }; _ } ] when not (String.equal value "") ->
          Name value
      | _ -> Not_a_name)
  | exception Rest_error cause -> Name_error (Marker_rest (rest, cause))
  | exception Not_one_word -> Not_a_name

(* The parts of a marker word: digits, '<<', an optional '-', optional
   whitespace, and a rest without '<'. *)
let marker_parts (value : string) : (string * bool * string) option =
  let len = String.length value in
  let rec digits_end (i : int) : int =
    if i < len && Char.Ascii.is_digit value.[i] then digits_end (i + 1) else i
  in
  let d = digits_end 0 in
  if d + 1 < len && Char.equal value.[d] '<' && Char.equal value.[d + 1] '<'
  then
    let after = d + 2 in
    let chomp, after =
      if after < len && Char.equal value.[after] '-' then (true, after + 1)
      else (false, after)
    in
    let rec spaces_end (i : int) : int =
      if i < len && Chars.is_directive_space value.[i] then spaces_end (i + 1)
      else i
    in
    let rest_start = spaces_end after in
    let rest = String.sub value rest_start (len - rest_start) in
    if String.equal rest "" || String.contains rest '<' then None
    else Some (String.sub value 0 d, chomp, rest)
  else None

let count_quotes (s : string) : int =
  String.fold_left
    (fun (n : int) (c : char) ->
      if Char.equal c '\'' || Char.equal c '"' then n + 1 else n)
    0 s

(* A marker of the line: its span, its name, the digits of its descriptor,
   whether it expands and whether it removes leading tabs. *)
type marker = {
  marker_span : span;
  marker_name : string;
  digits : string;
  marker_expands : bool;
  marker_chomp : bool;
}

(* The markers of the line [start, end_) of [s], and the errors of the
   markers in the text of an expansion whose rest does not parse, which are
   not markers. A rest of a word outside expansions does not parse only when
   the word ends inside an expansion, and gives no error. *)
let markers (s : string) ~(start : int) ~(end_ : int) :
    marker list * (span * error_kind) list =
  match split_line s ~start ~end_ with
  | None -> ([], [])
  | Some words ->
      let markers, errors =
        List.fold_left
          (fun ((markers, errors) : marker list * (span * error_kind) list)
               ({ word; in_expansion } : line_word) ->
            match marker_parts word.value with
            | None -> (markers, errors)
            | Some (digits, chomp, rest) -> (
                match read_name rest with
                | Name name ->
                    ( {
                        marker_span = word.span;
                        marker_name = name;
                        digits;
                        marker_expands =
                          Int.equal (count_quotes name) (count_quotes rest);
                        marker_chomp = chomp;
                      }
                      :: markers,
                      errors )
                | Not_a_name -> (markers, errors)
                | Name_error kind when in_expansion ->
                    (markers, (word.span, kind) :: errors)
                | Name_error _ -> (markers, errors)))
          ([], []) words
      in
      (List.rev markers, List.rev errors)
