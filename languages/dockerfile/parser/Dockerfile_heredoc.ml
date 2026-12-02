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

(* The state of the splitting of one line, which the splitting owns. *)
type splitter = {
  s : string;
  end_ : int;
  buf : Buffer.t;
  mutable start : int option;
  mutable start_in_expansion : bool;
  mutable words : line_word list;
  (* the depth of expansions at the current byte *)
  mutable depth : int;
}

let make_splitter (s : string) ~(end_ : int) : splitter =
  {
    s;
    end_;
    buf = Buffer.create 32;
    start = None;
    start_in_expansion = false;
    words = [];
    depth = 0;
  }

let flush (st : splitter) (at : int) : unit =
  match st.start with
  | Some start ->
      st.words <-
        {
          word = { span = { start; end_ = at }; value = Buffer.contents st.buf };
          in_expansion = st.start_in_expansion;
        }
        :: st.words;
      Buffer.clear st.buf;
      st.start <- None
  | None -> ()

let add (st : splitter) (at : int) (text : string) : unit =
  (match st.start with
  | None ->
      st.start <- Some at;
      st.start_in_expansion <- st.depth > 0
  | Some _ -> ());
  Buffer.add_string st.buf text

let rune (st : splitter) (i : int) : Uchar.t option * int =
  let u, len = Chars.rune_at st.s i in
  (u, Int.min len (st.end_ - i))

let sub (st : splitter) (i : int) (len : int) : string = String.sub st.s i len

(* The rune at [i] as a part of a word: whitespace, when [split], ends the
   word. *)
let add_rune (st : splitter) ~(split : bool) (i : int) : int =
  let u, len = rune st i in
  if split && Chars.is_unicode_space u then flush st i
  else add st i (sub st i len);
  i + len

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
let name_end (st : splitter) (i : int) : int =
  let rec run (pred : Uchar.t option -> bool) (j : int) : int =
    if j < st.end_ then
      let u, len = rune st j in
      if pred u then run pred (j + len) else j
    else j
  in
  if i >= st.end_ then i
  else
    let u, _ = rune st i in
    if is_digit_rune u then run is_digit_rune i
    else if is_name_rune u then run is_name_rune i
    else if is_special_parameter st.s.[i] then i + 1
    else i

let rec single_quoted (st : splitter) ~(split : bool) (i : int) : int =
  (* [i] is after the opening quote *)
  if i >= st.end_ then raise Cannot_split
  else if Char.equal st.s.[i] '\'' then (
    add st i "'";
    i + 1)
  else single_quoted st ~split (add_rune st ~split i)

and double_quoted (st : splitter) ~(split : bool) (i : int) : int =
  if i >= st.end_ then raise Cannot_split
  else
    match st.s.[i] with
    | '"' ->
        add st i "\"";
        i + 1
    | '\\' when i + 1 >= st.end_ -> raise Cannot_split
    | '\\'
      when Char.equal st.s.[i + 1] '"'
           || Char.equal st.s.[i + 1] '$'
           || Char.equal st.s.[i + 1] '\\' ->
        add st i (sub st i 2);
        double_quoted st ~split (i + 2)
    | '\\' ->
        add st i "\\";
        double_quoted st ~split (i + 1)
    | '$' -> double_quoted st ~split (dollar st ~split i)
    | _ -> double_quoted st ~split (add_rune st ~split i)

(* The text of an expansion after its operator, up to [stop]: the offset
   after [stop]. With [unescape], a backslash is removed and the rune after
   it kept. *)
and expansion_text (st : splitter) ~(split : bool) ~(unescape : bool)
    ~(stop : char) (i : int) : int =
  if i >= st.end_ then raise Cannot_split
  else
    match st.s.[i] with
    | c when Char.equal c stop ->
        add st i (String.make 1 c);
        i + 1
    | '\\' ->
        if not unescape then add st i "\\";
        if i + 1 >= st.end_ then raise Cannot_split
        else
          expansion_text st ~split ~unescape ~stop (add_rune st ~split (i + 1))
    | '\'' ->
        add st i "'";
        expansion_text st ~split ~unescape ~stop
          (single_quoted st ~split (i + 1))
    | '"' ->
        add st i "\"";
        expansion_text st ~split ~unescape ~stop
          (double_quoted st ~split (i + 1))
    | '$' -> expansion_text st ~split ~unescape ~stop (dollar st ~split i)
    | _ -> expansion_text st ~split ~unescape ~stop (add_rune st ~split i)

(* The expansion at the '$' at [i]: the offset after it. Whitespace in its
   text ends the word when [split]. *)
and dollar (st : splitter) ~(split : bool) (i : int) : int =
  if i + 1 < st.end_ && Char.equal st.s.[i + 1] '{' then (
    add st i "${";
    st.depth <- st.depth + 1;
    let j = name_end st (i + 2) in
    if Int.equal j (i + 2) then raise Cannot_split;
    add st (i + 2) (sub st (i + 2) (j - i - 2));
    let text (stop : char) ~(unescape : bool) (k : int) : int =
      expansion_text st ~split ~unescape ~stop k
    in
    let after =
      if j >= st.end_ then raise Cannot_split
      else
        match st.s.[j] with
        | '}' ->
            add st j "}";
            j + 1
        | ('-' | '+' | '?') as c ->
            add st j (String.make 1 c);
            text '}' ~unescape:true (j + 1)
        | ('#' | '%') as c ->
            add st j (String.make 1 c);
            text '}' ~unescape:false (j + 1)
        | '/' ->
            let k =
              if j + 1 < st.end_ && Char.equal st.s.[j + 1] '/' then j + 2
              else j + 1
            in
            add st j (sub st j (k - j));
            text '}' ~unescape:false (text '/' ~unescape:false k)
        | ':' when j + 1 < st.end_ -> (
            match st.s.[j + 1] with
            | '#'
            | '%' ->
                raise Cannot_split
            | ('-' | '+' | '?') as c ->
                add st j (String.make 1 ':' ^ String.make 1 c);
                text '}' ~unescape:true (j + 2)
            | _ ->
                let _, len = rune st (j + 1) in
                add st j (sub st j (1 + len));
                text '}' ~unescape:false (j + 1 + len))
        | _ -> raise Cannot_split
    in
    st.depth <- st.depth - 1;
    after)
  else
    let j = name_end st (i + 1) in
    add st i (sub st i (j - i));
    if Int.equal j (i + 1) then i + 1 else j

(* The words of [start, end_) of [s], or [None] when the line does not
   split: an unclosed quote or an invalid expansion. *)
let split_line (s : string) ~(start : int) ~(end_ : int) : line_word list option
    =
  let st = make_splitter s ~end_ in
  let rec top (i : int) : unit =
    if i >= end_ then flush st i
    else
      match s.[i] with
      | '\\' ->
          if i + 1 < end_ then (
            let _, len = rune st (i + 1) in
            add st i (sub st i (1 + len));
            top (i + 1 + len))
          else (
            add st i "\\";
            top (i + 1))
      | '\'' ->
          add st i "'";
          top (single_quoted st ~split:false (i + 1))
      | '"' ->
          add st i "\"";
          top (double_quoted st ~split:false (i + 1))
      | '$' -> top (dollar st ~split:true i)
      | '<' when i + 1 < end_ && Char.equal s.[i + 1] '<' ->
          (* the blanks after '<<' stay in the word *)
          let rec blanks_end (j : int) : int =
            if j < end_ && is_blank s.[j] then blanks_end (j + 1) else j
          in
          let j = blanks_end (i + 2) in
          add st i (sub st i (j - i));
          top j
      | _ -> top (add_rune st ~split:true i)
  and is_blank (c : char) : bool =
    Char.equal c ' ' || Char.equal c '\t' || Char.equal c '\r'
  in
  match top start with
  | () -> Some (List.rev st.words)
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
  let st = make_splitter rest ~end_:len in
  (* the expansion at [i], kept as its text; an expansion with an operator
     gives no name *)
  let dollar (i : int) : int =
    if i + 1 < len && Char.equal rest.[i + 1] '{' then
      match String.index_from_opt rest i '}' with
      | None -> raise (Rest_error Missing_closing_brace)
      | Some close ->
          let j = name_end st (i + 2) in
          if Int.equal j close && j > i + 2 then (
            add st i (sub st i (close + 1 - i));
            close + 1)
          else raise Not_one_word
    else
      let j = name_end st (i + 1) in
      add st i (sub st i (Int.max 1 (j - i)));
      Int.max (i + 1) j
  in
  let rec outside (i : int) : unit =
    if i >= len then flush st i
    else
      match rest.[i] with
      | '\\' ->
          if i + 1 < len then (
            let _, l = rune st (i + 1) in
            add st i (sub st (i + 1) l);
            outside (i + 1 + l))
          else outside (i + 1)
      | '\'' ->
          add st i "";
          outside (single (i + 1))
      | '"' ->
          add st i "";
          outside (double (i + 1))
      | '$' -> outside (dollar i)
      | _ -> outside (add_rune st ~split:true i)
  and single (i : int) : int =
    match String.index_from_opt rest i '\'' with
    | Some j ->
        add st i (sub st i (j - i));
        j + 1
    | None -> raise (Rest_error Unclosed_single_quote)
  and double (i : int) : int =
    if i >= len then raise (Rest_error Unclosed_double_quote)
    else
      match rest.[i] with
      | '"' -> i + 1
      | '\\'
        when i + 1 < len
             && (Char.equal rest.[i + 1] '"'
                || Char.equal rest.[i + 1] '$'
                || Char.equal rest.[i + 1] '\\') ->
          add st i (String.make 1 rest.[i + 1]);
          double (i + 2)
      | '$' -> double (dollar i)
      | _ ->
          let _, l = rune st i in
          add st i (sub st i l);
          double (i + l)
  in
  (* a byte order mark that starts the rest is skipped *)
  let first =
    if String.starts_with ~prefix:Dockerfile_lines.byte_order_mark rest then 3
    else 0
  in
  match outside first with
  | () -> (
      match st.words with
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
    if i < len && Chars.is_ascii_digit value.[i] then digits_end (i + 1) else i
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
