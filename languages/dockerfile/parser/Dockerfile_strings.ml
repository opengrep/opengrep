(* The strings of the arguments: their quoted parts and the expansions of
   variables that docker build substitutes, and in a pattern the
   metavariables. *)

open AST_dockerfile
module Tree = Dockerfile_tree
module Source = Dockerfile_source

type env = {
  src : Source.t;
  line : Tree.logical_line;
  input_kind : AST_bash.input_kind;
  escape : char;
}

let wrap (env : env) (start : int) (end_ : int) : string wrap =
  Source.span_wrap env.src env.line { start; end_ }

let tok (env : env) (start : int) (end_ : int) : tok =
  Source.span_token env.src env.line { start; end_ }

let is_name_start (c : char) : bool = Char.Ascii.is_letter c || Char.equal c '_'
let is_name_char (c : char) : bool = is_name_start c || Char.Ascii.is_digit c

let rec name_end (s : string) (i : int) ~(end_ : int) : int =
  if i < end_ && is_name_char s.[i] then name_end s (i + 1) ~end_ else i

(* The offset of the '}' that closes each '${' of [start, end_), where the
   expansions nest, read in one pass with the stack of the open '${'. *)
let closing_braces (s : string) ~(start : int) ~(end_ : int) : int -> int option
    =
  let table = Hashtbl.create 8 in
  let rec scan (j : int) (opened : int list) : unit =
    if j < end_ then
      match (s.[j], opened) with
      | '$', _ when j + 1 < end_ && Char.equal s.[j + 1] '{' ->
          scan (j + 2) (j :: opened)
      | '}', o :: rest ->
          Hashtbl.replace table o j;
          scan (j + 1) rest
      | _ -> scan (j + 1) opened
  in
  scan start [];
  Hashtbl.find_opt table

(* A part of a string, in offsets of the logical line. *)
type part =
  | Literal of int * int
  | Expansion_part of loc * expansion
  | Metavariable of string wrap
  | Single of int * int
  | Double of int * part list * int

let is_metavariable (env : env) (name : string) : bool =
  match env.input_kind with
  | Pattern -> AST_generic.is_metavar_name name
  | Program -> false

(* The expansion at the '$' at [i] and the offset after it, or [None] for a
   '$' that starts no expansion: '${...}', or '$' and a name. In a pattern,
   '$X' is a metavariable, and so is the content of '${$X}'. *)
let expansion (env : env) ~(closes : int -> int option) (i : int) ~(end_ : int)
    : (part * int) option =
  let s = env.line.text in
  if i + 1 < end_ && Char.equal s.[i + 1] '{' then
    match closes i with
    | Some close ->
        let content = wrap env (i + 2) close in
        let expansion =
          if is_metavariable env (fst content) then
            Expand_semgrep_metavar content
          else Expand_var content
        in
        Some
          ( Expansion_part
              ((tok env i (i + 1), tok env close (close + 1)), expansion),
            close + 1 )
    | None -> None
  else if i + 1 < end_ && is_name_start s.[i + 1] then
    let j = name_end s (i + 1) ~end_ in
    if is_metavariable env (String.sub s i (j - i)) then
      Some (Metavariable (wrap env i j), j)
    else
      Some
        ( Expansion_part
            ( (tok env i (i + 1), tok env (i + 1) j),
              Expand_var (wrap env (i + 1) j) ),
          j )
  else None

(* The parts of [start, end_) up to [stop], and the offset of [stop] or
   [end_]. With [quotes], the quoted parts; a quote that does not close is a
   literal. *)
let rec parts (env : env) ~(closes : int -> int option) ~(quotes : bool)
    ~(stop : char option) ~(start : int) ~(end_ : int) : part list * int =
  let s = env.line.text in
  let rec read (acc : part list) (i : int) : part list * int =
    if i >= end_ then (List.rev acc, i)
    else
      let c = s.[i] in
      match stop with
      | Some q when Char.equal c q -> (List.rev acc, i)
      | _ when Char.equal c env.escape && i + 1 < end_ ->
          read (Literal (i, i + 2) :: acc) (i + 2)
      | _ when Char.equal c '$' -> (
          match expansion env ~closes i ~end_ with
          | Some (part, j) -> read (part :: acc) j
          | None -> read (Literal (i, i + 1) :: acc) (i + 1))
      | _ when quotes && Char.equal c '\'' -> (
          match Dockerfile_chars.index_between s '\'' ~start:(i + 1) ~end_ with
          | Some close -> read (Single (i, close) :: acc) (close + 1)
          | None -> read (Literal (i, i + 1) :: acc) (i + 1))
      | _ when quotes && Char.equal c '"' -> (
          match
            parts env ~closes ~quotes:false ~stop:(Some '"') ~start:(i + 1)
              ~end_
          with
          | inner, close when close < end_ ->
              read (Double (i, inner, close) :: acc) (close + 1)
          | _ -> read (Literal (i, i + 1) :: acc) (i + 1))
      | _ ->
          (* the byte at [i] and the bytes after it up to the next escape
             character, '$', quote when [quotes], or [stop] *)
          let rec literal_end (j : int) : int =
            if j >= end_ then j
            else
              let c = s.[j] in
              if
                Char.equal c env.escape || Char.equal c '$'
                || (quotes && (Char.equal c '\'' || Char.equal c '"'))
                || Option.fold ~none:false ~some:(Char.equal c) stop
              then j
              else literal_end (j + 1)
          in
          let j = literal_end (i + 1) in
          read (Literal (i, j) :: acc) j
  in
  read [] start

(* Adjacent literal parts as one. *)
let collapse (parts : part list) : part list =
  List.fold_right
    (fun (p : part) (acc : part list) ->
      match (p, acc) with
      | Literal (a, b), Literal (c, d) :: rest when Int.equal b c ->
          Literal (a, d) :: rest
      | _ -> p :: acc)
    parts []

let rec fragment (env : env) (p : part) : docker_string_fragment =
  match p with
  | Literal (a, b) -> Unquoted (wrap env a b)
  | Expansion_part (loc, e) -> Expansion (loc, e)
  | Metavariable m -> Frag_semgrep_metavar m
  | Single (open_, close) ->
      let o = tok env open_ (open_ + 1) and c = tok env close (close + 1) in
      Single_quoted ((o, c), (o, wrap env (open_ + 1) close, c))
  | Double (open_, inner, close) ->
      let o = tok env open_ (open_ + 1) and c = tok env close (close + 1) in
      Double_quoted
        ((o, c), (o, List.map (double_fragment env) (collapse inner), c))

and double_fragment (env : env) (p : part) : double_quoted_string_fragment =
  match p with
  | Expansion_part (loc, e) -> Dbl_expansion (loc, e)
  | Metavariable m -> Dbl_frag_semgrep_metavar m
  | Literal (a, b) -> Dbl_string_content (wrap env a b)
  | Single (a, b)
  | Double (a, _, b) ->
      Dbl_string_content (wrap env a (b + 1))

(* The string of [start, end_); an empty string is one empty literal at
   [start]. *)
let docker_string (env : env) ~(quotes : bool) ~(start : int) ~(end_ : int) :
    docker_string =
  let closes = closing_braces env.line.text ~start ~end_ in
  match parts env ~closes ~quotes ~stop:None ~start ~end_ with
  | [], _ ->
      let t = tok env start start in
      ((t, t), [ Unquoted ("", t) ])
  | ps, _ ->
      let fragments = List.map (fragment env) (collapse ps) in
      ( Tok_range.of_list AST_dockerfile_loc.docker_string_fragment_loc fragments,
        fragments )

(* The string of a span. *)
let of_span (env : env) ~(quotes : bool) (span : Tree.span) : docker_string =
  docker_string env ~quotes ~start:span.start ~end_:span.end_

(* The offsets of the bytes [c] of [start, end_) outside expansions. *)
let outside_expansions (env : env) ~(start : int) ~(end_ : int) (c : char) :
    int list =
  let s = env.line.text in
  let closes = closing_braces s ~start ~end_ in
  let rec scan (acc : int list) (i : int) : int list =
    if i >= end_ then List.rev acc
    else if Char.equal s.[i] '$' && i + 1 < end_ && Char.equal s.[i + 1] '{'
    then
      match closes i with
      | Some close -> scan acc (close + 1)
      | None -> scan acc (i + 1)
    else if Char.equal s.[i] c then scan (i :: acc) (i + 1)
    else scan acc (i + 1)
  in
  scan [] start
