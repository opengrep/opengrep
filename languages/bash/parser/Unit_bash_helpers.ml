(* Helpers of the tests of the parser: the parse of a string, the nodes of
   its first command, printed forms of the tree, and a test of the growth of
   a time. *)

open AST_bash

let source (src : string) : Bash_source.t =
  Bash_source.of_string ~file:(Fpath.v "test.sh") src

let parse ?(input_kind : input_kind = Program)
    (strictness : Bash_parser_state.strictness) (src : string) :
    Bash_parser.parsed =
  Bash_parser.parse ~strictness ~input_kind (source src)

let rejects ?(input_kind : input_kind = Program)
    (strictness : Bash_parser_state.strictness) (src : string) : bool =
  not (List.is_empty (parse ~input_kind strictness src).errors)

(* The statements of [src], which parses without an error. *)
let stmts ?(input_kind : input_kind = Program)
    (strictness : Bash_parser_state.strictness) (src : string) : stmt list =
  match parse ~input_kind strictness src with
  | { errors = []; file; _ } -> file.stmts
  | { errors = _ :: _; _ } -> failwith ("unexpected parse error: " ^ src)

(* The command of [src], a single statement. *)
let cmd ?(input_kind : input_kind = Program)
    (strictness : Bash_parser_state.strictness) (src : string) : command =
  match stmts ~input_kind strictness src with
  | [ { cmd = Some cmd; _ } ] -> cmd
  | _ -> failwith ("not a single command: " ^ src)

(* The words of the call of [src], its command name first. *)
let args ?(input_kind : input_kind = Program)
    (strictness : Bash_parser_state.strictness) (src : string) : word list =
  match cmd ~input_kind strictness src with
  | CallExpr { args; _ } -> args
  | _ -> failwith ("not a call: " ^ src)

let text (t : tok) : string = Tok.content_of_tok t

(* Whether two pairs of offsets are equal, and two lists of them. *)
let offsets_equal ((a, b) : int * int) ((c, d) : int * int) : bool =
  Int.equal a c && Int.equal b d

let offsets_list_equal : (int * int) list -> (int * int) list -> bool =
  List.equal offsets_equal

(* Whether the literal has the value [expected_value] and its token the
   source text [expected_text]. *)
let lit_is ((value, t) : lit) (expected_value : string) (expected_text : string)
    : bool =
  String.equal value expected_value && String.equal (text t) expected_text

(* [text] repeated [n] times. *)
let repeated (n : int) (text : string) : string =
  String.concat "" (List.init n (fun (_ : int) -> text))

(* A statement as text: the literals of its words, its command
   substitutions, blocks, functions, [if], [case] and [&&], and the bodies
   of its heredocs; [?] for another part or command. *)
let rec stmt_text (s : stmt) : string =
  let word (w : word) : string =
    String.concat ""
      (List.map
         (fun (p : word_part) ->
           match p with
           | Lit (v, _) -> v
           | CmdSubst c ->
               "$(" ^ String.concat ";" (List.map stmt_text c.stmts) ^ ")"
           | _ -> "?")
         w.parts)
  in
  let body (l : stmt list) : string =
    String.concat ";" (List.map stmt_text l)
  in
  let cmd =
    match s.cmd with
    | Some (CallExpr c) -> String.concat " " (List.map word c.args)
    | Some (Block b) -> "{" ^ body b.stmts ^ "}"
    | Some (FuncDecl { body = b; _ }) -> "f" ^ stmt_text b
    | Some (IfClause i) -> "if " ^ body i.cond ^ " then " ^ body i.then_
    | Some (BinaryCmd b) -> stmt_text b.x ^ " && " ^ stmt_text b.y
    | Some (CaseClause c) ->
        "case "
        ^ String.concat " | "
            (List.map
               (fun (entry : case_entry) ->
                 match entry with
                 | Case_item i -> body i.stmts
                 | Case_ellipsis _ -> "...")
               c.items)
    | Some _ -> "?"
    | None -> ""
  in
  cmd
  ^ String.concat ""
      (List.map
         (fun (r : redirect) ->
           match r.hdoc with
           | Some h -> " <<" ^ word h
           | None -> "")
         s.redirs)

(* [text] with each run of blanks one space. *)
let collapse_blanks (text : string) : string =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun (c : char) ->
      match c with
      | ' '
      | '\n' ->
          if
            Buffer.length buf > 0
            && not (Char.equal (Buffer.nth buf (Buffer.length buf - 1)) ' ')
          then Buffer.add_char buf ' '
      | c -> Buffer.add_char buf c)
    text;
  String.trim (Buffer.contents buf)

(* [text] with each [from] replaced by [by]. *)
let replace_all ~(from : string) ~(by : string) (text : string) : string =
  Str.global_replace (Str.regexp_string from) by text

(* The printed form of [show x], without tokens, and without the record
   fields which hold no value: [None], [false], [[]] and [OptUnset]. *)
let compact (show : 'a -> string) (x : 'a) : string =
  let full = !Tok.pp_full_token_info in
  Tok.pp_full_token_info := false;
  let printed =
    Fun.protect
      ~finally:(fun () -> Tok.pp_full_token_info := full)
      (fun () -> show x)
  in
  let empty_values = [ "None"; "false"; "[]"; "OptUnset"; "()" ] in
  (* the record fields [name = v;] or [name = v }] whose value [v] is
     empty, which [collapse_blanks] leaves after a space or [{ ] *)
  let words = String.split_on_char ' ' (collapse_blanks printed) in
  let rec drop_fields (acc : string list) (words : string list) : string list =
    match words with
    | name :: "=" :: value :: rest
      when List.exists
             (fun (v : string) ->
               String.equal value (v ^ ";") || String.equal value v)
             empty_values
           && String.for_all
                (fun (c : char) -> Char.equal c '_' || (c >= 'a' && c <= 'z'))
                name ->
        drop_fields acc rest
    | word :: rest -> drop_fields (word :: acc) rest
    | [] -> List.rev acc
  in
  String.concat " " (drop_fields [] words)
  |> replace_all ~from:", ())" ~by:")"
  |> replace_all ~from:"; }" ~by:" }"
  |> Str.global_replace
       (Str.regexp "(\\(\"\\([^\"\\\\]\\|\\\\.\\)*\"\\))")
       "\\1"

(* Whether [actual] is [expected]; when not, both are printed. *)
let printed_is ~(input : string) (actual : string) (expected : string) : bool =
  String.equal actual expected
  ||
  (Printf.eprintf "%S:\n  expected %S\n  actual   %S\n" input expected actual;
   false)

(* Whether [tree src] is [expected]. *)
let tree_is (tree : string -> string) (src : string) (expected : string) : bool
    =
  printed_is ~input:src (tree src) expected

(* Whether [check] holds for every case, each of which is checked, so that
   each failing case is printed. *)
let all_cases (check : 'a -> bool) (cases : 'a list) : bool =
  List.fold_left (fun (ok : bool) (case : 'a) -> check case && ok) true cases

(* The processor time [run (input n)] takes, in seconds, without the time
   of [input n]. *)
let time (input : int -> 'a) (run : 'a -> unit) (n : int) : float =
  let x = input n in
  let t0 = Sys.time () in
  run x;
  Sys.time () -. t0

(* Whether [run] takes a time linear in the size of its input [input n]:
   from a size at least [n] at which [run] takes at least half of [floor]
   seconds (doubling [n] at most six times), the time at twice the size
   is less than three times the time at the size, or less than [floor]; a
   size which fails is measured again once, as a collection of the major
   heap may fall in one of the two measurements. *)
let linear ?(floor : float = 0.03) (input : int -> 'a) (run : 'a -> unit)
    (n : int) : bool =
  let time = time input run in
  let rec measured (n : int) (doublings : int) : int * float =
    let t = time n in
    if t >= floor /. 2. || Int.equal doublings 0 then (n, t)
    else measured (2 * n) (doublings - 1)
  in
  let n, t1 = measured n 6 in
  let holds (t1 : float) (t2 : float) : bool = t2 < floor || t2 < 3. *. t1 in
  let t2 = time (2 * n) in
  holds t1 t2
  ||
  let t1 = time n and t2 = time (2 * n) in
  holds t1 t2
  ||
  (Printf.eprintf "time at %d: %.3fs, at %d: %.3fs\n" n t1 (2 * n) t2;
   false)

(* The words after the command name of the call of [src], when there is one
   word, and its parameter expansion. *)
let arg_parts (strictness : Bash_parser_state.strictness) (src : string) :
    word_part list =
  match args strictness src with
  | [ _; w ] -> w.parts
  | _ -> failwith ("not one argument: " ^ src)

let param_exp (strictness : Bash_parser_state.strictness) (src : string) :
    param_exp =
  match arg_parts strictness src with
  | [ ParamExp pe ] -> pe
  | _ -> failwith ("not a parameter expansion: " ^ src)

(* The printed trees of the statements, the command, the parts of the
   argument and the parameter expansion of [src] (see [compact]). *)
let stmts_tree (strictness : Bash_parser_state.strictness) (src : string) :
    string =
  String.concat "\n" (List.map (compact show_stmt) (stmts strictness src))

let cmd_tree (strictness : Bash_parser_state.strictness) (src : string) : string
    =
  compact show_command (cmd strictness src)

let parts_tree (strictness : Bash_parser_state.strictness) (src : string) :
    string =
  String.concat " "
    (List.map (compact show_word_part) (arg_parts strictness src))

let param_exp_tree (strictness : Bash_parser_state.strictness) (src : string) :
    string =
  compact show_param_exp (param_exp strictness src)

(* The file of a parse without an error, or its first error. *)
let result (parsed : Bash_parser.parsed) :
    (file, Bash_parser_state.error) Result.t =
  match parsed with
  | { errors = []; file; _ } -> Ok file
  | { errors = err :: _; _ } -> Error err

(* Whether [src] parses without an error. *)
let parses_cleanly ?(input_kind : input_kind = Program)
    (strictness : Bash_parser_state.strictness) (src : string) : bool =
  List.is_empty (parse ~input_kind strictness src).errors

(* A source of the parts [parts], separated by the gaps [#c\n] between
   segments. *)
let gap_source (parts : string list) : Bash_source.t =
  let text = String.concat "#c\n" parts in
  let rec segments (start : int) (parts : string list) :
      Bash_source.segment list =
    match parts with
    | [] -> []
    | part :: rest ->
        { Bash_source.start; end_ = start + String.length part }
        :: segments (start + String.length part + 3) rest
  in
  Bash_source.make ~file:(Fpath.v "test.sh") ~text
    ~converters:(Pos.full_converters_str text)
    ~segments:(Array.of_list (segments 0 parts))

(* Whether the statements of [src] with Lenient are [expected] as text
   (see [stmt_text]), with [errors] errors; when not, they are printed. *)
let recovers_to (src : string) (expected : string list) (errors : int) : bool =
  match parse Lenient src with
  | { errors = e; file; _ } ->
      let got = List.map stmt_text file.stmts in
      (List.equal String.equal got expected && Int.equal (List.length e) errors)
      ||
      (Printf.eprintf "RECOVERS %S [ %s ] %d\n" src
         (String.concat "; " (List.map (Printf.sprintf "%S") got))
         (List.length e);
       false)

(* [recovers_to] of an input which Upstream rejects. *)
let recovers (src : string) (expected : string list) (errors : int) : bool =
  rejects Upstream src && recovers_to src expected errors
