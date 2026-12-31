(* Helpers of the tests of the Dockerfile parser: the parse of a string and
   the values of its instructions as docker build returns them. *)

open Dockerfile_tree

let parse ?(input_kind : AST_bash.input_kind = Program)
    (strictness : strictness) (text : string) : result =
  Dockerfile_parser.parse ~strictness ~input_kind text

(* The arguments as docker build returns them: for ENV and LABEL, a key, a
   value and '=' or an empty string for each pair; for a keyword that is not
   an instruction, one empty string. *)
let rec argument_values (a : arguments) : string list =
  match a with
  | No_arguments
  | Nested _ ->
      []
  | Unknown -> [ "" ]
  | Json array ->
      List.map
        (function
          | Json_string w
          | Json_metavar w ->
              w.value
          | Json_ellipsis _ -> "...")
        array.elements
  | Text w -> [ w.value ]
  | Words words -> List.map (fun (w : word) -> w.value) words
  | Pairs pairs ->
      List.concat_map
        (function
          | Pair p ->
              [
                p.key.value;
                p.value.value;
                (if Option.is_some p.equal then "=" else "");
              ]
          | Pair_ellipsis _ -> [ "..." ])
        pairs
  | Health_check (kind, command) -> kind.value :: argument_values command

let flag_values (i : instruction) : string list =
  List.map (fun (f : flag) -> f.value) i.flags

(* The instructions of [text], which parses without an error. *)
let instructions ?(input_kind : AST_bash.input_kind = Program)
    (strictness : strictness) (text : string) : instruction list =
  match parse ~input_kind strictness text with
  | { errors = []; instructions; _ } -> instructions
  | { errors = e :: _; _ } ->
      failwith ("unexpected error: " ^ message_of_error_kind e.kind)

(* The keyword and the arguments of each instruction of [text]. *)
let readings (strictness : strictness) (text : string) :
    (string * string list) list =
  List.map
    (fun (i : instruction) -> (i.keyword.value, argument_values i.arguments))
    (instructions strictness text)

(* The only instruction of [text] after a first 'FROM a'. *)
let second (strictness : strictness) (text : string) : instruction =
  match instructions strictness ("FROM a\n" ^ text) with
  | [ _; i ] -> i
  | _ -> failwith ("not one instruction after FROM: " ^ text)

let args (strictness : strictness) (text : string) : string list =
  argument_values (second strictness text).arguments

(* The first error of [text] and its line numbers. *)
let error (strictness : strictness) (text : string) : error_kind * (int * int)
    =
  match parse strictness text with
  | { errors = e :: _; _ } -> (e.kind, e.error_lines)
  | { errors = []; _ } -> failwith ("no error: " ^ text)

(* The name, the descriptor, whether it expands, whether it removes tabs,
   and the body of each here-document of the first instruction of [text]
   after a first 'FROM a'. *)
let here_documents (strictness : strictness) (text : string) :
    (string * string * bool * bool * string) list =
  let text = "FROM a\n" ^ text in
  match instructions strictness text with
  | _ :: i :: _ ->
      List.map
        (fun (h : here_document) ->
          ( h.name,
            h.descriptor,
            h.expands,
            h.chomp,
            String.sub text h.body.start (h.body.end_ - h.body.start) ))
        i.here_documents
  | _ -> failwith ("no instruction after FROM: " ^ text)

let strings_equal (a : string list) (b : string list) : bool =
  List.equal String.equal a b

let pairs_equal (a : (string * string list) list)
    (b : (string * string list) list) : bool =
  List.equal
    (fun ((k1, a1) : string * string list) ((k2, a2) : string * string list) ->
      String.equal k1 k2 && strings_equal a1 a2)
    a b
