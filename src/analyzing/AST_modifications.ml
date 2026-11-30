(** AST modifications/normalizations applied before IL conversion.

    These transformations normalize language-specific AST patterns into
    more canonical forms that are easier to analyze in IL/taint analysis.
*)

open Common
module G = AST_generic

(* ========================================================================== *)
(* Lua: Array-like tables *)
(* ========================================================================== *)

(** Lua: Check if a Dict container is actually an array-like table.
    Lua tables like {1, 2, 3} are parsed as Dict with NextArrayIndex keys,
    but should be treated as arrays for taint analysis. *)
let is_lua_array_table (lang : Lang.t) (entries : G.expr list) : bool =
  lang =*= Lang.Lua
  && List.for_all
       (fun entry ->
         match entry.G.e with
         | G.Assign ({ e = G.IdSpecial (G.NextArrayIndex, _); _ }, _, _) -> true
         | _ -> false)
       entries

(* ========================================================================== *)
(* PHP: Keyed array literals *)
(* ========================================================================== *)

(* Whether [s] is a canonical decimal integer in PHP's 64-bit range, "0" or
   an optional minus sign and digits without a leading zero. PHP casts such
   a string key to that integer, so ['1' => v] and [1 => v] write the same
   key. *)
let is_php_integer_string (s : string) : bool =
  match Int64.of_string_opt s with
  | Some (n : int64) -> String.equal (Int64.to_string n) s
  | None -> false

(* PHP: The key and the value of an element of an array literal or a
   destructuring pattern that is a pair ('G.keyval'). *)
let php_key_value_pair (elem : G.expr) : (G.expr * G.expr) option =
  match elem.G.e with
  | G.Container (G.Tuple, (_, [ key; value ], _)) -> Some (key, value)
  | _ -> None

(** PHP: Check if an Array container is a keyed array literal [['k' => v]]
    whose keys are its own record fields. The PHP front end keeps the array
    form and represents each [k => v] element as a pair ('G.keyval'). Every
    key must be a literal whose value as a key [php_field_key] gives: the
    front end keeps the text of a string, so an escaped key's value is not its
    text, and a computed or constant key can equal another key of the literal
    at run time. *)
let rec is_php_keyed_array (lang : Lang.t) (elems : G.expr list) : bool =
  Lang.equal lang Lang.Php
  && (not (List_.null elems))
  && List.for_all
       (fun (elem : G.expr) ->
         match php_key_value_pair elem with
         | Some ((key : G.expr), (_ : G.expr)) ->
             Option.is_some (php_field_key key)
         | None -> false)
       elems

(* The value of a key of a keyed array literal, as [is_php_keyed_array]
   accepts it. PHP casts an integer string, a boolean and a float to an
   integer, and null to the empty string. *)
and php_field_key (key : G.expr) : [ `Int of int | `Str of string ] option =
  let native_int (n : int64) : [ `Int of int | `Str of string ] option =
    if
      Int64.compare n (Int64.of_int min_int) >= 0
      && Int64.compare n (Int64.of_int max_int) <= 0
    then Some (`Int (Int64.to_int n))
    else None
  in
  match key.G.e with
  | G.L (G.Int (Some (n : int64), _)) -> native_int n
  | G.L (G.String (_, (s, _), _)) when not (String.contains s '\\') ->
      if is_php_integer_string s then
        Option.bind (Int64.of_string_opt s) native_int
      else Some (`Str s)
  | G.L (G.Bool (b, _)) -> Some (`Int (Bool.to_int b))
  | G.L (G.Null _) -> Some (`Str "")
  | G.L (G.Float (Some (f : float), _))
    when Float.is_finite f && Float.abs f < Float.of_int max_int ->
      Some (`Int (Float.to_int f))
  | _ -> None

let php_keyed_array_entries (elems : G.expr list) : (G.expr * G.expr) list =
  List.filter_map php_key_value_pair elems

module Php_field_key_map = Map.Make (struct
  type t = [ `Int of int | `Str of string ]

  let compare (a : t) (b : t) : int =
    match (a, b) with
    | `Int i, `Int j -> Int.compare i j
    | `Str s, `Str t -> String.compare s t
    | `Int _, `Str _ -> -1
    | `Str _, `Int _ -> 1
end)

(* PHP: The value at each key of [array] when it is a keyed array literal:
   that of the last element with the key. *)
let php_keyed_array_values (lang : Lang.t) (array : G.expr) :
    G.expr Php_field_key_map.t option =
  match array.G.e with
  | G.Container (G.Array, (_, elems, _)) when is_php_keyed_array lang elems ->
      Some
        (php_keyed_array_entries elems
        |> List.fold_left
             (fun (values : G.expr Php_field_key_map.t)
                  ((key : G.expr), (value : G.expr)) ->
               match php_field_key key with
               | Some (field_key : [ `Int of int | `Str of string ]) ->
                   Php_field_key_map.add field_key value values
               | None -> values)
             Php_field_key_map.empty)
  | _ -> None

let is_php_key_value_pair (elem : G.expr) : bool =
  Option.is_some (php_key_value_pair elem)

(* PHP: Whether every element of an array literal or of a destructuring
   pattern is a pair: the array is the dict of its pairs, written in
   order. *)
let is_php_array_of_pairs (lang : Lang.t) (elems : G.expr list) : bool =
  Lang.equal lang Lang.Php
  && (not (List_.null elems))
  && List.for_all is_php_key_value_pair elems

(* PHP: The value of [key] as a key, when [php_field_key] gives it. *)
let php_key_value (lang : Lang.t) (key : G.expr) :
    [ `Int of int | `Str of string ] option =
  if Lang.equal lang Lang.Php then php_field_key key else None

(* PHP: Whether [key] is a literal that [php_field_key] rejects: its value
   as a key is not the value of the literal. *)
let is_php_literal_key_without_field (lang : Lang.t) (key : G.expr) : bool =
  Lang.equal lang Lang.Php
  &&
  match key.G.e with
  | G.L _ -> Option.is_none (php_field_key key)
  | _ -> false

(** PHP: Check if a positional destructuring pattern [[p0, p1, ...]] or
    [list(p0, p1, ...)], whose elements carry no key, has a keyed pattern
    among its elements, at any depth. *)
let rec php_positional_pattern_has_keyed (lang : Lang.t) (elems : G.expr list)
    : bool =
  Lang.equal lang Lang.Php
  && (not (List.exists is_php_key_value_pair elems))
  && List.exists
       (fun (elem : G.expr) ->
         match elem.G.e with
         | G.Container ((G.Array | G.List), (_, inner, _)) ->
             is_php_array_of_pairs lang inner
             || php_positional_pattern_has_keyed lang inner
         | _ -> false)
       elems

(* PHP: Whether a destructuring pattern has an element with a key, at any
   depth: such an element reads the destructured value at its key. *)
let is_php_pattern_with_key (lang : Lang.t) (elems : G.expr list) : bool =
  is_php_array_of_pairs lang elems
  || php_positional_pattern_has_keyed lang elems

(** PHP: Whether a destructuring element is an empty slot, as in [[, $y]]. *)
let is_php_pattern_hole (elem : G.expr) : bool =
  match elem.G.e with
  | G.OtherExpr (("PatternHole", _), []) -> true
  | _ -> false

(** PHP: Whether [callee] is the builtin that the PHP front ends make of the
    error-suppression operator, [@e], whose value is the value of [e]. *)
let is_php_error_suppression (lang : Lang.t) (callee : G.expr) : bool =
  Lang.equal lang Lang.Php
  &&
  match callee.G.e with
  | G.N (G.Id ((name, _), _)) -> String.equal name (Ast_php.builtin "at")
  | _ -> false

(** Lua: Extract values from array-like table entries.
    Converts Assign(NextArrayIndex, value) entries to just the values. *)
let extract_lua_array_values (entries : G.expr list) : G.expr list =
  entries
  |> List.map (fun entry ->
         match entry.G.e with
         | G.Assign (_, _, value) -> value
         | _ -> assert false)

(* ========================================================================== *)
(* Elixir: ShortLambda / Capture operator *)
(* ========================================================================== *)

(** Elixir: Convert ShortLambda to a regular Lambda.

    ShortLambda comes from Elixir_to_generic as:
    OtherExpr("ShortLambda", [Params params; S body_stmt])

    This converts it to a proper Lambda for IL/taint analysis. *)
let convert_elixir_short_lambda (e : G.expr) : G.expr =
  match e.G.e with
  | G.OtherExpr (("ShortLambda", tok), [ G.Params params; G.S body ]) ->
      let fdef =
        {
          G.fparams = Tok.unsafe_fake_bracket params;
          frettype = None;
          fkind = (G.LambdaKind, tok);
          fbody = G.FBStmt body;
          fattrs = [];
        }
      in
      G.Lambda fdef |> G.e
  | _ -> e
