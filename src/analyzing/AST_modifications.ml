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
    key must be an integer literal in the native range, or a string literal
    without an escape sequence that PHP does not cast to an integer: the front
    end keeps the text of a string, so an escaped key's value is not its text,
    and a computed, constant, boolean, null or float key can equal another key
    of the literal at run time, so such a literal stays positional. *)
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
   accepts it. *)
and php_field_key (key : G.expr) : [ `Int of int | `Str of string ] option =
  match key.G.e with
  | G.L (G.Int (Some (n : int64), _))
    when Int64.compare n (Int64.of_int min_int) >= 0
         && Int64.compare n (Int64.of_int max_int) <= 0 ->
      Some (`Int (Int64.to_int n))
  | G.L (G.String (_, (s, _), _))
    when (not (String.contains s '\\')) && not (is_php_integer_string s) ->
      Some (`Str s)
  | _ -> None

let php_keyed_array_entries (elems : G.expr list) : (G.expr * G.expr) list =
  List.filter_map php_key_value_pair elems

(* PHP: The value at [key], a key as [php_field_key] accepts it, of the
   keyed array literal [array], which is that of its last element with that
   key; no result when [array] is not such a literal. *)
let php_keyed_array_value_at (lang : Lang.t) (array : G.expr) (key : G.expr)
    : G.expr option option =
  match (array.G.e, php_field_key key) with
  | ( G.Container (G.Array, (_, elems, _)),
      Some (key_value : [ `Int of int | `Str of string ]) )
    when is_php_keyed_array lang elems ->
      Some
        (php_keyed_array_entries elems
        |> List.rev
        |> List.find_map (fun ((element_key : G.expr), (value : G.expr)) ->
               match (php_field_key element_key, key_value) with
               | Some (`Int i), `Int j when Int.equal i j -> Some value
               | Some (`Str s), `Str t when String.equal s t -> Some value
               | (Some (`Int _ | `Str _) | None), (`Int _ | `Str _) -> None))
  | _ -> None

(** PHP: Whether [array] is a keyed array literal with no element at [key],
    a key as [php_field_key] accepts it: the value of the literal at [key]
    is null. *)
let php_keyed_array_lacks_key (lang : Lang.t) (array : G.expr) (key : G.expr) :
    bool =
  match php_keyed_array_value_at lang array key with
  | Some None -> true
  | Some (Some (_ : G.expr))
  | None ->
      false

let is_php_key_value_pair (elem : G.expr) : bool =
  Option.is_some (php_key_value_pair elem)

(** PHP: Check if a destructuring pattern [[k1 => p1, ...]] is keyed but
    not a keyed array literal, as when a key is computed: the value of such
    a key is not known, so the pattern cannot read the destructured value at
    it. *)
let is_php_pattern_with_computed_key (lang : Lang.t) (elems : G.expr list) :
    bool =
  Lang.equal lang Lang.Php
  && (not (List_.null elems))
  && List.for_all is_php_key_value_pair elems
  && not (is_php_keyed_array lang elems)

(* PHP: The value of the pair at position [i] of [array], when it is an
   array literal with a computed key, which keeps its pairs in order. *)
let php_pair_array_value_at (lang : Lang.t) (array : G.expr) (i : int) :
    G.expr option =
  match array.G.e with
  | G.Container (G.Array, (_, elems, _))
    when is_php_pattern_with_computed_key lang elems ->
      Option.map
        (fun ((_ : G.expr), (value : G.expr)) -> value)
        (Option.bind (List.nth_opt elems i) php_key_value_pair)
  | _ -> None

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
             is_php_keyed_array lang inner
             || php_positional_pattern_has_keyed lang inner
         | _ -> false)
       elems

(* PHP: Whether a destructuring pattern reads an element by its key, at
   any depth. *)
let is_php_pattern_with_key (lang : Lang.t) (elems : G.expr list) : bool =
  is_php_keyed_array lang elems
  || php_positional_pattern_has_keyed lang elems
  || is_php_pattern_with_computed_key lang elems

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
